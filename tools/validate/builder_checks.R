# Checks for the investigator-built definitions design (treatments, outcomes
# and covariates made from medications, labs and vitals). Run on Steve's
# machine only, on a REAL Fresno export.
#
# Prints AGGREGATES ONLY: counts, shares and category labels. No IDs, dates,
# lab values or free text. Counts of 1 to 10 show as "<11" with the share
# hidden, and rare or long labels are folded into one row (.fc_labels).
#
# Usage (from the repo root):
#   R_ENVIRON_USER=/dev/null PE_REAL_DATA=~/Downloads/<export> Rscript tools/validate/builder_checks.R
# (R_ENVIRON_USER=/dev/null stops a PE_REAL_DATA line in ~/.Renviron from
# winning over the one typed here.) This is check 27; checks 1 to 26 are in
# fresno_checks.R.
#
# Questions answered:
#   27a  how often each medication field is blank (can a drug be found by
#        generic name, or is the order name needed?)
#   27b  how often orders have an end or stop date, by inpatient order vs
#        discharge prescription, for all drugs and for antibiotics (can a
#        treatment duration include the days after discharge?)
#   27c  how long those courses look
#   27d  whether labs can be found by LOINC code, are numeric, and have a
#        baseline before admission (cut-off and change-from-baseline rules)
#   27e  how many vitals readings a stay has, and weights before and after
#   27f  how far back each table reaches (a download limited to recent
#        encounters hides earlier history, so a missing baseline is not a "no")
#   27g  where vitals come from: inpatient, ED or other outpatient encounters,
#        rows with no encounter link or one that isn't in the download, how
#        many encounters of each kind have a reading, and rows by year
#   27h  whether inpatient orders have a believable stop: where the scheduled
#        end, the discontinued date and the earlier of the two fall relative to
#        discharge, and when each stay's last order stops (a course length
#        needs this). IV loop diuretics are a check on sense: they usually
#        stop before discharge
#   27i  which kinds of encounters the diagnoses, orders and labs come from (a
#        download of hospital encounters only has no clinic history)
#
# Lab and vitals shares use only admissions the table can cover. Baseline
# shares use admissions with a full year of that table before them.

#' Run the builder checks
#' @param con connection from pe_build_db()
#' @return a named list of tibbles, aggregates only
builder_checks <- function(con) {
  out <- list()
  pct <- function(num, den) .fc_share(as.numeric(num), rep(as.numeric(den), length(num)))
  filled <- function(col) sprintf("nullif(trim(%s), '') is not null", col)

  # Inpatient admissions in the enrollment window, and every order linked to
  # one. A discharge prescription is an outpatient-mode order on the
  # admission's own encounter (PEDB field dictionary, order mode).
  DBI::dbExecute(con, sprintf("create or replace temp table bc_adm as
    select patient_id, encounter_id, t0, discharge_date from d_admissions
    where not is_observation and t0 between date '%s' and date '%s'",
    format(PE_ENROLL_START), format(PE_DATA_END)))
  on.exit(try(DBI::dbExecute(con, "drop table if exists bc_adm"), silent = TRUE), add = TRUE)
  DBI::dbExecute(con, "create or replace temp table bc_med as
    select a.encounter_id, a.t0, a.discharge_date, m.* exclude (patient_id),
           case upper(trim(m.medication_order_mode)) when 'INPATIENT' then 'Inpatient order'
                when 'OUTPATIENT' then 'Discharge prescription' else 'Other or no mode' end as grp,
           regexp_matches(upper(concat_ws(' ', m.medication_therapeutic_class, m.medication_pharmaceutical_class)),
             'ANTIBIOTIC|ANTIBACTERIAL|ANTI-INFECTIVE|ANTIINFECTIVE|CEPHALOSPORIN|PENICILLIN|MACROLIDE|QUINOLONE')
             and not regexp_matches(upper(coalesce(m.medication_route, '')), 'TOPICAL|OPHTH|OTIC|EYE|EAR|NASAL|VAGINAL') as abx
    from bc_adm a
    join std_medication_orders m on m.medication_orders_encounter_id = a.encounter_id and m.patient_id = a.patient_id")
  on.exit(try(DBI::dbExecute(con, "drop table if exists bc_med"), silent = TRUE), add = TRUE)

  # 27f. Where each table's data starts: the 1st percentile of its dates, so a
  # few stray early rows don't count as history. No date is printed.
  src <- c(diagnoses = "diagnosis_start_date", medication_orders = "medication_order_start_date",
    lab = "lab_collection_date", vitals = "vitals_date")
  DBI::dbExecute(con, paste("create or replace temp table bc_start as", paste(sprintf(
    "select '%s' as tbl, quantile_disc(%s, 0.01) as d0 from std_%s", names(src), src, names(src)), collapse = " union all ")))
  on.exit(try(DBI::dbExecute(con, "drop table if exists bc_start"), silent = TRUE), add = TRUE)
  cov <- .fc_q(con, "select s.tbl, count(a.encounter_id)::double as n,
      count(*) filter (where a.t0 >= s.d0)::double as inside,
      count(*) filter (where a.t0 >= s.d0 + 365)::double as full_year
    from bc_start s cross join bc_adm a group by 1 order by 1")
  out$table_reach <- tibble::tibble(table = cov$tbl, admissions = .fc_small(cov$n),
    after_table_starts = .fc_share(cov$inside, cov$n), with_a_full_year_before = .fc_share(cov$full_year, cov$n))
  covered <- function(tbl, days = 0L) sprintf("a.t0 >= (select d0 + %d from bc_start where tbl = '%s')", as.integer(days), tbl)

  # 27a. Fields a drug can be found by
  fields <- c(
    "generic name" = "medication_generic_name", "order name" = "medication_name",
    "therapeutic class" = "medication_therapeutic_class", "pharmaceutical class" = "medication_pharmaceutical_class",
    "pharmaceutical subclass" = "medication_pharmaceutical_subclass", "route" = "medication_route")
  f <- .fc_q(con, sprintf("select grp, count(*)::double as n,
      count(*) filter (where not (%s) and %s)::double as rescued, %s
    from bc_med group by 1 order by 1",
    filled("medication_generic_name"), filled("medication_name"),
    paste(sprintf("count(*) filter (where not (%s))::double as b%d", filled(fields), seq_along(fields)), collapse = ", ")))
  out$med_fields <- do.call(rbind, lapply(seq_len(nrow(f)), function(i) tibble::tibble(
    orders = f$grp[i],
    measure = c("Orders on admissions in the window", paste("... with a blank", names(fields)),
      "... blank generic name but an order name"),
    value = c(.fc_small(f$n[i]), pct(unlist(f[i, paste0("b", seq_along(fields))]), f$n[i]), pct(f$rescued[i], f$n[i])))))
  d <- .fc_q(con, "select count(distinct upper(trim(medication_therapeutic_class)))::double as a,
      count(distinct upper(trim(medication_pharmaceutical_class)))::double as b,
      count(distinct upper(trim(medication_pharmaceutical_subclass)))::double as c,
      count(distinct upper(trim(medication_generic_name)))::double as d,
      count(distinct regexp_extract(upper(trim(medication_generic_name)), '^[^0-9]+'))::double as e
    from bc_med")
  out$med_distinct <- tibble::tibble(
    field = c("therapeutic class", "pharmaceutical class", "pharmaceutical subclass", "generic name",
      "generic name, cut at the first number"),
    distinct_values = .fc_small(unlist(d[1, ])))
  out$med_therapeutic_classes <- .fc_labels(.fc_q(con,
    "select medication_therapeutic_class as label, count(distinct encounter_id)::double as n from bc_med group by 1"))

  # 27b, 27c. Stop dates and course length. The stop is the discontinued date
  # when present, else the scheduled end date.
  dur <- function(where, drugs) {
    q <- .fc_q(con, sprintf("with o as (
        select grp, encounter_id, discharge_date, medication_order_start_date as s,
               medication_order_end_date as e, medication_order_discontinued_date as dc,
               coalesce(medication_order_discontinued_date, medication_order_end_date) as stop,
               %s as has_qty
        from bc_med where grp <> 'Other or no mode' and %s)
      select grp, count(*)::double as n, count(distinct encounter_id)::double as adm,
        count(*) filter (where s is null)::double as no_start,
        count(*) filter (where e is not null)::double as has_end,
        count(*) filter (where dc is not null)::double as has_dc,
        count(*) filter (where stop is not null)::double as has_stop,
        count(*) filter (where stop is null and has_qty)::double as qty_only,
        count(*) filter (where stop > discharge_date)::double as after_dis,
        count(*) filter (where stop >= s)::double as timed,
        count(*) filter (where stop < s)::double as l_neg,
        count(*) filter (where stop - s = 0)::double as l0,
        count(*) filter (where stop - s between 1 and 3)::double as l1,
        count(*) filter (where stop - s between 4 and 7)::double as l4,
        count(*) filter (where stop - s between 8 and 14)::double as l8,
        count(*) filter (where stop - s between 15 and 30)::double as l15,
        count(*) filter (where stop - s > 30)::double as l31
      from o group by 1 order by 1", filled("medication_order_quantity"), where))
    a <- do.call(rbind, lapply(seq_len(nrow(q)), function(i) tibble::tibble(
      drugs = drugs, orders = q$grp[i],
      measure = c("Orders", "Admissions with one", "... no start date", "... scheduled end date", "... discontinued date",
        "... either (a usable stop)", "... no stop, but a quantity", "... stop is after discharge"),
      value = c(.fc_small(c(q$n[i], q$adm[i])),
        pct(unlist(q[i, c("no_start", "has_end", "has_dc", "has_stop", "qty_only", "after_dis")]), q$n[i])))))
    b <- do.call(rbind, lapply(seq_len(nrow(q)), function(i) tibble::tibble(
      drugs = drugs, orders = q$grp[i],
      days_start_to_stop = c("stop before start (share of all orders)", "0", "1-3", "4-7", "8-14", "15-30", "over 30"),
      share = c(pct(q$l_neg[i], q$n[i]), pct(unlist(q[i, c("l0", "l1", "l4", "l8", "l15", "l31")]), q$timed[i])))))
    list(a = a, b = b)
  }
  all <- dur("true", "All drugs")
  abx <- dur("abx", "Antibiotics (not topical)")
  out$med_stop_dates <- rbind(all$a, abx$a)
  out$med_course_length <- rbind(all$b, abx$b)

  # 27d. Labs on those admissions (during the stay) and in the year before
  l <- .fc_q(con, sprintf("select count(*)::double as n,
      count(*) filter (where %s)::double as loinc,
      count(*) filter (where %s)::double as nm,
      count(*) filter (where %s)::double as unit,
      count(*) filter (where try_cast(trim(l.lab_value) as double) is not null)::double as num,
      count(*) filter (where regexp_matches(trim(l.lab_value), '^[<>]=?\\s*[0-9]'))::double as ineq,
      count(*) filter (where %s)::double as tm
    from bc_adm a join std_lab l on l.lab_encounter_id = a.encounter_id and l.patient_id = a.patient_id",
    filled("l.loinc_code"), filled("l.lab_common_name"), filled("l.lab_unit"), filled("l.lab_collection_time")))
  out$lab_fields <- tibble::tibble(
    measure = c("Lab results on admissions in the window", "... with a LOINC code", "... with a common name", "... with a unit",
      "... with a plain number", "... with a < or > number", "... with a collection time"),
    value = c(.fc_small(l$n), pct(unlist(l[1, c("loinc", "nm", "unit", "num", "ineq", "tm")]), l$n)))
  out$lab_names_without_loinc <- .fc_labels(.fc_q(con, sprintf(
    "select l.lab_common_name as label, count(distinct a.encounter_id)::double as n
     from bc_adm a join std_lab l on l.lab_encounter_id = a.encounter_id and l.patient_id = a.patient_id
     where not (%s) group by 1", filled("l.loinc_code"))))
  tests <- c(Creatinine = "CREATININE", Hemoglobin = "HEMOGLOBIN|HGB", Ferritin = "FERRITIN")
  nots <- c(Creatinine = "URINE|CLEARANCE|RATIO|FLUID", Hemoglobin = "A1C|GLYC|MCH|CORPUSC|URINE|FREE|FETAL", Ferritin = "TRANSFERRIN")
  out$lab_baseline <- do.call(rbind, lapply(names(tests), function(t) {
    q <- .fc_q(con, sprintf("with v as (
        select patient_id, lab_collection_date as d,
               nullif(upper(trim(lab_unit)), '') as unit
        from std_lab
        where regexp_matches(upper(concat_ws(' ', lab_common_name, loinc_name)), '%s')
          and not regexp_matches(upper(concat_ws(' ', lab_common_name, loinc_name)), '%s')
          and try_cast(trim(lab_value) as double) is not null),
      per as (
        select a.encounter_id,
               count(*) filter (where v.d between a.t0 and a.discharge_date) as stay,
               count(*) filter (where v.d between a.t0 - 365 and a.t0 - 1) as prior
        from bc_adm a left join v on v.patient_id = a.patient_id and v.d between a.t0 - 365 and a.discharge_date
        where %s
        group by 1)
      select count(*)::double as n, count(*) filter (where stay >= 1)::double as s1,
             count(*) filter (where stay >= 2)::double as s2, count(*) filter (where prior >= 1)::double as p1,
             count(*) filter (where stay >= 1 and prior >= 1)::double as both,
             (select count(distinct unit) from v)::double as units
      from per", tests[[t]], nots[[t]], covered("lab", 365L)))
    tibble::tibble(lab = t,
      measure = c("Admissions with a full year of labs before them", "... measured in the stay", "... measured twice or more in the stay",
        "... measured in the year before", "... in the stay and the year before", "Different unit spellings"),
      value = c(.fc_small(q$n), pct(c(q$s1, q$s2, q$p1, q$both), q$n), .fc_small(q$units)))
  }))

  # 27e. Vitals: readings per stay, and weights around it
  w <- "coalesce(v.vitals_weight_in_pounds, v.vitals_weight_in_ounces / 16) > 0"
  v <- .fc_q(con, sprintf("with vw as (
      select v.patient_id, v.vitals_encounter_id, v.vitals_date as d, %s as has_w from std_vitals v),
    per as (
      select a.encounter_id,
        (select count(*) from vw where vw.vitals_encounter_id = a.encounter_id and vw.patient_id = a.patient_id) as k,
        (select count(distinct d) from vw where vw.vitals_encounter_id = a.encounter_id and vw.patient_id = a.patient_id) as days,
        (select count(*) from vw where vw.vitals_encounter_id = a.encounter_id and vw.patient_id = a.patient_id and has_w) as w_stay,
        (select count(*) from vw where vw.patient_id = a.patient_id and d between a.t0 and a.discharge_date) as dated,
        (select count(*) from vw where vw.patient_id = a.patient_id and has_w and d between a.t0 - 365 and a.t0 - 1) as w_pre,
        (select count(*) from vw where vw.patient_id = a.patient_id and has_w
           and d between a.discharge_date + 1 and a.discharge_date + 90) as w_post
      from bc_adm a where %s)
    select count(*)::double as n, count(*) filter (where k = 1)::double as k1, count(*) filter (where k > 1)::double as k2,
      count(*) filter (where days > 1)::double as days2, count(*) filter (where dated > 0)::double as dated, count(*) filter (where w_stay > 0)::double as ws,
      count(*) filter (where w_pre > 0)::double as wpre, count(*) filter (where w_post > 0)::double as wpost
    from per", w, covered("vitals", 365L)))
  out$vitals <- tibble::tibble(
    measure = c("Admissions with a full year of vitals before them", "... with one vitals row", "... with more than one row", "... with rows on more than one date",
      "... with a row dated in the stay, whatever its encounter",
      "... with a weight on the stay", "... with a weight in the year before", "... with a weight in the 90 days after discharge"),
    value = c(.fc_small(v$n), pct(unlist(v[1, c("k1", "k2", "days2", "dated", "ws", "wpre", "wpost")]), v$n)))

  # 27g. Where vitals come from. The encounters table decides the setting; the
  # vitals row's own inpatient flag is used only when its encounter is missing.
  DBI::dbExecute(con, "create or replace temp table bc_enc as
    select patient_id, encounter_id,
           case when bool_or(encounter_is_inpatient) then 'Inpatient encounter'
                when bool_or(is_ed_visit) then 'ED visit'
                when bool_or(not encounter_is_inpatient) then 'Other outpatient encounter'
                else 'Encounter of unknown kind' end as setting
    from std_encounters where nullif(trim(encounter_id), '') is not null group by 1, 2")
  on.exit(try(DBI::dbExecute(con, "drop table if exists bc_enc"), silent = TRUE), add = TRUE)
  DBI::dbExecute(con, sprintf("create or replace temp table bc_vit as
    select v.patient_id, e.encounter_id, year(v.vitals_date) as yr,
           coalesce(nullif(trim(v.vitals_encounter_type), ''), '(no encounter type)') || ' / ' ||
             coalesce(nullif(trim(v.vitals_visit_type), ''), '(no visit type)') as type,
           coalesce(e.setting, case
             when nullif(trim(v.vitals_encounter_id), '') is null then 'No encounter link'
             when v.vitals_encounter_is_inpatient then 'Encounter not in the download, marked inpatient'
             when not v.vitals_encounter_is_inpatient then 'Encounter not in the download, marked outpatient'
             else 'Encounter not in the download, unmarked' end) as setting,
           coalesce(%s, false) as has_w, v.vitals_systolic_blood_pressure is not null as has_bp
    from std_vitals v
    left join bc_enc e on e.encounter_id = v.vitals_encounter_id and e.patient_id = v.patient_id", w))
  on.exit(try(DBI::dbExecute(con, "drop table if exists bc_vit"), silent = TRUE), add = TRUE)
  g <- .fc_q(con, "select coalesce(setting, 'All vitals rows') as setting, count(*)::double as n,
      count(distinct patient_id)::double as pts, count(*) filter (where has_w)::double as wt,
      count(*) filter (where has_bp)::double as bp
    from bc_vit group by rollup (setting) order by grouping(setting) desc, n desc")
  pts <- .fc_q(con, "select count(distinct patient_id)::double as n from std_patients")$n
  out$vitals_source <- rbind(
    tibble::tibble(rows_from = "(patients in the download)", vitals_rows = "", patients = .fc_small(pts),
      with_weight = "", with_blood_pressure = ""),
    tibble::tibble(rows_from = g$setting, vitals_rows = .fc_small(g$n), patients = .fc_small(g$pts),
      with_weight = .fc_share(g$wt, g$n), with_blood_pressure = .fc_share(g$bp, g$n)))
  e <- .fc_q(con, "select e.setting, count(*)::double as n, count(v.encounter_id)::double as k
    from bc_enc e left join (select distinct patient_id, encounter_id from bc_vit) v
      on v.encounter_id = e.encounter_id and v.patient_id = e.patient_id
    group by 1 order by n desc")
  out$encounters_with_vitals <- tibble::tibble(encounters = e$setting, in_download = .fc_small(e$n),
    with_a_vitals_row = .fc_share(e$k, e$n))
  ty <- .fc_labels(.fc_q(con, "select type as label, count(distinct patient_id)::double as n from bc_vit group by 1"))
  out$vitals_encounter_types <- tibble::tibble(encounter_and_visit_type = ty$label, patients = ty$admissions)
  # Years with fewer than 11 patients are folded. Dates are shifted back by up
  # to a year per patient, so these are not the real calendar years.
  y <- .fc_q(con, "with n as (select yr, count(*)::double as n, count(distinct patient_id)::double as pts from bc_vit group by 1)
    select case when yr is null then '(no date)' when pts < 11 then '(years with few patients)' else yr::varchar end as label,
      sum(n) as n, case when count(*) = 1 then max(pts) end as pts from n group by 1 order by 1")
  out$vitals_years <- tibble::tibble(shifted_year = y$label, vitals_rows = .fc_small(y$n),
    patients = ifelse(is.na(y$pts), "", .fc_small(y$pts)))

  # 27h. When inpatient orders stop, relative to discharge. bc_med holds orders
  # on the admission's own encounter; cancelled orders (discontinued before
  # their start) are left out, as in the app.
  DBI::dbExecute(con, "create or replace temp table bc_stop as
    select encounter_id, discharge_date as dis, medication_order_start_date as s, abx,
           medication_order_end_date as e, medication_order_discontinued_date as dc,
           least(medication_order_end_date, medication_order_discontinued_date) as first_stop,
           regexp_matches(upper(concat_ws(' ', medication_generic_name, medication_name)), 'FUROSEMIDE|BUMETANIDE|TORSEMIDE')
             and regexp_matches(upper(coalesce(medication_route, '')), '^IV|INTRAVENOUS|INJECTION') as loop_iv
    from bc_med
    where grp = 'Inpatient order' and medication_order_start_date is not null and discharge_date is not null
      and (medication_order_discontinued_date is null or medication_order_discontinued_date >= medication_order_start_date)")
  on.exit(try(DBI::dbExecute(con, "drop table if exists bc_stop"), silent = TRUE), add = TRUE)
  groups <- c("All drugs" = "true", "Antibiotics (not topical)" = "abx", "IV loop diuretics" = "loop_iv")
  stops <- c("scheduled end date" = "e", "discontinued date" = "dc", "earlier of the two" = "first_stop")
  when <- c("no date" = "x is null", "before the start" = "x < s", "before the discharge day" = "x >= s and x < dis",
    "on the discharge day" = "x >= s and x = dis", "1-7 days after discharge" = "x >= s and x - dis between 1 and 7",
    "8-30 days after" = "x >= s and x - dis between 8 and 30", "31-364 days after" = "x >= s and x - dis between 31 and 364",
    "365 days or more after" = "x >= s and x - dis >= 365")
  out$inpatient_stop_vs_discharge <- do.call(rbind, lapply(names(groups), function(g) {
    cols <- lapply(stops, function(col) {
      q <- .fc_q(con, sprintf("with o as (select s, dis, %s as x from bc_stop where %s) select count(*)::double as n, %s from o",
        col, groups[[g]], paste(sprintf("count(*) filter (where %s)::double as w%d", when, seq_along(when)), collapse = ", ")))
      c(.fc_small(q$n), pct(unlist(q[1, -1]), q$n))
    })
    tibble::tibble(drugs = g, stop_falls = c("(orders)", names(when)), scheduled_end = cols[[1]],
      discontinued = cols[[2]], earlier_of_the_two = cols[[3]])
  }))
  # One row per stay: the day its last order stops, taking the earlier date
  out$last_inpatient_stop <- do.call(rbind, lapply(names(groups), function(g) {
    q <- .fc_q(con, sprintf("with a as (
        select encounter_id, any_value(dis) as dis, max(first_stop) as last, max(s) as last_start,
               bool_or(first_stop is null) as open
        from bc_stop where %s group by 1)
      select count(*)::double as n, count(*) filter (where not open and last < dis)::double as bef,
        count(*) filter (where not open and last = dis)::double as onday,
        count(*) filter (where not open and last > dis)::double as aft,
        count(*) filter (where open)::double as never,
        count(*) filter (where last_start >= dis - 1)::double as late from a", groups[[g]]))
    tibble::tibble(drugs = g, measure = c("Stays with an inpatient order", "... last order stops before the discharge day",
        "... on the discharge day", "... after discharge", "... at least one order has no stop date",
        "... a new order in the last 2 days of the stay"),
      value = c(.fc_small(q$n), pct(unlist(q[1, -1]), q$n)))
  }))

  # 27i. Where each table's rows come from
  link <- c(diagnoses = "diagnoses_encounter_id", medication_orders = "medication_orders_encounter_id", lab = "lab_encounter_id")
  k <- .fc_q(con, paste(sprintf("select '%s' as tbl, coalesce(e.setting, case when nullif(trim(t.%s), '') is null
        then 'No encounter link' else 'Encounter not in the download' end) as setting,
      count(*)::double as n, count(distinct t.patient_id)::double as pts
    from std_%s t left join bc_enc e on e.encounter_id = t.%s and e.patient_id = t.patient_id group by 1, 2",
    names(link), link, names(link), link), collapse = " union all "))
  k <- k[order(k$tbl, -k$n), ]
  out$rows_by_encounter_kind <- tibble::tibble(table = k$tbl, rows_from = k$setting, rows = .fc_small(k$n),
    share = .fc_share(k$n, stats::ave(k$n, k$tbl, FUN = sum)), patients = .fc_small(k$pts))
  out
}

if (sys.nframe() == 0L) {
  real <- Sys.getenv("PE_REAL_DATA")
  if (!nzchar(real)) {
    cat("Set PE_REAL_DATA to your export folder first (see the top of this file).\n")
    quit(status = 1L, save = "no")
  }
  real <- path.expand(real)
  if (startsWith(normalizePath(real, winslash = "/"), normalizePath(".", winslash = "/"))) {
    cat("PE_REAL_DATA points inside this repository. Move the data outside the repo first.\n")
    quit(status = 1L, save = "no")
  }
  suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
  # Large downloads come as many files that can repeat rows. The loader counts
  # a repeated row once from schema version 10 on; older loaders would inflate
  # every count here.
  if (PE_SCHEMA_VERSION < 10L) {
    cat("This copy of the app counts rows repeated across split files more than once.\n")
    cat("Run this check from a version that has the split-export fix (PR 27).\n")
    quit(status = 1L, save = "no")
  }
  source("tools/validate/fresno_checks.R", local = (fc <- new.env()))
  list2env(mget(c(".fc_small", ".fc_share", ".fc_q", ".fc_labels", "fc_export_files"), envir = fc), environment())
  cat("Loading (first time can take several minutes)...\n")
  con <- pe_build_db(real)
  res <- c(list(export_files = fc_export_files(con)), builder_checks(con))
  old <- options(width = 200)
  for (nm in names(res)) {
    cat("\n## ", nm, "\n", sep = "")
    print(as.data.frame(res[[nm]]), row.names = FALSE)
  }
  options(old)
  pe_close(pe_paths(real)$db)
}
