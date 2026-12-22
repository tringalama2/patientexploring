# Table reach (M8 design section 6, rule 9): does this download hold the
# medication history a baseline or washout needs? A limited export hides
# earlier orders, and "not found" must then read "not known", never "no".

# One row: where medication orders start; whether enough patients have an order
# from a clinic encounter; and whether enough of the cohort has any order from
# before the `days` before admission. The last one catches a download cut to a
# window around an index event: its first order can be years before some
# patients' admissions while holding only weeks of history for each (M8 final
# review). The encounter kind comes from the order's own flag, or the
# encounters table when the flag is blank; when neither knows, it isn't counted
# as a clinic order.
.reach_sql <- function(days, units = "s_units") {
  sprintf(paste0(
    "create or replace temp table s_reach as\n",
    "with enc as (\n",
    "  select encounter_id, bool_or(coalesce(encounter_is_inpatient, false) or coalesce(is_ed_visit, false)) as hospital\n",
    "  from std_encounters where encounter_id is not null group by 1\n),\n",
    "clinic as (\n",
    "  select count(distinct m.patient_id)::double as n\n",
    "  from std_medication_orders m left join enc e on e.encounter_id = m.medication_orders_encounter_id\n",
    "  where not coalesce(m.medication_orders_encounter_is_inpatient, false) and not coalesce(e.hospital, false)\n",
    "    and (m.medication_orders_encounter_is_inpatient is not null or e.encounter_id is not null)\n),\n",
    "hist as (\n",
    "  select avg((f.first_order < u.t0 - %d)::integer) as share\n",
    "  from ", units, " u join (select patient_id, min(medication_order_start_date) as first_order\n",
    "    from std_medication_orders group by 1) f using (patient_id)\n),\n",
    "pts as (select count(distinct patient_id)::double as n from std_medication_orders)\n",
    "select (select quantile_disc(medication_order_start_date, %s) from std_medication_orders) as med_start,\n",
    "       coalesce(clinic.n / nullif(pts.n, 0), 0) as clinic_share,\n",
    "       coalesce(clinic.n / nullif(pts.n, 0), 0) >= %s as has_clinic,\n",
    "       coalesce(hist.share, 0) >= %s as has_history\n",
    "from clinic, pts, hist"), as.integer(days), PE_REACH_QUANTILE, PE_MIN_CLINIC_SHARE, PE_MIN_HISTORY_SHARE)
}

# TRUE when the `days` before unit u's time zero are covered (s_reach r).
.reach_ok_sql <- function(days) {
  sprintf("coalesce(r.has_clinic and r.has_history and r.med_start <= u.t0 - %d, false)", as.integer(days))
}

# Pathway B: how many study units have a washout the download doesn't cover.
# Runs after the study's steps, while s_units exists.
.washout_reach <- function(con, days) {
  DBI::dbExecute(con, .reach_sql(days))
  on.exit(try(DBI::dbExecute(con, "drop table if exists s_reach"), silent = TRUE))
  DBI::dbGetQuery(con, sprintf("select u.unit_id, %s as covered from s_units u cross join s_reach r", .reach_ok_sql(days)))
}

# Checks on a study's medication sets that need the data (plan M8 task 3):
# which drugs the treatment (or the exposure) shares with the comparison
# treatment, the outcome or a covariate. Runs while the study's code sets are
# registered. The messages go into exports, so a drug ordered for fewer than
# 11 patients is never named: with a blank generic name it is the raw order
# text (M8 final review).
.shared_drugs <- function(con, study, a, b) {
  drugs <- function(id) sprintf(
    "select distinct %s as drug, coalesce(upper(trim(m.medication_route)), '') as route\n  from std_medication_orders m where %s",
    .drug_expr("m"), .med_match_for(study, id))
  r <- DBI::dbGetQuery(con, sprintf(paste0("with a as (%s), b as (%s), both_ as (select * from a intersect select * from b),\n",
    "pts as (select %s as drug, count(distinct m.patient_id)::double as n from std_medication_orders m group by 1)\n",
    "select drug, any_value(pts.n) as patients, (select count(*) from a)::double as n_a, (select count(*) from b)::double as n_b,\n",
    "       (select count(*) from both_)::double as n_both\n",
    "from both_ join pts using (drug) group by drug order by drug"), drugs(a), drugs(b), .drug_expr("m")))
  list(drugs = ifelse(r$patients > PE_SMALL_CELL_MAX, r$drug, NA_character_),
    identical = nrow(r) > 0 && r$n_both[1] == r$n_a[1] && r$n_both[1] == r$n_b[1])
}
.shared_words <- function(d) {
  named <- sort(unique(d[!is.na(d)]))
  .fmt_list(c(tolower(utils::head(named, 5)), if (length(named) > 5) sprintf("%d more", length(named) - 5L),
    if (anyNA(d)) sprintf("drugs ordered for fewer than %d patients", PE_SMALL_CELL_MAX + 1L)))
}

.set_drug_checks <- function(con, study, lib) {
  if (!length(study$custom_codesets)) return(NULL)
  tte <- identical(study$pathway, "tte")
  is_med <- function(v) isTRUE(lib[[v]]$custom) && startsWith(lib[[v]]$template, "med_")
  others <- Filter(is_med, .with_parts(study, unique(c(study$outcome$variable, as.character(unlist(study$covariates))))))
  out <- list()
  if (!tte) {
    # every medication the exposure is built from, also inside a combination
    exs <- Filter(is_med, .with_parts(study, study$exposure$variable))
    whole <- identical(exs, study$exposure$variable)
    for (ex in exs) for (v in setdiff(others, exs)) {
      s <- .shared_drugs(con, study, lib[[ex]]$params$codeset, lib[[v]]$params$codeset)
      s$identical <- s$identical && whole # part of a combination isn't all of it
      if (!length(s$drugs)) next
      out[[v]] <- if (s$identical) .feas_row(paste0("exposure_in_", v), length(s$drugs), 0, "hard_fail",
        sprintf("%s matches the same drugs as the exposure, so the two can't be told apart. Take it out.", lib[[v]]$label)) else
        .feas_row(paste0("exposure_in_", v), length(s$drugs), 0, "soft_fail",
          sprintf("%s and the exposure both include %s. Adjusting for part of the exposure can distort the result.", lib[[v]]$label, .shared_words(s$drugs)))
      if (!s$identical && identical(v, study$outcome$variable)) out[[v]]$message <-
        sprintf("The outcome (%s) and the exposure both include %s, so they are linked by definition.", lib[[v]]$label, .shared_words(s$drugs))
    }
    return(do.call(rbind, unname(out)))
  }
  st <- study$strategies
  arms <- st$treat
  if (.active_comparator(study)) {
    arms <- c(arms, st$control)
    s <- .shared_drugs(con, study, st$treat, st$control)
    if (s$identical) {
      out$same <- .feas_row("same_drugs", length(s$drugs), 0, "hard_fail",
        "The two treatments match the same drugs in this download, so there is nothing to compare.")
    } else if (length(s$drugs)) {
      out$overlap <- .feas_row("shared_drugs", length(s$drugs), 0, "soft_fail",
        sprintf("Both treatments include %s. A patient with orders matching both counts in the intervention group.", .shared_words(s$drugs)))
    }
  }
  for (v in others) {
    d <- unlist(lapply(arms, function(a) .shared_drugs(con, study, a, lib[[v]]$params$codeset)$drugs))
    if (length(d)) {
      out[[v]] <- .feas_row(paste0("treatment_in_", v), length(d), 0, "hard_fail",
        sprintf("%s includes %s, which is also part of a treatment being compared. Take it out of one of them.", lib[[v]]$label, .shared_words(d)))
    }
  }
  do.call(rbind, unname(out))
}

# Medication outcomes (finding 10 of the M8 final review), lab changes and
# kidney injury: patients whose first order or change came before the day
# counting starts have no usable outcome.
# They leave after time zero, so the app says how that can bias the result.
.early_start_check <- function(data, study, lib) {
  early <- data[["started_early"]]
  if (is.null(early) || !any(early)) return(NULL)
  ov <- lib[[study$outcome$variable]]
  day <- ov$params$from_day
  lab <- isTRUE(ov$marks_early)
  tte <- identical(study$pathway, "tte")
  gap <- if (tte && length(unique(data$treated)) == 2L) diff(100 * tapply(early, data$treated, mean)) else 0
  uneven <- abs(gap) > PE_MAX_EARLY_GAP
  if (!uneven && mean(early) <= 0.05) return(NULL)
  .feas_row("early_starts", round(100 * mean(early), 1), 5, "soft_fail", paste0(
    if (lab) paste0(if (mean(early) > 0.05) "More than 5% of patients" else "Some patients",
      " had already met the outcome definition when counting started, so it wasn't a new event; they are left out.") else if (mean(early) > 0.05) sprintf("More than 5%% of patients had a first order before day %d, too early to count as the outcome; they are left out.", day) else
      sprintf("Patients whose first order came before day %d are left out.", day),
    if (uneven) sprintf(" This happened more often in the %s group, which can bias the comparison.", if (gap > 0) "intervention" else "comparison") else ""))
}

# The warning when many patients' washout can't be checked (rule 9).
.washout_check <- function(covered) {
  gap <- if (length(covered)) mean(!covered) else 0
  if (gap <= PE_MAX_UNKNOWN_HISTORY) return(NULL)
  .feas_row("washout_history", round(100 * gap), 100 * PE_MAX_UNKNOWN_HISTORY, "soft_fail",
    paste("For more than 20% of patients this download doesn't hold the medication history needed to confirm they were new users.",
      "Some may already have been on the treatment. Export medication orders for all encounters, clinic visits included, reaching back past the washout."))
}
