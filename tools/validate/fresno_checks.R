# Spike Task 8: checks on a REAL Fresno export. Run on Steve's machine only.
#
# Prints AGGREGATES ONLY to the console: counts and shares. No patient IDs,
# encounter IDs, dates, or free text, and every count from 1 to 10 is shown
# as "<11" (with its share hidden). Nothing is written to the repo.
#
# Usage (from the repo root):
#   1. In your user-level ~/.Renviron (NOT the repo's), add a line
#        PE_REAL_DATA=~/PEDB/<your export folder>
#      and restart R.
#   2. Rscript tools/validate/fresno_checks.R
#   3. Read the output. If it looks right (aggregates only), paste it into
#      docs/spike-results.md.
#
# The checks answer dev spec open items O2-O5 and design 4.1:
#   1 data_source values per table (O2)          5 BILLING CPT presence (O4)
#   2 Yes/No flag spellings (O3)                 6 LOS = 0 and fractional LOS (O5)
#   3 POA completeness (O3)                      7 load issues per column
#   4 principal-diagnosis rule and DRG agreement (O4)
#                                                8 files used and rows per table
#                                                9 diagnosis type values on admissions (O4)
#                                               10 shapes of values that failed to cast
#                                               11 a candidate principal-diagnosis rule (O4)
#                                               12 height after parsing (inches)
# v1 milestone 1 (d_admissions, d_admission_dx):
#  13 discharge dispositions (real in-hospital death spelling)
#  14 financial classes on admissions (insurance groups for milestone 2)
#  15 encounter rows per hospital admission id
#  16 admissions summary (principal, LOS source, death)
#  17 PE (I26) cohort sizes under both cohort rules
#  18 where a specified insurance class can be found (check 14 showed almost
#     every admission's own coverage row is "*Unspecified")
# v1 milestone 5 (pathway B):
#  19 when TAVR (CPT 33361-33366) is billed relative to admission: decides
#     whether the 2-day grace period fits T5

.fc_small <- function(n) {
  out <- format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  out[!is.na(n) & n >= 1 & n <= 10] <- "<11"
  out
}
.fc_share <- function(num, den) {
  s <- ifelse(den > 0, sprintf("%.1f%%", 100 * num / den), NA_character_)
  s[!is.na(num) & num >= 1 & num <= 10] <- "hidden"
  s
}
.fc_q <- function(con, sql) tibble::as_tibble(DBI::dbGetQuery(con, sql))
# Category labels with counts: labels on fewer than 11 admissions, longer than
# 60 characters, or beyond the 30 most common are folded into one row, so a
# rare free-text value can never be shown.
.fc_labels <- function(df) {
  df$label[is.na(df$label)] <- "(empty)"
  df <- df[order(-df$n), ]
  show <- df$n >= 11 & nchar(df$label) <= 60
  show[cumsum(show) > 30] <- FALSE
  out <- tibble::tibble(label = df$label[show], admissions = df$n[show])
  if (any(!show)) {
    out <- rbind(out, tibble::tibble(label = "(other labels, each rare or long)", admissions = sum(df$n[!show])))
  }
  out$admissions <- .fc_small(out$admissions)
  out
}

#' Run the Fresno export checks
#' @param con connection from pe_build_db()
#' @param data_dir the export folder; needed only for check 10, which re-reads
#'   the files of columns with failed casts
#' @return a named list of tibbles, aggregates only
fresno_checks <- function(con, data_dir = NULL) {
  start <- format(PE_ENROLL_START)
  end <- format(PE_DATA_END)
  out <- list()

  # 1. data_source values per table (all rows, before the Fresno filter)
  s <- .fc_q(con, "SELECT table_name, data_source, n_rows FROM _meta_sources ORDER BY table_name, n_rows DESC")
  s$is_fresno_value <- s$data_source == PE_FRESNO_SOURCE
  s$n_rows <- .fc_small(s$n_rows)
  out$data_source <- s

  # 2. raw spellings of the Yes/No flag columns
  f <- .fc_q(con, "SELECT table_name, column_name, raw_value, n FROM _meta_flag_values ORDER BY table_name, column_name, n DESC")
  rv <- toupper(trimws(f$raw_value))
  f$read_as <- ifelse(rv %in% PE_FLAG_YES, "Yes",
    ifelse(rv %in% PE_FLAG_NO, "No",
      ifelse(rv %in% PE_FLAG_UNKNOWN, "Unknown (NULL)", "NOT RECOGNIZED")
    )
  )
  f$read_as[is.na(f$raw_value)] <- "(empty)"
  f$n <- .fc_small(f$n)
  out$flag_spellings <- f

  adm_cte <- sprintf("adm AS (
    SELECT encounter_id FROM std_encounters
    WHERE is_inpatient_admission AND encounterdate BETWEEN DATE '%s' AND DATE '%s')", start, end)

  # 3. POA completeness on inpatient admissions in the enrollment window
  poa <- .fc_q(con, sprintf("WITH %s,
    per AS (
      SELECT a.encounter_id,
             count(d.diagnoses_encounter_id) AS n_dx,
             count(d.diagnosis_present_on_admission) AS n_poa
      FROM adm a LEFT JOIN std_diagnoses d ON d.diagnoses_encounter_id = a.encounter_id
      GROUP BY a.encounter_id)
    SELECT count(*)::DOUBLE AS admissions,
           count(*) FILTER (WHERE n_dx > 0)::DOUBLE AS with_any_diagnosis,
           count(*) FILTER (WHERE n_poa > 0)::DOUBLE AS with_any_poa_value,
           sum(n_dx)::DOUBLE AS diagnosis_rows,
           sum(n_poa)::DOUBLE AS diagnosis_rows_with_poa
    FROM per", adm_cte))
  out$poa <- tibble::tibble(
    measure = c(
      "Inpatient admissions in window", "with >= 1 diagnosis row",
      "with >= 1 POA value (Y or N)", "Diagnosis rows on those admissions",
      "Diagnosis rows with a POA value"
    ),
    count = .fc_small(unlist(poa[1, ])),
    share = c(
      "", .fc_share(poa$with_any_diagnosis, poa$admissions),
      .fc_share(poa$with_any_poa_value, poa$admissions), "",
      .fc_share(poa$diagnosis_rows_with_poa, poa$diagnosis_rows)
    )
  )

  # 4. principal diagnosis rule (design 4.1) and agreement with DRG
  pr <- .fc_q(con, sprintf("WITH %s,
    per AS (
      SELECT a.encounter_id,
             count(*) FILTER (WHERE d.diagnosis_hospital_diagnosis AND d.principal_problem_diagnosis) AS n_principal,
             count(*) FILTER (WHERE d.visit_primary_diagnosis) AS n_visit_primary
      FROM adm a LEFT JOIN std_diagnoses d ON d.diagnoses_encounter_id = a.encounter_id
      GROUP BY a.encounter_id)
    SELECT CASE WHEN n_principal = 1 THEN '1 exactly one principal (hospital + principal problem)'
                WHEN n_principal > 1 THEN '2 more than one principal'
                WHEN n_visit_primary > 0 THEN '3 none; visit_primary fallback used'
                ELSE '4 none at all' END AS rule_branch,
           count(*)::DOUBLE AS admissions
    FROM per GROUP BY 1 ORDER BY 1", adm_cte))
  tot <- sum(pr$admissions)
  pr$share <- .fc_share(pr$admissions, tot)
  pr$admissions <- .fc_small(pr$admissions)
  drg <- .fc_q(con, sprintf("WITH %s,
    top_drg AS (
      SELECT e.encounter_drg_code AS drg, count(*) AS n
      FROM std_encounters e JOIN adm USING (encounter_id)
      WHERE e.encounter_drg_code IS NOT NULL
      GROUP BY 1 ORDER BY n DESC LIMIT 10),
    pdx AS (
      SELECT e.encounter_drg_code AS drg, left(d.icd10_norm, 1) AS icd10_chapter_letter, count(*) AS n
      FROM std_encounters e JOIN adm USING (encounter_id)
      JOIN std_diagnoses d ON d.diagnoses_encounter_id = e.encounter_id
      WHERE d.diagnosis_hospital_diagnosis AND d.principal_problem_diagnosis
      GROUP BY 1, 2),
    ranked AS (
      SELECT p.*, row_number() OVER (PARTITION BY p.drg ORDER BY p.n DESC) AS rk
      FROM pdx p JOIN top_drg t USING (drg))
    SELECT r.drg, t.n::DOUBLE AS drg_admissions, r.rk AS rank_in_drg,
           r.icd10_chapter_letter, r.n::DOUBLE AS n_principal_dx
    FROM ranked r JOIN top_drg t USING (drg)
    WHERE r.rk <= 3 ORDER BY t.n DESC, r.rk", adm_cte))
  drg$drg_admissions <- .fc_small(drg$drg_admissions)
  drg$n_principal_dx <- .fc_small(drg$n_principal_dx)
  out$principal_dx_rule <- pr
  out$principal_dx_by_drg <- drg

  # 5. BILLING CPT presence on admissions
  b <- .fc_q(con, sprintf("WITH %s,
    billed AS (SELECT DISTINCT billing_encounter_id AS encounter_id FROM std_billing
               WHERE billing_procedure_code IS NOT NULL)
    SELECT count(*)::DOUBLE AS admissions,
           count(b.encounter_id)::DOUBLE AS with_cpt
    FROM adm a LEFT JOIN billed b USING (encounter_id)", adm_cte))
  out$billing_cpt <- tibble::tibble(
    measure = c("Inpatient admissions in window", "with >= 1 BILLING row with a procedure code"),
    count = .fc_small(c(b$admissions, b$with_cpt)),
    share = c("", .fc_share(b$with_cpt, b$admissions))
  )

  # 6. length of stay
  l <- .fc_q(con, sprintf("WITH %s
    SELECT count(*)::DOUBLE AS admissions,
           count(*) FILTER (WHERE e.encounter_los_in_days = 0)::DOUBLE AS los_zero,
           count(*) FILTER (WHERE e.encounter_los_in_days IS NULL)::DOUBLE AS los_missing,
           count(e.encounter_los_in_fract_days)::DOUBLE AS fract_present
    FROM std_encounters e JOIN adm USING (encounter_id)", adm_cte))
  out$los <- tibble::tibble(
    measure = c("Inpatient admissions in window", "LOS in days = 0", "LOS in days missing", "Fractional LOS present"),
    count = .fc_small(unlist(l[1, ])),
    share = c("", .fc_share(l$los_zero, l$admissions), .fc_share(l$los_missing, l$admissions),
              .fc_share(l$fract_present, l$admissions))
  )

  # 7. load issues
  li <- .fc_q(con, "SELECT table_name, column_name, issue, n_failed FROM _load_issues ORDER BY n_failed DESC")
  li$n_failed <- .fc_small(li$n_failed)
  out$load_issues <- li

  # 8. what was loaded: files per status and rows per table (Fresno filter,
  # de-duplication of person-level tables)
  fl <- .fc_q(con, "SELECT status, coalesce(table_name, '-') AS table_name, count(*)::DOUBLE AS files
                    FROM _meta_load GROUP BY 1, 2 ORDER BY 1, 2")
  out$files <- fl
  tr <- .fc_q(con, "SELECT table_name, n_files, n_rows_read, n_rows_kept, n_dropped_non_fresno,
                           n_missing_columns FROM _meta_tables ORDER BY table_name")
  for (cl in c("n_rows_read", "n_rows_kept", "n_dropped_non_fresno")) tr[[cl]] <- .fc_small(tr[[cl]])
  out$tables <- tr

  # 9. how diagnoses on admissions are typed, against the principal flags (O4:
  # the hospital + principal-problem rule found 0 or several principals on
  # most admissions). Code labels only; values over 40 characters are cut.
  dt <- .fc_q(con, sprintf("WITH %s
    SELECT left(coalesce(d.diagnosis_type, '(empty)'), 40) AS diagnosis_type,
           left(coalesce(d.diagnosis_event_type, '(empty)'), 40) AS diagnosis_event_type,
           d.diagnosis_hospital_diagnosis AS hospital_dx,
           d.principal_problem_diagnosis AS principal_problem,
           d.visit_primary_diagnosis AS visit_primary,
           count(*)::DOUBLE AS diagnosis_rows,
           count(DISTINCT d.diagnoses_encounter_id)::DOUBLE AS admissions
    FROM std_diagnoses d JOIN adm a ON d.diagnoses_encounter_id = a.encounter_id
    GROUP BY ALL ORDER BY diagnosis_rows DESC LIMIT 40", adm_cte))
  dt$diagnosis_rows <- .fc_small(dt$diagnosis_rows)
  dt$admissions <- .fc_small(dt$admissions)
  out$diagnosis_types <- dt

  # 10. shapes of values that failed to cast: digits shown as 9 and letters as
  # a, so "5' 7\"" reads 9' 9". Shapes, not values; top 10 per column.
  if (!is.null(data_dir)) {
    failed <- unique(li[li$issue == "cast_failed", c("table_name", "column_name")])
    dict <- pe_dictionary("v1")
    files <- .fc_q(con, "SELECT file, table_name FROM _meta_load WHERE status = 'use'")
    # The app's connection has file access switched off; re-read the CSVs
    # with a separate in-memory connection.
    rc <- DBI::dbConnect(duckdb::duckdb())
    on.exit(DBI::dbDisconnect(rc, shutdown = TRUE), add = TRUE)
    .create_macros(rc)
    shapes <- lapply(seq_len(nrow(failed)), function(i) {
      t <- failed$table_name[i]
      cl <- failed$column_name[i]
      ty <- dict$type[dict$table == t & dict$column == cl]
      if (!length(ty) || ty == "flag") return(NULL) # flags: see check 2
      f <- files$file[files$table_name == t]
      if (!length(f)) return(NULL)
      full <- normalizePath(file.path(data_dir, f), winslash = "/")
      raw <- sprintf("read_csv(%s, all_varchar = true, union_by_name = true, strict_mode = false)", .sql_list(full))
      ok <- switch(ty,
        date = sprintf("pe_date(%s) IS NOT NULL", .qi(cl)),
        integer = sprintf("pe_int(%s) IS NOT NULL", .qi(cl)),
        double = sprintf("TRY_CAST(trim(%s) AS DOUBLE) IS NOT NULL", .qi(cl))
      )
      r <- .fc_q(rc, sprintf(
        "SELECT regexp_replace(regexp_replace(left(trim(%s), 30), '[0-9]', '9', 'g'), '[A-Za-z]', 'a', 'g') AS shape,
                count(*)::DOUBLE AS n
         FROM %s WHERE nullif(trim(%s), '') IS NOT NULL AND NOT (%s)
         GROUP BY 1 ORDER BY n DESC LIMIT 10", .qi(cl), raw, .qi(cl), ok
      ))
      if (!nrow(r)) return(NULL)
      tibble::tibble(table_name = t, column_name = cl, shape = r$shape, n = .fc_small(r$n))
    })
    out$failed_value_shapes <- do.call(rbind, c(list(tibble::tibble(
      table_name = character(0), column_name = character(0), shape = character(0), n = character(0)
    )), shapes))
  }

  # 11. a candidate principal-diagnosis rule (O4). Among the admission's
  # diagnoses flagged principal problem, take the most hospital-like type
  # (Hospital Problem, then Problem List, then Encounter Diagnosis, then any
  # other); if that leaves several, prefer one still active at discharge,
  # then the latest start. Agreement: is the picked code also among the
  # admission's billing diagnoses (same full code, or same 3-character
  # category)?
  pr2 <- .fc_q(con, sprintf("WITH %s,
    cand AS (
      SELECT d.diagnoses_encounter_id AS encounter_id, d.icd10_norm,
             CASE d.diagnosis_type WHEN 'Hospital Problem' THEN 1 WHEN 'Problem List' THEN 2
                                   WHEN 'Encounter Diagnosis' THEN 3 ELSE 4 END AS lvl,
             (d.diagnosis_end_date IS NULL OR d.diagnosis_end_date >= e.encounterdischargedate) AS active,
             d.diagnosis_start_date
      FROM std_diagnoses d
      JOIN adm a ON d.diagnoses_encounter_id = a.encounter_id
      JOIN std_encounters e ON e.encounter_id = a.encounter_id
      WHERE d.principal_problem_diagnosis),
    best AS (SELECT * FROM cand QUALIFY lvl = min(lvl) OVER (PARTITION BY encounter_id)),
    per AS (
      SELECT encounter_id, min(lvl) AS lvl, count(*) AS n_rows, count(DISTINCT icd10_norm) AS n_codes,
             count(*) FILTER (WHERE active) AS n_active,
             arg_max(icd10_norm, (active::INT, coalesce(diagnosis_start_date, DATE '1900-01-01'))) AS picked
      FROM best GROUP BY encounter_id),
    billed AS (
      SELECT diagnoses_encounter_id AS encounter_id, list(DISTINCT icd10_norm) AS codes,
             list(DISTINCT left(icd10_norm, 3)) AS cats
      FROM std_diagnoses WHERE diagnosis_type = 'Billing Diagnosis' GROUP BY 1)
    SELECT CASE p.lvl WHEN 1 THEN '1 Hospital Problem' WHEN 2 THEN '2 Problem List'
                      WHEN 3 THEN '3 Encounter Diagnosis' WHEN 4 THEN '4 other type'
                      ELSE '5 no principal problem' END AS level_used,
           CASE WHEN p.encounter_id IS NULL THEN '-'
                WHEN p.n_codes = 1 THEN 'one code'
                WHEN p.n_active = 1 THEN 'several codes, one active at discharge'
                ELSE 'several codes, latest start' END AS how_picked,
           count(*)::DOUBLE AS admissions,
           count(*) FILTER (WHERE list_contains(b.codes, p.picked))::DOUBLE AS same_code_billed,
           count(*) FILTER (WHERE list_contains(b.cats, left(p.picked, 3)))::DOUBLE AS same_category_billed
    FROM adm a LEFT JOIN per p USING (encounter_id) LEFT JOIN billed b USING (encounter_id)
    GROUP BY ALL ORDER BY 1, 2", adm_cte))
  pr2$same_code_billed <- .fc_share(pr2$same_code_billed, pr2$admissions)
  pr2$same_category_billed <- .fc_share(pr2$same_category_billed, pr2$admissions)
  pr2$admissions <- .fc_small(pr2$admissions)
  out$principal_dx_candidate <- pr2

  # 12. height after parsing (inches): distribution, to confirm the units of
  # the plain-number values.
  h <- .fc_q(con, "SELECT count(vitals_height)::DOUBLE AS n,
                          quantile_cont(vitals_height, 0.05) AS p5,
                          quantile_cont(vitals_height, 0.50) AS p50,
                          quantile_cont(vitals_height, 0.95) AS p95,
                          count(*) FILTER (WHERE vitals_height > 96)::DOUBLE AS over_96
                   FROM std_vitals")
  out$height_inches <- tibble::tibble(
    measure = c("Heights parsed", "5th percentile", "median", "95th percentile", "over 96 (likely cm)"),
    value = c(.fc_small(h$n), sprintf("%.1f", c(h$p5, h$p50, h$p95)), .fc_small(h$over_96))
  )

  # Milestone 1 checks read d_admissions: inpatient admissions (no
  # observation stays) with T0 in the enrollment window.
  dadm <- sprintf("dadm AS (
    SELECT * FROM d_admissions
    WHERE NOT is_observation AND t0 BETWEEN DATE '%s' AND DATE '%s')", start, end)

  # 13. discharge dispositions: decides PE_DEATH_DISPOSITIONS (the real
  # spelling of in-hospital death).
  out$discharge_dispositions <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT discharge_disposition AS label, count(*)::DOUBLE AS n FROM dadm GROUP BY 1", dadm
  )))

  # 14. financial classes on coverage rows of admissions: milestone 2 maps
  # these labels to insurance groups (design 6: Medicare / Medi-Cal-Medicaid /
  # Commercial / Self-pay-Other).
  out$financial_classes <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT c.coverage_financial_class AS label, count(DISTINCT a.encounter_id)::DOUBLE AS n
     FROM dadm a JOIN std_coverage c ON c.coverage_encounter_id = a.encounter_id GROUP BY 1", dadm
  )))

  # 15. encounter rows per hospital admission id: does one stay span several
  # encounter rows (which would need de-duplicating before counting stays)?
  rh <- .fc_q(con, sprintf(
    "WITH %s, per AS (
       SELECT hospital_admission_id, count(*) AS k FROM dadm GROUP BY 1)
     SELECT CASE WHEN hospital_admission_id IS NULL THEN 'no id'
                 WHEN k = 1 THEN '1' WHEN k = 2 THEN '2' ELSE '3+' END AS rows_per_id,
            sum(k)::DOUBLE AS admissions
     FROM per GROUP BY 1 ORDER BY 1", dadm
  ))
  rh$admissions <- .fc_small(rh$admissions)
  out$rows_per_hospital_admission <- rh

  # 16. admissions summary
  sm <- .fc_q(con, sprintf(
    "WITH %s SELECT count(*)::DOUBLE AS n,
       count(principal_dx)::DOUBLE AS princ,
       count(*) FILTER (WHERE los_source = 'fractional')::DOUBLE AS fract,
       count(*) FILTER (WHERE los_days IS NULL)::DOUBLE AS los_na,
       count(*) FILTER (WHERE inhospital_death)::DOUBLE AS died,
       count(*) FILTER (WHERE inhospital_death IS NULL)::DOUBLE AS death_na
     FROM dadm", dadm
  ))
  n_obs <- .fc_q(con, sprintf(
    "SELECT count(*)::DOUBLE AS n FROM d_admissions WHERE is_observation AND t0 BETWEEN DATE '%s' AND DATE '%s'",
    start, end
  ))$n
  out$admissions_summary <- tibble::tibble(
    measure = c(
      "Admissions in window", "Observation stays in window", "With a principal diagnosis",
      "LOS from fractional days", "LOS missing", "In-hospital death", "Disposition missing"
    ),
    value = c(
      .fc_small(sm$n), .fc_small(n_obs), .fc_share(sm$princ, sm$n), .fc_share(sm$fract, sm$n),
      .fc_share(sm$los_na, sm$n), .fc_share(sm$died, sm$n), .fc_share(sm$death_na, sm$n)
    )
  )

  # 17. PE (I26) cohort sizes: first qualifying admission per patient, T0 in
  # [PE_ENROLL_START, PE_DATA_END - 30], age >= 18 (design 4.1), under each
  # cohort rule, plus I26 admissions that principal-only drops for lack of a
  # principal flag.
  pe <- .fc_q(con, sprintf(
    "WITH elig AS (
       SELECT a.patient_id, a.encounter_id, a.t0, a.principal_dx,
              bool_or(x.poa_present) AS poa
       FROM d_admissions a JOIN d_admission_dx x USING (encounter_id)
       WHERE NOT a.is_observation AND starts_with(x.icd10_norm, 'I26')
         AND a.t0 BETWEEN DATE '%s' AND DATE '%s' AND a.age_at_t0 >= 18
       GROUP BY ALL)
     SELECT
       (SELECT count(DISTINCT patient_id) FROM elig WHERE poa)::DOUBLE AS n_poa,
       (SELECT count(DISTINCT patient_id) FROM elig WHERE starts_with(principal_dx, 'I26'))::DOUBLE AS n_princ,
       (SELECT count(*) FROM elig WHERE poa AND principal_dx IS NULL)::DOUBLE AS n_noflag",
    start, format(PE_DATA_END - 30)
  ))
  out$pe_cohort_sizes <- tibble::tibble(
    measure = c(
      "Patients: I26 coded + present on admission (default)",
      "Patients: I26 principal diagnosis only",
      "Admissions with I26 present on admission but no principal flag"
    ),
    value = .fc_small(c(pe$n_poa, pe$n_princ, pe$n_noflag))
  )

  # 18. Insurance: check 14 on the real export (2026-12-19) found almost every
  # admission's own coverage row "*Unspecified". Where else is a specified
  # financial class? Decides how milestone 2 builds the insurance variable:
  # the admission's own row, or the patient's latest specified row in the
  # 365 days up to T0 (the covariate lookback, dev spec 4.5).
  unspec <- "upper(trim(coalesce(c.coverage_financial_class, ''))) IN ('', '*UNSPECIFIED', 'UNSPECIFIED')"
  cov_cte <- sprintf("cov AS (
    SELECT a.encounter_id, c.coverage_financial_class AS fc,
           c.coverage_encounter_id = a.encounter_id AS on_adm,
           c.coverage_date BETWEEN a.t0 - INTERVAL 365 DAY AND a.t0 AS in_lookback,
           c.coverage_date IS NULL AS undated,
           NOT (%s) AS specified
    FROM dadm a JOIN std_coverage c ON c.patient_id = a.patient_id)", unspec)
  ins <- .fc_q(con, sprintf(
    "WITH %s, %s SELECT
       (SELECT count(*) FROM dadm)::DOUBLE AS n,
       count(DISTINCT encounter_id) FILTER (WHERE on_adm AND specified)::DOUBLE AS on_adm,
       count(DISTINCT encounter_id) FILTER (WHERE in_lookback AND specified)::DOUBLE AS lookback,
       count(DISTINCT encounter_id) FILTER (WHERE specified)::DOUBLE AS ever,
       count(*) FILTER (WHERE undated)::DOUBLE AS undated_rows,
       count(*)::DOUBLE AS rows
     FROM cov", dadm, cov_cte
  ))
  out$insurance_sources <- tibble::tibble(
    measure = c(
      "Admissions in window",
      "Specified class on the admission's own coverage row",
      "Specified class on any of the patient's rows dated T0-365 to T0",
      "Specified class on any of the patient's rows, any date"
    ),
    value = c(
      .fc_small(ins$n), .fc_share(ins$on_adm, ins$n), .fc_share(ins$lookback, ins$n),
      .fc_share(ins$ever, ins$n)
    )
  )
  out$financial_classes_lookback <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s, %s SELECT fc AS label, count(DISTINCT encounter_id)::DOUBLE AS n
     FROM cov WHERE in_lookback AND specified GROUP BY 1", dadm, cov_cte
  )))
  out$benefit_plan_types <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT c.coverage_benefit_plan_product_type AS label, count(DISTINCT a.encounter_id)::DOUBLE AS n
     FROM dadm a JOIN std_coverage c ON c.coverage_encounter_id = a.encounter_id GROUP BY 1", dadm
  )))

  # 19. TAVR timing (plan M5): days from admission to the billed service date
  # of a TAVR CPT on the admission, in bins. Pathway B assigns the arm by
  # this date within the grace period (2 days by default).
  tv <- .fc_q(con, sprintf(
    "WITH %s, tv AS (
       SELECT a.encounter_id, min(date_diff('day', a.t0, b.billing_service_date)) AS d,
              bool_or(b.billing_service_date > a.discharge_date) AS after_dc,
              bool_and(b.billing_service_date IS NULL) AS undated
       FROM dadm a JOIN std_billing b ON b.billing_encounter_id = a.encounter_id
       WHERE trim(b.billing_procedure_code) IN ('33361', '33362', '33363', '33364', '33365', '33366')
       GROUP BY 1)
     SELECT count(*)::DOUBLE AS n,
       count(*) FILTER (WHERE d < 0)::DOUBLE AS pre,
       count(*) FILTER (WHERE d = 0)::DOUBLE AS d0,
       count(*) FILTER (WHERE d = 1)::DOUBLE AS d1,
       count(*) FILTER (WHERE d = 2)::DOUBLE AS d2,
       count(*) FILTER (WHERE d BETWEEN 3 AND 7 AND NOT coalesce(after_dc, false))::DOUBLE AS d37,
       count(*) FILTER (WHERE d >= 8 AND NOT coalesce(after_dc, false))::DOUBLE AS d8,
       count(*) FILTER (WHERE d >= 3 AND coalesce(after_dc, false))::DOUBLE AS post,
       count(*) FILTER (WHERE undated)::DOUBLE AS undated
     FROM tv", dadm
  ))
  out$tavr_timing <- tibble::tibble(
    measure = c("Admissions with TAVR billed on them", "Service date before admission", "Day 0", "Day 1",
      "Day 2", "Days 3 to 7", "Day 8 or later, before discharge", "After discharge", "No service date"),
    value = c(.fc_small(tv$n), vapply(c(tv$pre, tv$d0, tv$d1, tv$d2, tv$d37, tv$d8, tv$post, tv$undated),
      function(x) if (x >= 1 && x <= 10) "<11" else .fc_share(x, tv$n), ""))
  )

  # 20. Are billed CPT service dates real procedure dates? (Steve, 2026-12-21,
  # after check 19 put every TAVR on day 0.) Three views, aggregates only:
  # (a) days from admission to the service date of every CPT billed on an
  # admission; if inpatient billing stamps the admission date, nearly all
  # fall on day 0. (b) For billed CPTs with a procedure order for the same
  # code on the same encounter, days from the order date to the service date.
  # (c) Days from admission to the order date of a TAVR order on the admission.
  bins <- function(x) sprintf(
    "count(*)::DOUBLE AS n,
     count(*) FILTER (WHERE %1$s IS NULL)::DOUBLE AS undated,
     count(*) FILTER (WHERE %1$s < 0)::DOUBLE AS neg,
     count(*) FILTER (WHERE %1$s = 0)::DOUBLE AS d0,
     count(*) FILTER (WHERE %1$s = 1)::DOUBLE AS d1,
     count(*) FILTER (WHERE %1$s = 2)::DOUBLE AS d2,
     count(*) FILTER (WHERE %1$s BETWEEN 3 AND 7)::DOUBLE AS d37,
     count(*) FILTER (WHERE %1$s >= 8)::DOUBLE AS d8", x)
  bin_tbl <- function(r, first, neg_label) tibble::tibble(
    measure = c(first, "No date", neg_label, "Day 0", "Day 1", "Day 2", "Days 3 to 7", "Day 8 or later"),
    value = c(.fc_small(r$n), vapply(c(r$undated, r$neg, r$d0, r$d1, r$d2, r$d37, r$d8),
      function(x) if (x >= 1 && x <= 10) "<11" else .fc_share(x, r$n), ""))
  )
  cpt <- .fc_q(con, sprintf(
    "WITH %s, b AS (
       SELECT date_diff('day', a.t0, b.billing_service_date) AS d
       FROM dadm a JOIN std_billing b ON b.billing_encounter_id = a.encounter_id
       WHERE nullif(trim(b.billing_procedure_code), '') IS NOT NULL)
     SELECT %s FROM b", dadm, bins("d")))
  adm_any <- .fc_q(con, sprintf(
    "WITH %s, b AS (
       SELECT a.encounter_id, bool_or(b.billing_service_date > a.t0) AS later
       FROM dadm a JOIN std_billing b ON b.billing_encounter_id = a.encounter_id
       WHERE nullif(trim(b.billing_procedure_code), '') IS NOT NULL GROUP BY 1)
     SELECT count(*)::DOUBLE AS n, count(*) FILTER (WHERE later)::DOUBLE AS later FROM b", dadm))
  out$cpt_service_days <- rbind(
    bin_tbl(cpt, "CPT lines billed on admissions in window", "Before admission"),
    tibble::tibble(measure = c("Admissions with any CPT billed", "... with any service date after day 0"),
      value = c(.fc_small(adm_any$n), .fc_share(adm_any$later, adm_any$n)))
  )
  ord <- .fc_q(con, sprintf(
    "WITH %s, b AS (
       SELECT b.billing_encounter_id AS enc, trim(b.billing_procedure_code) AS code, min(b.billing_service_date) AS svc
       FROM dadm a JOIN std_billing b ON b.billing_encounter_id = a.encounter_id
       WHERE nullif(trim(b.billing_procedure_code), '') IS NOT NULL GROUP BY 1, 2),
     o AS (
       SELECT p.procedure_orders_encounter_id AS enc, trim(p.procedure_cpt_code) AS code, min(p.procedure_order_date) AS od
       FROM std_procedure_orders p WHERE nullif(trim(p.procedure_cpt_code), '') IS NOT NULL GROUP BY 1, 2),
     m AS (SELECT b.*, o.od, date_diff('day', o.od, b.svc) AS d FROM b LEFT JOIN o USING (enc, code))
     SELECT (SELECT count(*) FROM m)::DOUBLE AS billed, (SELECT count(od) FROM m)::DOUBLE AS matched, %s
     FROM m WHERE od IS NOT NULL", dadm, bins("d")))
  out$cpt_vs_order <- rbind(
    tibble::tibble(measure = c("Billed CPT codes on admissions (one per code per admission)",
      "... with an order for the same CPT on the same encounter"),
      value = c(.fc_small(ord$billed), .fc_share(ord$matched, ord$billed))),
    bin_tbl(ord, "Matched codes: days from order date to service date", "Service date before order date")
  )
  tvo <- .fc_q(con, sprintf(
    "WITH %s, t AS (
       SELECT a.encounter_id, min(date_diff('day', a.t0, p.procedure_order_date)) AS d
       FROM dadm a JOIN std_procedure_orders p ON p.procedure_orders_encounter_id = a.encounter_id
       WHERE trim(p.procedure_cpt_code) IN ('33361', '33362', '33363', '33364', '33365', '33366')
       GROUP BY 1)
     SELECT %s FROM t", dadm, bins("d")))
  out$tavr_order_timing <- bin_tbl(tvo, "Admissions with a TAVR order on them", "Ordered before admission")

  # 21. Where can a real procedure date come from? (Steve, 2026-12-21: check
  # 20 showed every CPT billed on an admission is stamped with the admission
  # date.) Aggregates only. (a) Which code fields procedure orders fill and
  # how they link to admissions. (b) TAVR found in orders by code (CPT,
  # HCPCS, procedure or order code) or by name (TAVR / TAVI / transcatheter
  # aortic), with days from admission to the order date for orders dated
  # inside a stay. (c) TAVR CPTs billed on encounters other than the
  # admission (for example professional fees), dated inside a stay.
  tavr_codes <- "('33361', '33362', '33363', '33364', '33365', '33366')"
  po <- .fc_q(con, sprintf(
    "WITH %s SELECT count(*)::DOUBLE AS n,
       count(*) FILTER (WHERE nullif(trim(procedure_cpt_code), '') IS NOT NULL)::DOUBLE AS cpt,
       count(*) FILTER (WHERE nullif(trim(procedure_hcpcs_code), '') IS NOT NULL)::DOUBLE AS hcpcs,
       count(*) FILTER (WHERE nullif(trim(procedure_code), '') IS NOT NULL)::DOUBLE AS code,
       count(*) FILTER (WHERE nullif(trim(procedure_ord_code), '') IS NOT NULL)::DOUBLE AS ord,
       count(*) FILTER (WHERE procedure_order_date IS NOT NULL)::DOUBLE AS dated,
       count(*) FILTER (WHERE procedure_orders_encounter_id IN (SELECT encounter_id FROM d_admissions))::DOUBLE AS on_adm,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM dadm a WHERE a.patient_id = p.patient_id
         AND p.procedure_order_date BETWEEN a.t0 AND coalesce(a.discharge_date, a.t0)))::DOUBLE AS in_stay
     FROM std_procedure_orders p", dadm))
  out$procedure_order_fields <- tibble::tibble(
    measure = c("Procedure order rows", "with a CPT code", "with a HCPCS code", "with a procedure code",
      "with an order code", "with an order date", "on an admission's encounter id",
      "dated inside one of the patient's inpatient stays in window"),
    value = c(.fc_small(po$n), .fc_share(c(po$cpt, po$hcpcs, po$code, po$ord, po$dated, po$on_adm, po$in_stay), rep(po$n, 7)))
  )
  tavr_match <- sprintf(
    "(trim(p.procedure_cpt_code) IN %1$s OR trim(p.procedure_hcpcs_code) IN %1$s OR trim(p.procedure_code) IN %1$s
      OR trim(p.procedure_ord_code) IN %1$s
      OR regexp_matches(upper(concat_ws(' ', p.procedure_name, p.procedure_cpt_name, p.procedure_ord_name, p.procedure_hcpcs_name)),
         '\\bTAVR\\b|\\bTAVI\\b|TRANSCATHETER AORTIC'))", tavr_codes)
  tvp <- .fc_q(con, sprintf(
    "WITH %s, t AS (
       SELECT p.patient_id, p.procedure_order_date AS od,
              trim(p.procedure_cpt_code) IN %s AS by_cpt
       FROM std_procedure_orders p WHERE %s),
     s AS (
       SELECT a.encounter_id, min(date_diff('day', a.t0, t.od)) AS d
       FROM dadm a JOIN t ON t.patient_id = a.patient_id
         AND t.od BETWEEN a.t0 AND coalesce(a.discharge_date, a.t0)
       GROUP BY 1)
     SELECT (SELECT count(*) FROM t)::DOUBLE AS rows, (SELECT count(*) FILTER (WHERE by_cpt) FROM t)::DOUBLE AS rows_cpt,
            (SELECT count(DISTINCT patient_id) FROM t)::DOUBLE AS pts, %s FROM s", dadm, tavr_codes, tavr_match, bins("d")))
  out$tavr_orders <- rbind(
    tibble::tibble(measure = c("TAVR order rows (by code or name)", "... matched by CPT code", "Patients with a TAVR order"),
      value = c(.fc_small(tvp$rows), .fc_share(tvp$rows_cpt, tvp$rows), .fc_small(tvp$pts))),
    bin_tbl(tvp, "Admissions in window with a TAVR order dated inside the stay", "Before admission")
  )
  out$tavr_order_status <- .fc_labels(.fc_q(con, sprintf(
    "SELECT concat_ws(' / ', coalesce(p.procedure_status, '(no status)'), coalesce(p.procedure_category, '(no category)')) AS label,
            count(*)::DOUBLE AS n FROM std_procedure_orders p WHERE %s GROUP BY 1", tavr_match)))
  names(out$tavr_order_status)[2] <- "order_rows"
  tvb <- .fc_q(con, sprintf(
    "WITH %s, b AS (
       SELECT b.patient_id, b.billing_service_date AS sd, b.billing_encounter_id AS enc
       FROM std_billing b WHERE trim(b.billing_procedure_code) IN %s
         AND b.billing_encounter_id NOT IN (SELECT encounter_id FROM d_admissions)),
     s AS (
       SELECT a.encounter_id, min(date_diff('day', a.t0, b.sd)) AS d
       FROM dadm a JOIN b ON b.patient_id = a.patient_id AND b.sd BETWEEN a.t0 AND coalesce(a.discharge_date, a.t0)
       GROUP BY 1)
     SELECT (SELECT count(*) FROM b)::DOUBLE AS rows, %s FROM s", dadm, tavr_codes, bins("d")))
  out$tavr_billed_elsewhere <- rbind(
    tibble::tibble(measure = "TAVR CPT lines billed on encounters that are not admissions", value = .fc_small(tvb$rows)),
    bin_tbl(tvb, "Admissions in window with such a line dated inside the stay", "Before admission")
  )

  # 22. Can medication orders time a treatment within the stay? (Steve,
  # 2026-12-21: Fresno has no surgical procedures, so pathway B may use
  # medication strategies.) Aggregates only: linkage of orders to inpatient
  # stays, days from admission to the order start date, whether times are
  # filled, and the order modes, classes and pharmaceutical classes seen.
  mo <- "m AS (
    SELECT a.encounter_id, a.t0, a.discharge_date, o.*
    FROM dadm a JOIN std_medication_orders o ON o.medication_orders_encounter_id = a.encounter_id)"
  mlink <- .fc_q(con, sprintf(
    "WITH %s, %s SELECT (SELECT count(*) FROM dadm)::DOUBLE AS n_adm,
       count(DISTINCT encounter_id)::DOUBLE AS adm_with,
       count(*)::DOUBLE AS rows,
       count(*) FILTER (WHERE medication_order_start_date IS NOT NULL)::DOUBLE AS start_dated,
       count(*) FILTER (WHERE nullif(trim(medication_order_start_time), '') IS NOT NULL)::DOUBLE AS start_timed,
       count(*) FILTER (WHERE nullif(trim(medication_order_ordered_time), '') IS NOT NULL)::DOUBLE AS ord_timed
     FROM m", dadm, mo))
  mdays <- .fc_q(con, sprintf(
    "WITH %s, %s, d AS (SELECT date_diff('day', t0, medication_order_start_date) AS d FROM m)
     SELECT %s FROM d", dadm, mo, bins("d")))
  out$med_order_timing <- rbind(
    tibble::tibble(measure = c("Inpatient admissions in window", "... with any medication order on the admission",
      "Medication order rows on those admissions", "... with a start date", "... with a start time", "... with an ordered time"),
      value = c(.fc_small(mlink$n_adm), .fc_share(mlink$adm_with, mlink$n_adm), .fc_small(mlink$rows),
        .fc_share(c(mlink$start_dated, mlink$start_timed, mlink$ord_timed), rep(mlink$rows, 3)))),
    bin_tbl(mdays, "Orders: days from admission to start date", "Started before admission")
  )
  out$med_order_modes <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s, %s SELECT concat_ws(' / ', coalesce(medication_order_mode, '(no mode)'), coalesce(medication_order_class, '(no class)')) AS label,
            count(DISTINCT encounter_id)::DOUBLE AS n FROM m GROUP BY 1", dadm, mo)))
  out$med_pharm_classes <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s, %s SELECT medication_pharmaceutical_class AS label, count(DISTINCT encounter_id)::DOUBLE AS n
     FROM m GROUP BY 1", dadm, mo)))

  # 23. CAP and corticosteroids (plan M5b task 1): the new T5 is systemic
  # corticosteroids within the grace period vs none in community-acquired
  # pneumonia admissions. Aggregates only. CAP = J13, J14, J15, J16, J18, and
  # J12 except J12.82 (COVID-19 pneumonia); COVID = U07.1.
  cap_cte <- sprintf("%s, capdx AS (
      SELECT x.encounter_id,
             bool_or(x.poa_not_no) AS poa,
             bool_or(x.is_principal) AS princ
      FROM d_admission_dx x
      WHERE (regexp_matches(x.icd10_norm, '^J1[34568]') OR (x.icd10_norm LIKE 'J12%%' AND x.icd10_norm NOT LIKE 'J1282%%'))
      GROUP BY 1),
    covid AS (SELECT DISTINCT encounter_id FROM d_admission_dx WHERE icd10_norm LIKE 'U071%%'),
    cap AS (
      SELECT a.*, c.poa, c.princ, a.encounter_id IN (SELECT encounter_id FROM covid) AS has_covid,
             row_number() OVER (PARTITION BY a.patient_id ORDER BY a.t0, a.encounter_id) AS rn
      FROM dadm a JOIN capdx c USING (encounter_id) WHERE c.poa AND a.encounter_id NOT IN (SELECT encounter_id FROM covid)),
    capi AS (SELECT * FROM cap WHERE rn = 1),
    gc AS (
      SELECT o.*, upper(trim(o.medication_route)) AS route_u
      FROM std_medication_orders o
      WHERE upper(trim(o.medication_pharmaceutical_class)) = 'GLUCOCORTICOIDS')", dadm)
  cs <- .fc_q(con, sprintf(
    "WITH %s SELECT
       (SELECT count(DISTINCT a.patient_id) FROM dadm a JOIN capdx c USING (encounter_id) WHERE c.poa)::DOUBLE AS pts_poa_any,
       (SELECT count(DISTINCT a.patient_id) FROM dadm a JOIN capdx c USING (encounter_id) WHERE c.poa
          AND a.encounter_id IN (SELECT encounter_id FROM covid))::DOUBLE AS pts_covid,
       (SELECT count(*) FROM capi)::DOUBLE AS pts,
       (SELECT count(*) FROM capi WHERE princ)::DOUBLE AS pts_princ,
       (SELECT count(*) FROM capi WHERE inhospital_death)::DOUBLE AS died", cap_cte))
  out$cap_cohort <- tibble::tibble(
    measure = c("Patients: CAP present on admission (any admission in window)", "... of those, with COVID-19 on that admission",
      "Patients: first CAP admission without COVID-19 (T5 cohort)", "... with CAP as the principal diagnosis",
      "... died in hospital"),
    value = c(.fc_small(c(cs$pts_poa_any, cs$pts_covid, cs$pts)), .fc_share(c(cs$pts_princ, cs$died), rep(cs$pts, 2)))
  )
  out$cap_steroid_routes <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT coalesce(g.medication_route, '(no route)') AS label, count(DISTINCT i.encounter_id)::DOUBLE AS n
     FROM capi i JOIN gc g ON g.medication_orders_encounter_id = i.encounter_id GROUP BY 1", cap_cte)))
  out$cap_steroid_drugs <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT coalesce(g.medication_generic_name, '(no name)') AS label, count(DISTINCT i.encounter_id)::DOUBLE AS n
     FROM capi i JOIN gc g ON g.medication_orders_encounter_id = i.encounter_id GROUP BY 1", cap_cte)))
  ct <- .fc_q(con, sprintf(
    "WITH %s, f AS (
       SELECT i.encounter_id, min(date_diff('day', i.t0, g.medication_order_start_date)) AS d
       FROM capi i JOIN gc g ON g.medication_orders_encounter_id = i.encounter_id
       WHERE upper(trim(g.medication_order_mode)) = 'INPATIENT' AND g.medication_order_start_date >= i.t0
       GROUP BY 1)
     SELECT %s FROM f", cap_cte, bins("d")))
  pr <- .fc_q(con, sprintf(
    "WITH %s SELECT count(*)::DOUBLE AS n,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM gc g WHERE g.patient_id = i.patient_id
         AND g.medication_order_start_date BETWEEN i.t0 - 90 AND i.t0 - 1))::DOUBLE AS p90,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM gc g WHERE g.patient_id = i.patient_id
         AND g.medication_order_start_date BETWEEN i.t0 - 365 AND i.t0 - 1))::DOUBLE AS p365
     FROM capi i", cap_cte))
  dc <- .fc_q(con, sprintf(
    "WITH %s SELECT count(*)::DOUBLE AS n,
       count(*) FILTER (WHERE g.medication_order_discontinued_date < g.medication_order_start_date)::DOUBLE AS before,
       count(*) FILTER (WHERE g.medication_order_discontinued_date = g.medication_order_start_date)::DOUBLE AS same
     FROM capi i JOIN gc g ON g.medication_orders_encounter_id = i.encounter_id", cap_cte))
  out$cap_steroid_timing <- rbind(
    bin_tbl(ct, "T5 admissions with an inpatient glucocorticoid order started in the stay: first start day", "Before admission"),
    tibble::tibble(
      measure = c("T5 admissions with any glucocorticoid order in the 90 days before admission",
        "... in the 365 days before admission", "Glucocorticoid orders on T5 admissions",
        "... discontinued before their start date", "... discontinued on their start date"),
      value = c(.fc_share(c(pr$p90, pr$p365), rep(pr$n, 2)), .fc_small(dc$n), .fc_share(c(dc$before, dc$same), rep(dc$n, 2)))
    )
  )

  out
}

if (sys.nframe() == 0L) {
  real <- Sys.getenv("PE_REAL_DATA")
  if (!nzchar(real)) {
    cat("Set PE_REAL_DATA in your user-level ~/.Renviron first (see the top of this file).\n")
    quit(status = 1L, save = "no")
  }
  real <- path.expand(real)
  if (requireNamespace("pkgload", quietly = TRUE) && file.exists("DESCRIPTION")) {
    suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
  } else {
    library(patientexploring)
  }
  if (startsWith(normalizePath(real, winslash = "/"), normalizePath(".", winslash = "/"))) {
    cat("PE_REAL_DATA points inside this repository. Move the data outside the repo first.\n")
    quit(status = 1L, save = "no")
  }
  cat("Loading (first time can take several minutes)...\n")
  con <- pe_build_db(real)
  res <- fresno_checks(con, real)
  old <- options(width = 200, pillar.print_max = 200)
  for (nm in names(res)) {
    cat("\n## ", nm, "\n", sep = "")
    print(as.data.frame(res[[nm]]), row.names = FALSE)
  }
  options(old)
  pe_close(pe_paths(real)$db)
}
