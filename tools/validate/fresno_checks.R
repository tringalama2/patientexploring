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
#  19 (removed 2026-12-21 with TAVR)
#  20 whether billed CPT service dates are real procedure dates (they are not)
#  21 which fields procedure orders fill and how they link to admissions
#  22, 23 medication order timing; CAP cohort and steroid orders (M5b)
# v1 milestone 7 (IV vs oral iron in heart failure, T6):
#  25 heart failure cohort, dispositions, iron orders and timing, IV vs oral
#     groups, iron labs, share of iron orders the app's iron sets find
#     (run on a heart failure export)
#  26 ICU stays in the CAP cohort
#  28 (printed last) readiness of a narrowed heart failure export: files with
#     Fresno rows, rows per year per table, history and follow-up around the
#     index admission, the T6 study's flow and feasibility, and a verdict
#  (printed first) export_files: files per table, rows repeated across split
#     files, files cut off at the 1 million row export limit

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

  # 19. (Removed 2026-12-21 with TAVR: Fresno billing can't time procedures.)

  # 20. Are billed CPT service dates real procedure dates? (Steve, 2026-12-21,
  # after check 19 put every TAVR on day 0.) Two views, aggregates only:
  # (a) days from admission to the service date of every CPT billed on an
  # admission; if inpatient billing stamps the admission date, nearly all
  # fall on day 0. (b) For billed CPTs with a procedure order for the same
  # code on the same encounter, days from the order date to the service date.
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

  # 21. Where can a real procedure date come from? (Steve, 2026-12-21: check
  # 20 showed every CPT billed on an admission is stamped with the admission
  # date.) Aggregates only: which code fields procedure orders fill and how
  # they link to admissions. (Its TAVR tables were removed 2026-12-21.)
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

  # 23. CAP and corticosteroids (plan M5b task 1): the T5 cohort, systemic
  # corticosteroids within the grace period vs none in community-acquired
  # pneumonia admissions. Aggregates only. Uses the shipped code sets (cap_v1,
  # and the exclusions covid19_v1 and pneumonia_not_cap_v1, present on
  # admission), so the counts follow any change Steve makes to them.
  for (id in c("cap_v1", "covid19_v1", "pneumonia_not_cap_v1")) {
    duckdb::duckdb_register(con, .cs_table(id), .normalize_codeset(lib_codeset(id)), overwrite = TRUE)
  }
  on.exit(for (id in c("cap_v1", "covid19_v1", "pneumonia_not_cap_v1")) {
    try(duckdb::duckdb_unregister(con, .cs_table(id)), silent = TRUE)
  }, add = TRUE)
  cap_cte <- sprintf("%s, capdx AS (
      SELECT x.encounter_id,
             bool_or(x.poa_not_no) AS poa,
             bool_or(x.is_principal) AS princ
      FROM d_admission_dx x JOIN %s c ON %s
      GROUP BY 1),
    covid AS (SELECT DISTINCT x.encounter_id FROM d_admission_dx x JOIN %s c ON %s WHERE x.poa_not_no
      UNION SELECT DISTINCT x.encounter_id FROM d_admission_dx x JOIN %s c ON %s WHERE x.poa_not_no),
    cap AS (
      SELECT a.*, c.poa, c.princ, a.encounter_id IN (SELECT encounter_id FROM covid) AS has_covid,
             row_number() OVER (PARTITION BY a.patient_id ORDER BY a.t0, a.encounter_id) AS rn
      FROM dadm a JOIN capdx c USING (encounter_id) WHERE c.poa AND a.encounter_id NOT IN (SELECT encounter_id FROM covid)),
    capi AS (SELECT * FROM cap WHERE rn = 1),
    gc AS (
      SELECT o.*, upper(trim(o.medication_route)) AS route_u
      FROM std_medication_orders o
      WHERE upper(trim(o.medication_pharmaceutical_class)) = 'GLUCOCORTICOIDS')", dadm,
    .cs_table("cap_v1"), .cs_match("x.icd10_norm"), .cs_table("covid19_v1"), .cs_match("x.icd10_norm"),
    .cs_table("pneumonia_not_cap_v1"), .cs_match("x.icd10_norm"))
  cs <- .fc_q(con, sprintf(
    "WITH %s SELECT
       (SELECT count(DISTINCT a.patient_id) FROM dadm a JOIN capdx c USING (encounter_id) WHERE c.poa)::DOUBLE AS pts_poa_any,
       (SELECT count(DISTINCT a.patient_id) FROM dadm a JOIN capdx c USING (encounter_id) WHERE c.poa
          AND a.encounter_id IN (SELECT encounter_id FROM covid))::DOUBLE AS pts_covid,
       (SELECT count(*) FROM capi)::DOUBLE AS pts,
       (SELECT count(*) FROM capi WHERE princ)::DOUBLE AS pts_princ,
       (SELECT count(*) FROM capi WHERE inhospital_death)::DOUBLE AS died", cap_cte))
  out$cap_cohort <- tibble::tibble(
    measure = c("Patients: CAP present on admission (any admission in window)", "... of those, with COVID-19 or non-CAP pneumonia on that admission",
      "Patients: first CAP admission without either (T5 cohort)", "... with CAP as the principal diagnosis",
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

  # 25. Heart failure, iron and iron labs (plan M7 task 1): the T6 cohort
  # (first heart failure admission, iron deficiency E61.1, no anemia, alive at
  # discharge), the discharge disposition spellings (hospice), which iron
  # orders exist and when they start relative to the stay, IV vs oral groups,
  # and how often iron studies and hemoglobin are measured. Aggregates only:
  # drug, route and lab names go through .fc_labels; no lab values.
  m7_sets <- c("hf_v1", "iron_deficiency_v1", "anemia_v1", "iron_iv_v1", "iron_oral_v1")
  for (id in m7_sets) {
    duckdb::duckdb_register(con, .cs_table(id), .normalize_codeset(lib_codeset(id)), overwrite = TRUE)
  }
  on.exit(for (id in m7_sets) try(duckdb::duckdb_unregister(con, .cs_table(id)), silent = TRUE), add = TRUE)
  poa_set <- function(id) sprintf(
    "SELECT DISTINCT x.encounter_id FROM d_admission_dx x JOIN %s c ON %s WHERE x.poa_not_no", .cs_table(id), .cs_match("x.icd10_norm"))
  hf_cte <- sprintf("%s,
    hfadm AS (
      SELECT a.*, row_number() OVER (PARTITION BY a.patient_id ORDER BY a.t0, a.encounter_id) AS rn
      FROM dadm a WHERE a.encounter_id IN (%s)),
    hf AS (
      SELECT h.*,
             h.encounter_id IN (%s) AS idef,
             h.encounter_id IN (%s) AS anem,
             NOT coalesce(h.inhospital_death, false) AS alive,
             EXISTS (SELECT 1 FROM d_admissions b WHERE b.patient_id = h.patient_id AND NOT b.is_observation
                     AND b.t0 > h.discharge_date AND b.t0 <= h.discharge_date + 30) AS readmit30
      FROM hfadm h WHERE rn = 1),
    hfna AS (SELECT * FROM hf WHERE alive AND NOT anem),
    t6 AS (SELECT * FROM hfna WHERE idef),
    fe AS (
      SELECT o.*, upper(coalesce(o.medication_route, '')) AS route_u,
             CASE WHEN regexp_matches(upper(coalesce(o.medication_route, '')), 'INTRAVEN|^IV|INJECT|INFUS') THEN 'IV'
                  WHEN regexp_matches(upper(coalesce(o.medication_route, '')), 'ORAL|^PO|MOUTH|TUBE') THEN 'oral'
                  ELSE 'other route' END AS rtype
      FROM std_medication_orders o
      WHERE regexp_matches(upper(concat_ws(' ', o.medication_generic_name, o.medication_name, o.medication_pharmaceutical_class,
              o.medication_pharmaceutical_subclass, o.medication_therapeutic_class)),
            '(^|[^A-Z])IRON|FERR|FERUMOXYTOL')),
    fea AS (
      SELECT h.encounter_id, h.t0, h.discharge_date, f.*,
             date_diff('day', h.t0, f.medication_order_start_date) AS d_adm,
             date_diff('day', h.discharge_date, f.medication_order_start_date) AS d_dis,
             f.medication_orders_encounter_id = h.encounter_id AS same_enc
      FROM (SELECT * FROM hf WHERE alive) h JOIN fe f ON f.patient_id = h.patient_id
      WHERE f.medication_orders_encounter_id = h.encounter_id
         OR f.medication_order_start_date BETWEEN h.t0 - 365 AND h.discharge_date + 30
         OR f.medication_order_ordered_date BETWEEN h.t0 AND h.discharge_date)",
    dadm, poa_set("hf_v1"), poa_set("iron_deficiency_v1"), poa_set("anemia_v1"))
  hc <- .fc_q(con, sprintf(
    "WITH %s SELECT count(*)::DOUBLE AS n,
       count(*) FILTER (WHERE alive)::DOUBLE AS alive,
       count(*) FILTER (WHERE alive AND idef)::DOUBLE AS idef,
       count(*) FILTER (WHERE alive AND anem)::DOUBLE AS anem,
       count(*) FILTER (WHERE alive AND idef AND anem)::DOUBLE AS both,
       (SELECT count(*) FROM hfna)::DOUBLE AS hfna,
       (SELECT count(*) FILTER (WHERE readmit30) FROM hfna)::DOUBLE AS hfna_re,
       (SELECT count(*) FROM t6)::DOUBLE AS t6,
       (SELECT count(*) FILTER (WHERE readmit30) FROM t6)::DOUBLE AS t6_re
     FROM hf", hf_cte))
  out$hf_iron_cohort <- tibble::tibble(
    measure = c("Patients: first heart failure admission (present on admission) in window", "... alive at discharge",
      "... with iron deficiency E61.1", "... with anemia D50-D64", "... with both E61.1 and anemia",
      "Alive, no anemia (fallback cohort)", "... readmitted within 30 days",
      "Alive, E61.1, no anemia (T6 cohort)", "... readmitted within 30 days"),
    value = c(.fc_small(hc$n), .fc_share(c(hc$alive, hc$idef, hc$anem, hc$both), c(hc$n, rep(hc$alive, 3))),
      .fc_small(hc$hfna), .fc_share(hc$hfna_re, hc$hfna), .fc_small(hc$t6), .fc_share(hc$t6_re, hc$t6))
  )
  out$hf_dispositions <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT discharge_disposition AS label, count(*)::DOUBLE AS n FROM hf GROUP BY 1", hf_cte)))
  out$hf_iron_drugs <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT concat(coalesce(nullif(trim(medication_generic_name), ''), '(blank generic) ' || coalesce(medication_name, '(no name)')),
            ' | ', coalesce(medication_route, '(no route)')) AS label,
            count(DISTINCT encounter_id)::DOUBLE AS n FROM fea GROUP BY 1", hf_cte)))
  # Do the app's iron sets find these orders? The sets match the start of the
  # generic name, or of the order name when the generic name is blank (IV
  # orders in the cocci export had blank generic names).
  ns <- .fc_q(con, sprintf(
    "WITH %s, named AS (
       SELECT encounter_id, rtype, nullif(trim(medication_generic_name), '') IS NULL AS blank_generic,
              EXISTS (SELECT 1 FROM codeset_iron_iv_v1 c WHERE c.field = 'generic_name'
                      AND starts_with(upper(trim(coalesce(nullif(trim(medication_generic_name), ''), medication_name))), c.value)) AS in_iv,
              EXISTS (SELECT 1 FROM codeset_iron_oral_v1 c WHERE c.field = 'generic_name'
                      AND starts_with(upper(trim(coalesce(nullif(trim(medication_generic_name), ''), medication_name))), c.value)) AS in_po
       FROM fea WHERE rtype IN ('IV', 'oral'))
     SELECT rtype, count(*)::DOUBLE AS n,
            count(*) FILTER (WHERE blank_generic)::DOUBLE AS blank,
            count(*) FILTER (WHERE CASE rtype WHEN 'IV' THEN in_iv ELSE in_po END)::DOUBLE AS matched
     FROM named GROUP BY 1 ORDER BY 1", hf_cte))
  out$hf_iron_name_match <- tibble::tibble(
    route = rep(ns$rtype, 3),
    measure = rep(c("iron orders (heart failure admissions alive at discharge)", "... with a blank generic name",
      "... found by the app's iron set for that route"), each = nrow(ns)),
    value = c(.fc_small(ns$n), .fc_share(ns$blank, ns$n), .fc_share(ns$matched, ns$n))
  )
  out$hf_iron_classes <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT concat(coalesce(medication_pharmaceutical_class, '(no class)'), ' / ', coalesce(medication_pharmaceutical_subclass, '(no subclass)')) AS label,
            count(DISTINCT encounter_id)::DOUBLE AS n FROM fea GROUP BY 1", hf_cte)))
  out$hf_iron_modes <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT concat(rtype, ': ', coalesce(medication_order_mode, '(no mode)'), ' / ', coalesce(medication_order_class, '(no class)'),
              CASE WHEN same_enc THEN ' / on the admission' ELSE ' / other encounter' END) AS label,
            count(DISTINCT encounter_id)::DOUBLE AS n FROM fea GROUP BY 1", hf_cte)))
  tm <- .fc_q(con, sprintf(
    "WITH %s, per AS (
       SELECT rtype, encounter_id,
              bool_or(medication_order_start_date IS NULL) AS undated,
              bool_or(d_adm < 0) AS before,
              bool_or(d_adm >= 0 AND d_dis < 0) AS stay,
              bool_or(d_dis = 0) AS dday,
              bool_or(d_dis BETWEEN 1 AND 30) AS after,
              bool_or(same_enc AND upper(trim(medication_order_mode)) = 'OUTPATIENT') AS out_mode,
              bool_or(medication_order_ordered_date = discharge_date) AS ord_dday
       FROM fea WHERE rtype IN ('IV', 'oral') GROUP BY 1, 2)
     SELECT rtype, count(*)::DOUBLE AS n,
            count(*) FILTER (WHERE undated)::DOUBLE AS undated, count(*) FILTER (WHERE before)::DOUBLE AS before,
            count(*) FILTER (WHERE stay)::DOUBLE AS stay, count(*) FILTER (WHERE dday)::DOUBLE AS dday,
            count(*) FILTER (WHERE after)::DOUBLE AS after, count(*) FILTER (WHERE out_mode)::DOUBLE AS out_mode,
            count(*) FILTER (WHERE ord_dday)::DOUBLE AS ord_dday
     FROM per GROUP BY 1 ORDER BY 1", hf_cte))
  out$hf_iron_timing <- do.call(rbind, lapply(seq_len(nrow(tm)), function(i) {
    r <- tm[i, ]
    tibble::tibble(
      measure = paste0(r$rtype, c(" iron: admissions with an order (alive at discharge)", ": started before admission (365 days)",
        ": started during the stay", ": started on the discharge day", ": started 1-30 days after discharge", ": no start date",
        ": outpatient-mode order on the admission encounter", ": ordered on the discharge day")),
      value = c(.fc_small(r$n), .fc_share(c(r$before, r$stay, r$dday, r$after, r$undated, r$out_mode, r$ord_dday), rep(r$n, 7))))
  }))
  if (is.null(out$hf_iron_timing)) out$hf_iron_timing <- tibble::tibble(measure = "Iron orders", value = "0")
  gr <- .fc_q(con, sprintf(
    "WITH %s, hit AS (
       SELECT encounter_id,
              bool_or(rtype = 'IV') AS iv, bool_or(rtype = 'oral') AS po
       FROM fea
       WHERE NOT regexp_matches(upper(coalesce(medication_generic_name, '')), 'CITRATE')
         AND ((d_adm >= 0 AND d_dis <= 0) OR (same_enc AND medication_order_start_date IS NOT NULL AND d_dis <= 0)
              OR medication_order_ordered_date BETWEEN t0 AND discharge_date)
       GROUP BY 1),
     g AS (SELECT c.cohort, coalesce(h.iv, false) AS iv, coalesce(h.po, false) AS po
           FROM (SELECT 'T6 cohort' AS cohort, encounter_id FROM t6
                 UNION ALL SELECT 'Fallback (alive, no anemia)', encounter_id FROM hfna
                 UNION ALL SELECT 'All alive at discharge (anemia included, Steve 2026-12-22)', encounter_id FROM hf WHERE alive) c
           LEFT JOIN hit h USING (encounter_id))
     SELECT cohort, count(*)::DOUBLE AS n,
            count(*) FILTER (WHERE iv AND po)::DOUBLE AS both, count(*) FILTER (WHERE iv AND NOT po)::DOUBLE AS iv_only,
            count(*) FILTER (WHERE po AND NOT iv)::DOUBLE AS po_only, count(*) FILTER (WHERE NOT iv AND NOT po)::DOUBLE AS neither
     FROM g GROUP BY 1 ORDER BY 1 DESC", hf_cte))
  out$hf_iron_groups <- do.call(rbind, lapply(seq_len(nrow(gr)), function(i) {
    r <- gr[i, ]
    tibble::tibble(measure = paste0(r$cohort, c("", ": IV and oral iron in the stay", ": IV only", ": oral only", ": neither")),
      value = c(.fc_small(r$n), .fc_share(c(r$both, r$iv_only, r$po_only, r$neither), rep(r$n, 4))))
  }))
  labs <- c(ferritin = "2276-4|FERRITIN", tsat = "2502-3|SATURATION|TSAT|% SAT", iron = "2498-4|^IRON$|IRON, SERUM|SERUM IRON",
    tibc = "2500-7|TIBC|IRON BINDING", hgb = "718-7|^HEMOGLOBIN$|^HGB$|HEMOGLOBIN \\(HGB\\)")
  lab_cols <- paste(vapply(names(labs), function(k) sprintf(
    "count(DISTINCT h.encounter_id) FILTER (WHERE (l.loinc_code = '%s' OR regexp_matches(upper(coalesce(l.lab_common_name, '')), '%s'))
       AND l.lab_collection_date BETWEEN h.t0 AND h.discharge_date)::DOUBLE AS %s_stay,
     count(DISTINCT h.encounter_id) FILTER (WHERE (l.loinc_code = '%s' OR regexp_matches(upper(coalesce(l.lab_common_name, '')), '%s'))
       AND l.lab_collection_date BETWEEN h.t0 - 365 AND h.t0 - 1)::DOUBLE AS %s_before",
    sub("\\|.*", "", labs[[k]]), sub("^[^|]*\\|", "", labs[[k]]), k,
    sub("\\|.*", "", labs[[k]]), sub("^[^|]*\\|", "", labs[[k]]), k), ""), collapse = ",\n")
  lb <- .fc_q(con, sprintf(
    "WITH %s SELECT (SELECT count(*) FROM hf WHERE alive)::DOUBLE AS n, %s
     FROM hf h LEFT JOIN std_lab l ON l.patient_id = h.patient_id
       AND l.lab_collection_date BETWEEN h.t0 - 365 AND h.discharge_date
     WHERE h.alive", hf_cte, lab_cols))
  nm <- c(ferritin = "Ferritin", tsat = "Transferrin saturation (TSAT)", iron = "Serum iron", tibc = "TIBC", hgb = "Hemoglobin")
  out$hf_iron_labs <- tibble::tibble(
    measure = c("Heart failure admissions alive at discharge",
      as.vector(rbind(paste(nm, "measured during the stay"), paste(nm, "measured in the 365 days before")))),
    value = c(.fc_small(lb$n), .fc_share(as.numeric(unlist(lb[as.vector(rbind(paste0(names(nm), "_stay"), paste0(names(nm), "_before")))])), rep(lb$n, 10)))
  )
  out$hf_iron_lab_names <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT concat(coalesce(l.lab_common_name, '(no name)'), ' | LOINC ', coalesce(l.loinc_code, '(none)'), ' | ', coalesce(l.lab_unit, '(no unit)')) AS label,
            count(DISTINCT h.encounter_id)::DOUBLE AS n
     FROM hf h JOIN std_lab l ON l.patient_id = h.patient_id AND l.lab_collection_date BETWEEN h.t0 - 365 AND h.discharge_date
     WHERE regexp_matches(upper(concat_ws(' ', l.lab_common_name, l.loinc_name)), 'FERRITIN|IRON|TIBC|TRANSFERRIN|SATURATION|HEMOGLOBIN|HGB')
     GROUP BY 1", hf_cte)))

  # 26. ICU stays in the T5 (CAP) cohort, from DEPARTMENTS (Steve,
  # 2026-12-21): how many stays have unit rows and an admitting unit, ICU at
  # admission, ICU transfer later, and which unit names count as ICU, so the
  # ICU name rule (PE_ICU_UNIT_REGEX) can be checked. Aggregates only.
  # (Check 24 is M6's, 25 the HF iron check.)
  icu <- sprintf("regexp_matches(upper(d.department_name), '%s')", PE_ICU_UNIT_REGEX)
  adm_type <- sprintf("upper(trim(d.department_type)) = '%s'", PE_DEPT_ADMIT_TYPE)
  iu <- .fc_q(con, sprintf(
    "WITH %s, per AS (
       SELECT i.encounter_id,
              count(d.departments_encounter_id) > 0 AS any_row,
              coalesce(bool_or(%s), false) AS has_admit,
              coalesce(bool_or(%s AND %s), false) AS admit_icu,
              coalesce(bool_or(NOT %s AND %s), false) AS later_icu
       FROM capi i LEFT JOIN std_departments d ON d.departments_encounter_id = i.encounter_id
       GROUP BY 1)
     SELECT count(*)::DOUBLE AS n,
            count(*) FILTER (WHERE any_row)::DOUBLE AS any_row,
            count(*) FILTER (WHERE has_admit)::DOUBLE AS has_admit,
            count(*) FILTER (WHERE admit_icu)::DOUBLE AS admit_icu,
            count(*) FILTER (WHERE has_admit AND NOT admit_icu)::DOUBLE AS at_risk,
            count(*) FILTER (WHERE has_admit AND NOT admit_icu AND later_icu)::DOUBLE AS transfer
     FROM per", cap_cte, adm_type, adm_type, icu, adm_type, icu))
  out$icu_stays <- tibble::tibble(
    measure = c("T5 (CAP) admissions", "... with any department (unit) rows", "... with an admitting unit",
      "... admitted to an ICU", "Not admitted to an ICU (at risk of ICU transfer)", "... with an ICU unit later in the stay"),
    value = c(.fc_small(iu$n), .fc_share(c(iu$any_row, iu$has_admit, iu$admit_icu), rep(iu$n, 3)),
      .fc_small(iu$at_risk), .fc_share(iu$transfer, iu$at_risk))
  )
  out$icu_unit_names <- .fc_labels(.fc_q(con, sprintf(
    "WITH %s SELECT concat(CASE WHEN %s THEN 'ICU: ' ELSE 'not ICU: ' END, d.department_name) AS label,
            count(DISTINCT i.encounter_id)::DOUBLE AS n
     FROM capi i JOIN std_departments d ON d.departments_encounter_id = i.encounter_id
     WHERE %s OR regexp_matches(upper(d.department_name), 'CU\\b|CVU|STEP|INTENSIVE|CRITICAL')
     GROUP BY 1", cap_cte, icu, icu)))

  out
}

# Split exports (printed before the checks): files and rows per table, rows
# repeated across files (counted once), and files at the export row limit.
fc_export_files <- function(con) {
  mt <- .fc_q(con, "SELECT table_name, n_files, n_rows_read, n_duplicate_rows FROM _meta_tables ORDER BY table_name")
  ml <- .fc_q(con, "SELECT table_name, file, n_rows FROM _meta_load WHERE n_rows IS NOT NULL")
  capped <- .capped_files(stats::setNames(ml$n_rows, ml$file))
  n_capped <- vapply(mt$table_name, function(t) sum(ml$file[ml$table_name %in% t] %in% capped), 0L)
  tibble::tibble(
    table = mt$table_name, files = mt$n_files,
    rows_read = .fc_small(mt$n_rows_read),
    rows_in_2_files_counted_once = .fc_small(mt$n_duplicate_rows),
    files_at_1m_limit_probably_cut_off = n_capped
  )
}

# 28. Is a narrowed heart failure export good enough? (Steve, 2026-12-22: the
# full heart failure cohort is over 20 GB, so check 25 runs on a smaller
# right heart failure cohort whose labs are limited to encounters from 2023
# on.) Answers two questions separately: is there enough to confirm the
# drug names, hospice spelling and discharge prescriptions, and is there
# enough to run the T6 study (IV vs oral iron, readmission at 30 days)?
# Also: which tables hold Fresno rows, how much history and follow-up each
# index admission has, and whether a table stops or starts at the 2023 cut.
# Aggregates only: counts 1-10 shown as "<11"; years of shifted dates only.
fc_readiness <- function(con, data_dir) {
  out <- list()
  # Every CSV in the folder, including tables the app doesn't read (e.g.
  # imaging): rows, and rows belonging to Fresno patients.
  # The app's database refuses file reads, so the files are counted on a
  # separate in-memory connection holding only the Fresno patient list.
  sc <- load_scan(data_dir)
  fcon <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(fcon, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(fcon, "std_patients", DBI::dbGetQuery(con, "SELECT DISTINCT patient_id FROM std_patients"))
  out$ready_files <- do.call(rbind, lapply(seq_len(nrow(sc)), function(i) {
    f <- normalizePath(file.path(data_dir, sc$file[i]), winslash = "/")
    src <- sprintf("read_csv('%s', header = true, all_varchar = true, strict_mode = false)", gsub("'", "''", f))
    r <- tryCatch({
      hdr <- tolower(DBI::dbGetQuery(fcon, sprintf("DESCRIBE SELECT * FROM %s", src))$column_name)
      pid <- hdr[hdr == "patient_id"]
      if (length(pid)) {
        .fc_q(fcon, sprintf("SELECT count(*)::DOUBLE AS n,
          count(*) FILTER (WHERE patient_id IN (SELECT patient_id FROM std_patients))::DOUBLE AS fresno FROM %s", src))
      } else {
        .fc_q(fcon, sprintf("SELECT count(*)::DOUBLE AS n, NULL::DOUBLE AS fresno FROM %s", src))
      }
    }, error = function(e) tibble::tibble(n = NA_real_, fresno = NA_real_))
    tibble::tibble(file = sc$file[i], read_as = ifelse(is.na(sc$table[i]), sc$status[i], paste(sc$table[i], sc$status[i])),
      rows = .fc_small(r$n), fresno_rows = ifelse(is.na(r$fresno), "(no patient_id)", .fc_small(r$fresno)))
  }))

  # Rows per year (shifted dates) for each dated table: a table cut at 2023
  # while the others run from 2020 shows here.
  yrs <- list(encounters = "encounterdate", diagnoses = "diagnosis_start_date", billing = "billing_service_date",
    medication_orders = "medication_order_start_date", lab = "lab_collection_date", vitals = "vitals_date",
    procedure_orders = "procedure_order_date")
  yr <- do.call(rbind, lapply(names(yrs), function(t) {
    .fc_q(con, sprintf("SELECT '%s' AS tbl, year(%s) AS yr, count(*)::DOUBLE AS n FROM std_%s
      WHERE %s IS NOT NULL GROUP BY 2", t, yrs[[t]], t, yrs[[t]]))
  }))
  yr$yr <- ifelse(yr$yr < 2019, "before 2019", ifelse(yr$yr > 2025, "after 2025", as.character(yr$yr)))
  yr <- stats::aggregate(n ~ tbl + yr, yr, sum)
  ycols <- c("before 2019", as.character(2019:2025), "after 2025")
  out$ready_rows_by_year <- if (nrow(yr)) {
    w <- tibble::tibble(table = names(yrs))
    for (y in ycols) {
      v <- yr$n[match(paste(w$table, y), paste(yr$tbl, yr$yr))]
      w[[y]] <- .fc_small(ifelse(is.na(v), 0, v))
    }
    w
  } else tibble::tibble(table = character(0))

  # History and follow-up around each patient's first heart failure admission
  # (present on admission, in the window), by admission year.
  reg <- function(on) for (id in c("hf_v1", "iron_deficiency_v1", "anemia_v1", "iron_iv_v1", "iron_oral_v1")) {
    try(duckdb::duckdb_unregister(con, .cs_table(id)), silent = TRUE)
    if (on) duckdb::duckdb_register(con, .cs_table(id), .normalize_codeset(lib_codeset(id)))
  }
  reg(TRUE)
  on.exit(reg(FALSE), add = TRUE)
  hx <- .fc_q(con, sprintf(
    "WITH hf AS (
       SELECT a.*, row_number() OVER (PARTITION BY a.patient_id ORDER BY a.t0, a.encounter_id) AS rn
       FROM d_admissions a
       WHERE NOT a.is_observation AND a.t0 BETWEEN DATE '%s' AND DATE '%s'
         AND a.encounter_id IN (SELECT DISTINCT x.encounter_id FROM d_admission_dx x JOIN %s c ON %s WHERE x.poa_not_no)),
     ix AS (SELECT * FROM hf WHERE rn = 1 AND NOT coalesce(inhospital_death, false) AND discharge_date IS NOT NULL)
     SELECT CAST(year(ix.t0) AS VARCHAR) AS yr, count(*)::DOUBLE AS n,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM std_encounters e WHERE e.patient_id = ix.patient_id
         AND e.encounterdate BETWEEN ix.t0 - 365 AND ix.t0 - 1))::DOUBLE AS enc_before,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM std_lab l WHERE l.patient_id = ix.patient_id
         AND l.lab_collection_date BETWEEN ix.t0 - 90 AND ix.t0 - 1))::DOUBLE AS lab_before,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM std_lab l WHERE l.patient_id = ix.patient_id
         AND l.lab_collection_date BETWEEN ix.t0 AND ix.discharge_date))::DOUBLE AS lab_stay,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM std_medication_orders m WHERE m.patient_id = ix.patient_id
         AND m.medication_order_start_date BETWEEN ix.t0 - 90 AND ix.t0 - 1))::DOUBLE AS med_before,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM std_medication_orders m WHERE m.patient_id = ix.patient_id
         AND m.medication_order_start_date BETWEEN ix.t0 AND ix.discharge_date))::DOUBLE AS med_stay,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM std_encounters e WHERE e.patient_id = ix.patient_id
         AND e.encounterdate BETWEEN ix.discharge_date + 1 AND ix.discharge_date + 30))::DOUBLE AS enc_after,
       count(*) FILTER (WHERE EXISTS (SELECT 1 FROM d_admissions b WHERE b.patient_id = ix.patient_id AND NOT b.is_observation
         AND b.t0 > ix.discharge_date AND b.t0 <= ix.discharge_date + 30))::DOUBLE AS readmit30,
       count(*) FILTER (WHERE ix.discharge_date + 30 <= DATE '%s')::DOUBLE AS followable
     FROM ix GROUP BY ROLLUP (1) ORDER BY 1 NULLS LAST",
    format(PE_ENROLL_START), format(PE_DATA_END), .cs_table("hf_v1"), .cs_match("x.icd10_norm"), format(PE_DATA_END)))
  hx$yr[is.na(hx$yr)] <- "all years"
  k <- c(enc_before = "any visit in the 365 days before", lab_before = "any lab in the 90 days before (baseline)",
    lab_stay = "any lab during the stay", med_before = "any medication order in the 90 days before (washout)",
    med_stay = "any medication order during the stay", enc_after = "any visit 1-30 days after discharge",
    readmit30 = "readmitted within 30 days", followable = "discharged at least 30 days before the data end")
  out$ready_history <- do.call(rbind, lapply(seq_len(nrow(hx)), function(i) {
    r <- hx[i, ]
    tibble::tibble(admission_year = r$yr,
      measure = c("first heart failure admissions, alive at discharge", unname(k)),
      value = c(.fc_small(r$n), .fc_share(unlist(r[names(k)]), rep(r$n, length(k)))))
  }))

  # The T6 study itself, and a fallback without the E61.1 requirement, run
  # through the app's own engine: flow counts and feasibility checks.
  # T6 as Steve chose on 2026-12-22 (anemia included and adjusted for, no
  # iron deficiency code required), and the original plan for comparison.
  t6 <- study_new("tte")
  t6$eligibility$index_codeset <- "hf_v1"
  t6$time_zero$anchor <- "discharge_date"
  t6$strategies$treat <- "iron_iv_v1"
  t6$strategies$control <- "iron_oral_v1"
  t6$strategies$new_user_days <- 90L
  t6$outcome$variable <- "readmit_30d"
  t6$covariates <- list("age", "sex", "elix_count", "anemia")
  fb <- t6
  fb$eligibility$also_required <- list("iron_deficiency_v1")
  fb$eligibility$exclusions <- list("anemia_v1")
  fb$covariates <- list("age", "sex", "elix_count")
  runs <- list(`T6 (anemia included and adjusted for)` = t6, `Original plan (E61.1, no anemia)` = fb)
  reg(FALSE) # the engine registers its own code sets
  res <- lapply(runs, function(st) tryCatch(pe_run_study(con, st, lib_load()),
    error = function(e) structure(list(), error_class = class(e)[1])))
  out$ready_t6_flow <- do.call(rbind, lapply(names(res), function(nm) {
    r <- res[[nm]]
    if (is.null(r$flow)) return(tibble::tibble(study = nm, step = paste("could not run:", attr(r, "error_class")), admissions = ""))
    rbind(tibble::tibble(study = nm, step = r$flow$step, admissions = .fc_small(r$flow$n_units)),
      tibble::tibble(study = nm, step = r$flow_groups$group, admissions = .fc_small(r$flow_groups$n)))
  }))
  out$ready_t6_feasibility <- do.call(rbind, lapply(names(res), function(nm) {
    f <- res[[nm]]$feasibility
    if (is.null(f) || !nrow(f)) return(tibble::tibble(study = nm, check = "(not run)", value = "", threshold = "", status = ""))
    cnt <- f$check %in% c("events", "exposed")
    tibble::tibble(study = nm, check = f$check,
      value = ifelse(cnt, .fc_small(f$value), as.character(round(f$value, 3))),
      threshold = as.character(f$threshold), status = f$status)
  }))

  # The verdicts. Confirming names needs a handful of each kind of order in
  # the heart failure cohort; running the study needs every feasibility
  # check to pass.
  reg(TRUE)
  nm <- .fc_q(con, sprintf(
    "WITH ix AS (SELECT a.* FROM d_admissions a WHERE NOT a.is_observation
       AND a.t0 BETWEEN DATE '%s' AND DATE '%s'
       AND a.encounter_id IN (SELECT DISTINCT x.encounter_id FROM d_admission_dx x JOIN %s c ON %s WHERE x.poa_not_no)),
     m AS (SELECT ix.encounter_id, o.medication_orders_encounter_id = ix.encounter_id AS same_enc,
             upper(coalesce(o.medication_order_mode, '')) AS mode,
             upper(trim(coalesce(nullif(trim(o.medication_generic_name), ''), o.medication_name))) AS nm, o.medication_route
           FROM ix JOIN std_medication_orders o ON o.patient_id = ix.patient_id
            AND o.medication_order_start_date BETWEEN ix.t0 AND ix.discharge_date + 1
           WHERE regexp_matches(upper(concat_ws(' ', o.medication_generic_name, o.medication_name)), '(^|[^A-Z])IRON|FERR|FERUMOXYTOL'))
     SELECT (SELECT count(*) FROM ix)::DOUBLE AS adm,
       (SELECT count(DISTINCT encounter_id) FROM m WHERE regexp_matches(upper(coalesce(medication_route, '')), 'INTRAVEN|^IV|INJECT|INFUS'))::DOUBLE AS iv,
       (SELECT count(DISTINCT encounter_id) FROM m WHERE regexp_matches(upper(coalesce(medication_route, '')), 'ORAL|^PO|MOUTH|TUBE'))::DOUBLE AS po,
       (SELECT count(DISTINCT encounter_id) FROM m WHERE same_enc AND mode LIKE 'OUTPATIENT%%')::DOUBLE AS disch_rx,
       (SELECT count(*) FROM ix WHERE regexp_matches(upper(coalesce(discharge_disposition, '')), 'HOSPICE'))::DOUBLE AS hospice,
       (SELECT count(DISTINCT encounter_id) FROM m)::DOUBLE AS treated,
       (SELECT count(DISTINCT m.encounter_id) FROM m JOIN d_admission_dx x ON x.encounter_id = m.encounter_id
         WHERE x.poa_not_no AND (x.icd10_norm = 'E611' OR starts_with(x.icd10_norm, 'D50')))::DOUBLE AS coded",
    format(PE_ENROLL_START), format(PE_DATA_END), .cs_table("hf_v1"), .cs_match("x.icd10_norm")))
  enough <- function(n) ifelse(n >= 11, "enough", "too few")
  t6f <- res[[1]]$feasibility
  fbf <- res[[2]]$feasibility
  run_ok <- function(f) if (is.null(f) || !nrow(f)) "no: did not run" else if (pe_feasible(f)) "yes" else
    paste("no:", paste(f$check[f$status == "hard_fail"], collapse = ", "), "failed")
  out$ready_verdict <- tibble::tibble(
    question = c("Confirm IV iron names and routes (heart failure admissions with an IV iron order)",
      "Confirm oral iron names and routes (admissions with an oral iron order)",
      "Confirm discharge prescriptions sit on the admission encounter (outpatient-mode iron order on it)",
      "Confirm the hospice spelling (heart failure admissions discharged to hospice)",
      "Run the T6 study, anemia included (all feasibility checks pass)",
      "Run the original plan, E61.1 without anemia (all feasibility checks pass)",
      "Iron-treated heart failure admissions with iron deficiency coded (E61.1 or D50, present on admission)"),
    count = c(.fc_small(c(nm$iv, nm$po, nm$disch_rx, nm$hospice)), "", "", .fc_small(nm$coded)),
    answer = c(enough(c(nm$iv, nm$po, nm$disch_rx, nm$hospice)), run_ok(t6f), run_ok(fbf), .fc_share(nm$coded, nm$treated))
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
  res <- c(list(export_files = fc_export_files(con)), fresno_checks(con, real), fc_readiness(con, real))
  old <- options(width = 200, pillar.print_max = 200)
  for (nm in names(res)) {
    cat("\n## ", nm, "\n", sep = "")
    print(as.data.frame(res[[nm]]), row.names = FALSE)
  }
  options(old)
  pe_close(pe_paths(real)$db)
}
