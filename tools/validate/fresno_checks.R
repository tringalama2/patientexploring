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
