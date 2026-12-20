# Hand-built std_* tables for engine tests (no CSVs, no loader).

# Write data frames as std_* tables typed like the loader's output: every
# dictionary column, missing ones NULL; diagnoses get icd10_norm + poa_code.
fixture_std <- function(con, encounters, diagnoses = NULL, patients = NULL, coverage = NULL,
                        patient_race = NULL) {
  dict <- pe_dictionary("v1")
  sqltype <- c(date = "DATE", integer = "INTEGER", double = "DOUBLE", flag = "BOOLEAN", text = "VARCHAR")
  put <- function(t, df) {
    cols <- dict[dict$table == t, ]
    if (is.null(df)) df <- data.frame(patient_id = character(0))
    duckdb::duckdb_register(con, "_fx", df)
    on.exit(duckdb::duckdb_unregister(con, "_fx"))
    sel <- vapply(seq_len(nrow(cols)), function(j) {
      cl <- cols$column[j]
      ty <- sqltype[[cols$type[j]]]
      if (cl %in% names(df)) sprintf('CAST("%s" AS %s) AS "%s"', cl, ty, cl) else sprintf('NULL::%s AS "%s"', ty, cl)
    }, "")
    if (t == "diagnoses") {
      sel <- c(sel, if ("poa_code" %in% names(df)) "CAST(poa_code AS VARCHAR) AS poa_code" else "NULL::VARCHAR AS poa_code",
        "upper(replace(trim(CAST(icd10_code AS VARCHAR)), '.', '')) AS icd10_norm")
    }
    DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE std_%s AS SELECT %s FROM _fx", t, paste(sel, collapse = ", ")))
  }
  put("encounters", encounters)
  put("diagnoses", diagnoses)
  put("patients", patients)
  put("coverage", coverage)
  put("patient_race", patient_race)
  derive_admissions(con)
}

mem_con <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  con
}

adm <- function(id = "E1", pid = "P1", date = "2022-01-10", inpt = TRUE, obs = FALSE, ...) {
  data.frame(encounter_id = id, patient_id = pid, encounterdate = as.Date(date),
    is_inpatient_admission = inpt, is_observation = obs, ..., stringsAsFactors = FALSE)
}
dxrow <- function(code, type = "Billing Diagnosis", princ = FALSE, start = "2022-01-10", poa = NA_character_, enc = "E1",
                  pid = "P1") {
  data.frame(diagnoses_encounter_id = enc, patient_id = pid, icd10_code = code, diagnosis_type = type,
    principal_problem_diagnosis = princ, diagnosis_start_date = as.Date(start), poa_code = poa,
    stringsAsFactors = FALSE)
}
qdb <- function(con, sql) DBI::dbGetQuery(con, sql)

