# d_admissions and d_admission_dx (design spec 4.1, dev spec 4.2), first on
# hand-built std_* tables, then on the tiny synthetic export.

# Write data frames as std_* tables typed like the loader's output: every
# dictionary column, missing ones NULL; diagnoses get icd10_norm + poa_code.
fixture_std <- function(con, encounters, diagnoses = NULL, patients = NULL) {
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
dxrow <- function(code, type = "Billing Diagnosis", princ = FALSE, start = "2022-01-10", poa = NA_character_, enc = "E1") {
  data.frame(diagnoses_encounter_id = enc, patient_id = "P1", icd10_code = code, diagnosis_type = type,
    principal_problem_diagnosis = princ, diagnosis_start_date = as.Date(start), poa_code = poa,
    stringsAsFactors = FALSE)
}
q <- function(con, sql) DBI::dbGetQuery(con, sql)

test_that("admission with no diagnoses stays, without a principal", {
  con <- mem_con()
  fixture_std(con, adm())
  a <- q(con, "SELECT * FROM d_admissions")
  expect_equal(nrow(a), 1)
  expect_true(is.na(a$principal_dx))
  expect_equal(a$n_principal_rows, 0L)
  expect_equal(nrow(q(con, "SELECT * FROM d_admission_dx")), 0)
})

test_that("principal = latest-start flagged Hospital Problem; ties by code", {
  con <- mem_con()
  fixture_std(con, adm(), rbind(
    dxrow("I10", "Hospital Problem", TRUE, "2022-01-10"),
    dxrow("J18.9", "Hospital Problem", TRUE, "2022-01-11")
  ))
  a <- q(con, "SELECT principal_dx, n_principal_rows FROM d_admissions")
  expect_equal(a$principal_dx, "J189")
  expect_equal(a$n_principal_rows, 2L)
  expect_equal(q(con, "SELECT icd10_norm FROM d_admission_dx WHERE is_principal")$icd10_norm, "J189")

  fixture_std(con, adm(), rbind(
    dxrow("N17.9", "Hospital Problem", TRUE),
    dxrow("A41.9", "Hospital Problem", TRUE)
  ))
  expect_equal(q(con, "SELECT principal_dx FROM d_admissions")$principal_dx, "A419")
})

test_that("flagged Problem List or Billing rows are never principal", {
  con <- mem_con()
  fixture_std(con, adm(), rbind(
    dxrow("I10", "Problem List", TRUE),
    dxrow("E11.9", "Billing Diagnosis", TRUE, poa = "Y"),
    dxrow("J18.9", "Hospital Problem", FALSE)
  ))
  expect_true(is.na(q(con, "SELECT principal_dx FROM d_admissions")$principal_dx))
})

test_that("POA Y on any row of the code counts; N does not cancel it", {
  con <- mem_con()
  fixture_std(con, adm(), rbind(
    dxrow("I26.99", poa = "Y"), dxrow("I26.99", poa = "N"),
    dxrow("I26.99", "Hospital Problem", poa = NA),
    dxrow("K74.60", poa = "W"), dxrow("Z79.01", poa = "E"), dxrow("N17.9", poa = "U")
  ))
  d <- q(con, "SELECT icd10_norm, poa_present, poa_no FROM d_admission_dx ORDER BY icd10_norm")
  expect_equal(nrow(d), 4)
  get <- function(code, col) d[[col]][d$icd10_norm == code]
  expect_true(get("I2699", "poa_present"))
  expect_true(get("I2699", "poa_no"))
  expect_true(get("K7460", "poa_present"))
  expect_true(get("Z7901", "poa_present"))
  expect_false(get("N179", "poa_present"))
  expect_true(get("N179", "poa_no"))
})

test_that("LOS prefers fractional, never invents zero", {
  con <- mem_con()
  e <- rbind(
    adm("E1", encounter_los_in_fract_days = 2.4, encounter_los_in_days = 2L),
    adm("E2", encounter_los_in_fract_days = NA, encounter_los_in_days = 3L),
    adm("E3", encounter_los_in_fract_days = NA, encounter_los_in_days = NA),
    adm("E4", encounter_los_in_fract_days = 0, encounter_los_in_days = 0L)
  )
  fixture_std(con, e)
  a <- q(con, "SELECT encounter_id, los_days, los_source FROM d_admissions ORDER BY encounter_id")
  expect_equal(a$los_days, c(2.4, 3, NA, 0))
  expect_equal(a$los_source, c("fractional", "whole_days", NA, "fractional"))
})

test_that("death matches disposition case-insensitively; missing stays unknown", {
  con <- mem_con()
  e <- rbind(
    adm("E1", encounter_discharge_disposition = " expired "),
    adm("E2", encounter_discharge_disposition = "Home or Self Care"),
    adm("E3", encounter_discharge_disposition = NA)
  )
  fixture_std(con, e)
  expect_equal(q(con, "SELECT inhospital_death FROM d_admissions ORDER BY encounter_id")$inhospital_death,
    c(TRUE, FALSE, NA))
})

test_that("real Fresno death spelling counts; *Unspecified disposition is unknown", {
  # fresno_checks check 13 on Steve's export (2026-12-19): death is
  # "Deceased/Expired"; "*Unspecified" means no disposition recorded.
  con <- mem_con()
  e <- rbind(
    adm("E1", encounter_discharge_disposition = "Deceased/Expired"),
    adm("E2", encounter_discharge_disposition = "*Unspecified"),
    adm("E3", encounter_discharge_disposition = "Home or Self Care (Routine)")
  )
  fixture_std(con, e)
  expect_equal(q(con, "SELECT inhospital_death FROM d_admissions ORDER BY encounter_id")$inhospital_death,
    c(TRUE, NA, FALSE))
})

test_that("observation stays are kept and flagged; outpatient visits are not", {
  con <- mem_con()
  fixture_std(con, rbind(
    adm("E1", inpt = TRUE, obs = FALSE),
    adm("E2", inpt = FALSE, obs = TRUE),
    adm("E3", inpt = FALSE, obs = FALSE)
  ))
  a <- q(con, "SELECT encounter_id, is_observation FROM d_admissions ORDER BY encounter_id")
  expect_equal(a$encounter_id, c("E1", "E2"))
  expect_equal(a$is_observation, c(FALSE, TRUE))
})

test_that("encounter with no date is excluded", {
  con <- mem_con()
  fixture_std(con, rbind(adm("E1"), adm("E2", date = NA)))
  expect_equal(q(con, "SELECT encounter_id FROM d_admissions")$encounter_id, "E1")
})

test_that("age at T0 comes from the birth date, else encounter age", {
  con <- mem_con()
  fixture_std(con,
    rbind(adm("E1", pid = "P1", encounter_age = 99L), adm("E2", pid = "P2", encounter_age = 40L)),
    patients = data.frame(patient_id = c("P1", "P2"), patient_birth_date = as.Date(c("1952-01-11", NA)))
  )
  a <- q(con, "SELECT encounter_id, age_at_t0, admission_year FROM d_admissions ORDER BY encounter_id")
  expect_equal(a$age_at_t0, c(69L, 40L))
  expect_equal(a$admission_year, c(2022L, 2022L))
})

test_that("d_admissions on the synthetic export matches the manifest", {
  con <- pe_test_con()
  m <- pe_test_manifest()
  n <- q(con, "SELECT count(*)::DOUBLE AS n, count(principal_dx)::DOUBLE AS p
               FROM d_admissions WHERE NOT is_observation")
  expect_equal(n$n, m$n_admissions_fresno)
  expect_equal(n$p, m$n_admissions_with_principal)
  s <- pe_db_summary(con)
  expect_equal(s$admissions, m$n_admissions_fresno)
  expect_equal(s$admissions_with_principal, m$n_admissions_with_principal)
  expect_lt(s$admissions_in_window, s$admissions)
})
