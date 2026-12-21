# d_admissions and d_admission_dx (design spec 4.1, dev spec 4.2), first on
# hand-built std_* tables, then on the tiny synthetic export.

test_that("admission with no diagnoses stays, without a principal", {
  con <- mem_con()
  fixture_std(con, adm())
  a <- qdb(con, "SELECT * FROM d_admissions")
  expect_equal(nrow(a), 1)
  expect_true(is.na(a$principal_dx))
  expect_equal(a$n_principal_rows, 0L)
  expect_equal(nrow(qdb(con, "SELECT * FROM d_admission_dx")), 0)
})

test_that("principal = latest-start flagged Hospital Problem; ties by code", {
  con <- mem_con()
  fixture_std(con, adm(), rbind(
    dxrow("I10", "Hospital Problem", TRUE, "2022-01-10"),
    dxrow("J18.9", "Hospital Problem", TRUE, "2022-01-11")
  ))
  a <- qdb(con, "SELECT principal_dx, n_principal_rows FROM d_admissions")
  expect_equal(a$principal_dx, "J189")
  expect_equal(a$n_principal_rows, 2L)
  expect_equal(qdb(con, "SELECT icd10_norm FROM d_admission_dx WHERE is_principal")$icd10_norm, "J189")

  fixture_std(con, adm(), rbind(
    dxrow("N17.9", "Hospital Problem", TRUE),
    dxrow("A41.9", "Hospital Problem", TRUE)
  ))
  expect_equal(qdb(con, "SELECT principal_dx FROM d_admissions")$principal_dx, "A419")
})

test_that("flagged Problem List or Billing rows are never principal", {
  con <- mem_con()
  fixture_std(con, adm(), rbind(
    dxrow("I10", "Problem List", TRUE),
    dxrow("E11.9", "Billing Diagnosis", TRUE, poa = "Y"),
    dxrow("J18.9", "Hospital Problem", FALSE)
  ))
  expect_true(is.na(qdb(con, "SELECT principal_dx FROM d_admissions")$principal_dx))
})

test_that("POA Y on any row of the code counts; N does not cancel it", {
  con <- mem_con()
  fixture_std(con, adm(), rbind(
    dxrow("I26.99", poa = "Y"), dxrow("I26.99", poa = "N"),
    dxrow("I26.99", "Hospital Problem", poa = NA),
    dxrow("K74.60", poa = "W"), dxrow("Z79.01", poa = "E"), dxrow("N17.9", poa = "U")
  ))
  d <- qdb(con, "SELECT icd10_norm, poa_present, poa_no FROM d_admission_dx ORDER BY icd10_norm")
  expect_equal(nrow(d), 4)
  get <- function(code, col) d[[col]][d$icd10_norm == code]
  expect_true(get("I2699", "poa_present"))
  expect_true(get("I2699", "poa_no"))
  expect_true(get("K7460", "poa_present"))
  expect_true(get("Z7901", "poa_present"))
  expect_false(get("N179", "poa_present"))
  expect_true(get("N179", "poa_no"))
})

test_that("for the qualifying diagnosis only POA = N counts as not present (Steve, 2026-12-21)", {
  con <- mem_con()
  fixture_std(con, adm(), rbind(
    dxrow("I26.99", poa = "N"), dxrow("K74.60", poa = NA), dxrow("Z79.01", poa = "E"),
    dxrow("N17.9", poa = "U"), dxrow("E11.9", poa = "Y"), dxrow("J18.9", poa = "N"), dxrow("J18.9", poa = NA)
  ))
  d <- qdb(con, "SELECT icd10_norm, poa_not_no FROM d_admission_dx")
  ok <- stats::setNames(d$poa_not_no, d$icd10_norm)
  expect_false(ok[["I2699"]])
  expect_true(all(ok[c("K7460", "Z7901", "N179", "E119")]))
  # "blank" means no POA recorded for the code on the admission: a problem-list
  # row without POA does not override the billing row's N
  expect_false(ok[["J189"]])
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
  a <- qdb(con, "SELECT encounter_id, los_days, los_source FROM d_admissions ORDER BY encounter_id")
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
  expect_equal(qdb(con, "SELECT inhospital_death FROM d_admissions ORDER BY encounter_id")$inhospital_death,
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
  expect_equal(qdb(con, "SELECT inhospital_death FROM d_admissions ORDER BY encounter_id")$inhospital_death,
    c(TRUE, NA, FALSE))
})

test_that("observation stays are kept and flagged; outpatient visits are not", {
  con <- mem_con()
  fixture_std(con, rbind(
    adm("E1", inpt = TRUE, obs = FALSE),
    adm("E2", inpt = FALSE, obs = TRUE),
    adm("E3", inpt = FALSE, obs = FALSE)
  ))
  a <- qdb(con, "SELECT encounter_id, is_observation FROM d_admissions ORDER BY encounter_id")
  expect_equal(a$encounter_id, c("E1", "E2"))
  expect_equal(a$is_observation, c(FALSE, TRUE))
})

test_that("encounter with no date is excluded", {
  con <- mem_con()
  fixture_std(con, rbind(adm("E1"), adm("E2", date = NA)))
  expect_equal(qdb(con, "SELECT encounter_id FROM d_admissions")$encounter_id, "E1")
})

test_that("age at T0 comes from the birth date, else encounter age", {
  con <- mem_con()
  fixture_std(con,
    rbind(adm("E1", pid = "P1", encounter_age = 99L), adm("E2", pid = "P2", encounter_age = 40L)),
    patients = data.frame(patient_id = c("P1", "P2"), patient_birth_date = as.Date(c("1952-01-11", NA)))
  )
  a <- qdb(con, "SELECT encounter_id, age_at_t0, admission_year FROM d_admissions ORDER BY encounter_id")
  expect_equal(a$age_at_t0, c(69L, 40L))
  expect_equal(a$admission_year, c(2022L, 2022L))
})

test_that("d_admissions on the synthetic export matches the manifest", {
  con <- pe_test_con()
  m <- pe_test_manifest()
  n <- qdb(con, "SELECT count(*)::DOUBLE AS n, count(principal_dx)::DOUBLE AS p
               FROM d_admissions WHERE NOT is_observation")
  expect_equal(n$n, m$n_admissions_fresno)
  expect_equal(n$p, m$n_admissions_with_principal)
  s <- pe_db_summary(con)
  expect_equal(s$admissions, m$n_admissions_fresno)
  expect_equal(s$admissions_with_principal, m$n_admissions_with_principal)
  expect_lt(s$admissions_in_window, s$admissions)
})
