# Test case T1 (design spec 8): trends in PE admissions and in-hospital
# mortality, at the engine level (no screens), on tiny synthetic data.

test_that("T1 on synthetic data: one row per patient, flow ends at the manifest count", {
  con <- pe_test_con()
  m <- pe_test_manifest()
  # death_30d moves the T0 upper bound back 30 days, the horizon the
  # generator's manifest counts use.
  r <- build_analytic(con, t1_study("death_30d"))
  expect_equal(nrow(r$data), m$n_pe_index_poa_in_window)
  expect_equal(utils::tail(r$flow$n_units, 1), m$n_pe_index_poa_in_window)
  expect_equal(anyDuplicated(r$data$patient_id), 0)
  rp <- build_analytic(con, t1_study("death_30d", dx_position = "principal"))
  expect_equal(nrow(rp$data), m$n_pe_index_principal_in_window)
})

test_that("T1 analytic columns are typed for modelling", {
  r <- build_analytic(pe_test_con(), t1_study())
  d <- r$data
  expect_type(d$admission_year, "character")
  expect_type(d$age, "double")
  expect_lte(max(d$age), 90)
  expect_gte(min(d$age), 18)
  expect_type(d$inhospital_death, "logical")
  expect_false(anyNA(d$insurance))
  expect_false(anyNA(d$race))
  expect_true(all(d$t0 >= as.Date("2020-06-01") & d$t0 <= as.Date("2025-05-31")))
  expect_equal(sum(attr(d, "insurance_source")), nrow(d))
})

test_that("T1 study file round-trips and validates", {
  s <- study_read(system.file("studies", "t1_pe_trends.json", package = "patientexploring"))
  v <- study_validate(s, lib_load())
  expect_true(v$ok)
  expect_equal(s$outcome$variable, "inhospital_death")
})

test_that("all_admissions unit gives at least as many rows as index_admission", {
  con <- pe_test_con()
  s <- t1_study(); s$unit <- "all_admissions"
  n_all <- nrow(build_analytic(con, s)$data)
  n_idx <- nrow(build_analytic(con, t1_study())$data)
  expect_gte(n_all, n_idx)
  expect_equal(nrow(build_analytic(con, s)$flow), 6)
})
