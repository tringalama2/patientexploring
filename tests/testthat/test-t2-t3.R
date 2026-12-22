# Test cases T2 and T3 (design spec 8) at the engine level, and the planted
# cirrhosis effect (dev spec 11: planted-effect test).

read_case <- function(f) study_read(system.file("studies", f, package = "patientexploring"))

test_that("T2 and T3 study files validate", {
  for (f in c("t2_as_insurance_death.json", "t3_sepsis_cirrhosis.json")) {
    v <- study_validate(read_case(f), lib_load())
    expect_true(v$ok, info = paste(f, toString(v$errors)))
  }
})

test_that("T2 (insurance and in-hospital death in aortic stenosis) runs end to end on tiny synthetic data", {
  r <- pe_run_study(pe_test_con(), read_case("t2_as_insurance_death.json"), lib_load())
  expect_s3_class(r, "pe_results")
  expect_gt(utils::tail(r$flow$n_units, 1), 0)
  expect_true("inhospital_death" %in% r$table1$data$variable)
  dir <- withr::local_tempdir()
  expect_silent(out_bundle(r, dir))
})

test_that("T3 runs end to end on tiny synthetic data with association-only wording", {
  r <- pe_run_study(pe_test_con(), read_case("t3_sepsis_cirrhosis.json"), lib_load())
  expect_equal(r$table1$groups, c("No", "Yes"))
  expect_equal(sum(r$flow_groups$n), utils::tail(r$flow$n_units, 1))
  expect_match(r$flow_groups$group[1], ": No$")
  pat <- paste0("\\b(", paste(PE_BANNED_CAUSAL, collapse = "|"), ")\\b")
  expect_false(grepl(pat, tolower(r$methods)))
  expect_match(r$methods, "Gilbert 2018")
})

test_that("the planted cirrhosis odds ratio of 2.0 is recovered (medium synthetic set)", {
  skip_on_cran()
  skip_on_os(c("mac", "windows"))
  d <- file.path(tempdir(), "pe planted")
  unlink(d, recursive = TRUE)
  synth_generate(d, n_patients = 40000, seed = 7, profile = "light", overrides = list(sepsis_rate = 0.5, pe_rate = 0.02))
  con <- pe_build_db(d)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  r <- pe_run_study(con, read_case("t3_sepsis_cirrhosis.json"), lib_load())
  t <- r$model$table
  expect_true(pe_feasible(r$feasibility))
  expect_lte(t$conf_low_adj, 2)
  expect_gte(t$conf_high_adj, 2)
  expect_gt(t$estimate_adj, 1.3)
})
