# pe_run_study(): every pathway A output from one call (plan M3 task 9).

test_that("T1 on tiny synthetic data returns every output and a two-row sensitivity table", {
  local_draft_codesets()
  con <- pe_test_con()
  r <- pe_run_study(con, t1_study("los"), lib_load())
  expect_s3_class(r, "pe_results")
  expect_true(all(c("study", "flow", "table1", "model", "feasibility", "methods", "sensitivity",
    "codesets") %in% names(r)))
  expect_null(r$data) # no patient rows in results
  sens <- r$sensitivity
  expect_equal(unique(sens$analysis), c("Main", "Sensitivity"))
  n_main <- unique(sens$n[sens$analysis == "Main"])
  n_sens <- unique(sens$n[sens$analysis == "Sensitivity"])
  expect_lte(n_sens, n_main)
  expect_true(any(r$codesets$draft))
  expect_match(r$methods, "geometric means")
})

test_that("a hard feasibility failure keeps flow and Table 1 but drops the model", {
  con <- mem_con()
  setup(con, list(pe_adm("E1", "P1", "2021-03-01"), pe_adm("E2", "P2", "2021-04-01")))
  r <- pe_run_study(con, t1_study(), lib_load())
  expect_false(pe_feasible(r$feasibility))
  expect_null(r$model$table)
  expect_s3_class(r$table1, "pe_table1")
  expect_equal(nrow(r$flow), 8) # 7 eligibility steps + analysed
})

test_that("an empty cohort runs through every output without an error", {
  con <- mem_con()
  setup(con, list(list(enc = adm("E1"), dx = dxrow("I10", poa = "Y"))))
  s <- t1_study(); s$exposure$variable <- "insurance"; s$covariates <- list("age", "sex")
  r <- pe_run_study(con, s, lib_load())
  expect_false(pe_feasible(r$feasibility))
  expect_true(all(r$flow$n_units == 0))
  dir <- withr::local_tempdir()
  expect_silent(out_bundle(r, dir))
})
