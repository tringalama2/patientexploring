# compile_study(): study -> ordered SQL text, nothing run (dev spec 5.3).

test_that("T1 compiles to the statements in run order", {
  sql <- compile_study(t1_study(), lib_load())
  expect_equal(names(sql), c(
    "cand", "units", "flow", "var_admission_year", "var_inhospital_death",
    "var_age", "var_sex", "var_race", "var_insurance", "analytic"
  ))
  expect_false(any(grepl("{{", sql, fixed = TRUE)))
  expect_match(sql[["cand"]], "codeset_pe_i26_v1", fixed = TRUE)
  expect_match(sql[["cand"]], "2025-05-31", fixed = TRUE)
})

test_that("the outcome horizon moves the T0 upper bound", {
  sql <- compile_study(t1_study("death_30d"), lib_load())
  expect_match(sql[["cand"]], "2025-05-01", fixed = TRUE)
})

test_that("an invalid study stops with its plain-language errors", {
  s <- t1_study(); s$outcome$variable <- NULL
  expect_error(compile_study(s, lib_load()), "Choose an outcome")
})

test_that("the cohort SQL is stable", {
  sql <- compile_study(t1_study(), lib_load())
  expect_snapshot(cat(sql[["cand"]]))
})
