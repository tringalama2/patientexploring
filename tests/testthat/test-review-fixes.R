# Final-review findings for milestone 3 (each test failed before its fix).

rf_df <- function(n_exp, ev_exp, n_ref, ev_ref) {
  n <- n_exp + n_ref
  tibble::tibble(unit_id = sprintf("E%d", seq_len(n)), patient_id = sprintf("P%d", seq_len(n)),
    t0 = as.Date("2022-01-01"), elix_hf = rep(c(TRUE, FALSE), c(n_exp, n_ref)),
    inhospital_death = c(rep(c(TRUE, FALSE), c(ev_exp, n_exp - ev_exp)), rep(c(TRUE, FALSE), c(ev_ref, n_ref - ev_ref))),
    sex = rep(c("Female", "Male"), length.out = n))
}
rf_study <- function() { s <- t1_study(); s$exposure$variable <- "elix_hf"; s$covariates <- list("sex"); s }

test_that("F1: an estimate whose 2x2 cells include 1 to 10 is not exported", {
  m <- an_logistic(rf_df(60, 4, 200, 30), rf_study(), lib_load())
  expect_equal(m$table$min_cell, 4)
  ex <- out_regression(m)
  expect_false(any(grepl("[0-9]\\.[0-9]{2} \\(", unlist(ex[1, -1]))))
  expect_match(paste(unlist(ex), collapse = " "), "fewer than 11")
  scr <- out_regression(m, exact_counts = TRUE)
  expect_match(scr[1, 2], "^[0-9]")
})

test_that("F5: a group with no events is reported as not estimable, even with exact counts", {
  m <- an_logistic(rf_df(60, 0, 200, 30), rf_study(), lib_load())
  ex <- out_regression(m, exact_counts = TRUE)
  expect_false(any(grepl("Inf", unlist(ex))))
  expect_match(paste(unlist(ex), collapse = " "), "no patients with")
})

test_that("F2: secondarily suppressed cells are marked differently from <11", {
  d <- tibble::tibble(variable = "race", label = "Race", level = c("A", "B", "C"), group = "Yes",
    n = c(5, 30, 40), pct = c(6.7, 40, 53.3), median = NA_real_, q1 = NA_real_, q3 = NA_real_, missing = 0, smd = 0.1)
  s <- out_suppress(d)
  expect_equal(s$n, c("<11", "*", "40"))
})

test_that("F3: a binary row is hidden when its complement is 1 to 10, and group N is shown", {
  df <- rf_df(60, 55, 60, 20)
  df$elix_diab_cx <- c(rep(TRUE, 55), rep(FALSE, 5), rep(TRUE, 30), rep(FALSE, 30))
  s <- rf_study(); s$covariates <- list("elix_diab_cx")
  t <- an_table1(df, s, lib_load())
  ex <- out_table1(t)
  expect_equal(ex$Characteristic[1], "N")
  row <- ex[grepl("diabetes", ex$Characteristic, ignore.case = TRUE), ]
  expect_false(grepl("^55", row$Yes))
})

test_that("F4: sensitivity counts that differ from the main analysis by 1 to 10 are hidden", {
  sens <- tibble::tibble(analysis = c("Main", "Sensitivity"), rule = c("a", "b"), label = "x",
    n = c(200, 193), events = c(40, 38), estimate = 1.2, conf_low = 0.9, conf_high = 1.5, note = "")
  ex <- out_sensitivity(sens)
  expect_false(any(ex$Admissions == "193"))
  expect_false(any(ex$Events == "38"))
  sens$n[2] <- 150; sens$events[2] <- 20
  ex <- out_sensitivity(sens)
  expect_equal(ex$Admissions[2], "150")
})

test_that("F6: the flow ends with the admissions analysed, and dropped counts are reported", {
  con <- pe_test_con()
  r <- pe_run_study(con, t1_study("los"), lib_load())
  expect_match(utils::tail(r$flow$step, 1), "Outcome recorded")
  expect_lte(utils::tail(r$flow$n_units, 1), r$flow$n_units[nrow(r$flow) - 1])
})

test_that("F11: methods text describes the AHRQ POA rule and the principal exclusion", {
  s <- t1_study(); s$covariates <- list("elix_hf")
  txt <- out_methods(s, lib_load())
  expect_match(txt, "AHRQ's present-on-admission rules")
  expect_match(txt, "principal diagnosis")
})

test_that("F15: dates are written without platform-specific format flags", {
  expect_equal(.fmt_date(as.Date("2020-06-01")), "June 1, 2020")
})

test_that("F12: suppression keeps going until no lone suppressed cell remains", {
  src <- paste(deparse(out_suppress), collapse = "\n")
  expect_false(grepl("for \\(i in 1:5\\)", src))
})
