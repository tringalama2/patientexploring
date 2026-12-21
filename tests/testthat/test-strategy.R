# Pathway B strategies (plan M5 task 1): study spec, timing rules, SQL.

test_that("a new pathway B study has the default strategy settings and analysis", {
  s <- study_new("tte")
  expect_equal(s$strategies$control, "none")
  expect_equal(s$strategies$grace_days, PE_GRACE_DAYS)
  expect_equal(s$strategies$new_user_days, PE_NEW_USER_DAYS)
  expect_equal(s$analysis, list(estimand = "ATE", method = "iptw_stabilized"))
  expect_null(study_new()$strategies)
  expect_true(study_validate(t5_study(), lib_load())$ok)
})

test_that("timing rules for strategies refuse out-of-range grace and washout", {
  expect_null(timing_check_strategy(2L, 365L))
  expect_match(timing_check_strategy(-1L, 365L), "grace")
  expect_match(timing_check_strategy(PE_GRACE_MAX + 1L, 365L), "grace")
  expect_match(timing_check_strategy(2L, 0L), "new")
})

test_that("pathway B studies are refused when the strategy, unit or outcome don't fit", {
  lib <- lib_load()
  s <- t5_study(); s$strategies$treat <- NULL
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "treatment")
  s <- t5_study(); s$strategies$treat <- "pe_i26_v1"
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "treatment")
  s <- t5_study(); s$strategies$grace_days <- 31L
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "grace")
  s <- t5_study(); s$unit <- "all_admissions"
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "first")
  s <- t5_study(); s$outcome$variable <- "los"
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "yes/no")
  s <- t5_study(); s$exposure$variable <- "cirrhosis"
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "exposure")
})

test_that("an older or hand-made pathway B file gets default strategy settings, and bad ones are refused", {
  s <- unclass(t5_study()); s$strategies$grace_days <- NULL; s$analysis <- NULL
  f <- study_fill_defaults(s)
  expect_equal(f$strategies$grace_days, PE_GRACE_DAYS)
  expect_equal(f$analysis$method, "iptw_stabilized")
  s <- unclass(t5_study()); s$strategies$grace_days <- "two"
  expect_null(study_fill_defaults(s))
  s <- unclass(t5_study()); s$strategies <- "tavr"
  expect_null(study_fill_defaults(s))
})

test_that("T5 compiles to the same SQL as last time", {
  expect_snapshot(cat(compile_study(t5_study(), lib_load()), sep = "\n\n"))
})

test_that("the arm is set by the procedure date within the grace period, and prevalent users are dropped", {
  r <- build_analytic(pe_t5_con(), t5_study(), lib_load())
  d <- r$data
  expect_true(all(c("treated", "treated_day", "died_in_grace") %in% names(d)))
  expect_true(all(d$treated_day[d$treated] %in% 0:2))
  late <- !d$treated & !is.na(d$treated_day)
  expect_gt(sum(late), 0) # treated after the grace period stays in the control arm (ITT)
  expect_true(all(d$treated_day[late] > 2))
  expect_gt(sum(d$treated), 50)
  expect_gt(sum(!d$treated), 50)
  nu <- r$flow[grepl("new user|before admission", r$flow$step, ignore.case = TRUE), ]
  expect_equal(nrow(nu), 1L)
  prev <- r$flow$n_units[nrow(r$flow) - 1L]
  expect_lt(nu$n_units, prev) # some prevalent users were dropped
  expect_equal(nu$n_units, nrow(d))
})

test_that("the outcome can't be the treatment itself (review I3)", {
  lib <- lib_load()
  tavr_out <- names(Filter(function(v) identical(v$params$codeset, "tavr_cpt_v1") && "outcome" %in% v$roles, lib))
  expect_gt(length(tavr_out), 0)
  s <- t5_study(); s$outcome$variable <- tavr_out[1]
  v <- study_validate(s, lib)
  expect_false(v$ok)
  expect_match(paste(v$errors, collapse = " "), "the treatment itself")
  expect_false(tavr_out[1] %in% outcome_choices(lib, t5_study())$id)
})
