# Timing rules (dev spec 5.2, design 6): what may be measured when.

v <- function(window, label = "Thing") list(id = "thing", label = label, window = window)

test_that("T0 bounds follow the enrollment window and outcome horizon", {
  expect_equal(timing_t0_bounds(0), as.Date(c("2020-06-01", "2025-05-31")))
  expect_equal(timing_t0_bounds(30)[2], as.Date("2025-05-01"))
  expect_error(timing_t0_bounds(-1))
})

test_that("covariates must be known at admission", {
  expect_null(timing_check(v("at_t0"), "covariate"))
  expect_null(timing_check(v(list(start = -365, end = 0)), "covariate"))
  expect_null(timing_check(v("at_t0"), "exposure_a"))
  expect_match(timing_check(v("index_stay", "Length of stay"), "covariate"), "after admission")
  expect_match(timing_check(v(list(start = 0, end = 3)), "exposure_a"), "after admission")
})

test_that("covariates can't look back further than the lookback", {
  expect_match(timing_check(v(list(start = -730, end = 0)), "covariate"), "365-day")
  expect_null(timing_check(v(list(start = -730, end = 0)), "covariate", lookback = 730))
})

test_that("outcomes must come after T0", {
  expect_null(timing_check(v("index_stay"), "outcome"))
  expect_null(timing_check(v(list(start = 1, end = 30)), "outcome"))
  expect_match(timing_check(v("at_t0", "Age"), "outcome"), "known at admission")
  expect_match(timing_check(v(list(start = 0, end = 30)), "outcome"), "known at admission")
  expect_error(timing_check(v("at_t0"), "nonsense"))
})

test_that("horizon is 0 for the index stay, else the window end", {
  expect_equal(timing_horizon(v("index_stay")), 0L)
  expect_equal(timing_horizon(v(list(start = 1, end = 30))), 30L)
})
