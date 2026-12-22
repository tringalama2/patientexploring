# Clone, censor and weight for treatment durations (plan M8 task 14).

ccw_plan <- list(short = c(1, 3), long = c(5, Inf))
one <- function(known_days, reason = "stopped", death_day = NA) data.frame(unit_id = "u", known_days = known_days, reason = reason, death_day = death_day)
cday <- function(...) unname(unlist(ccw_censor_day(one(...), ccw_plan, gap = 1L)))

test_that("a copy is dropped on the day its patient departs from the plan", {
  expect_equal(cday(3), c(NA, 5))            # 3 days: fits the shorter; day 5 is the second day without treatment
  expect_equal(cday(7), c(4, NA))            # treated on day 4: leaves the shorter
  expect_equal(cday(4), c(4, 6))             # in between: leaves both
  expect_equal(cday(2, "unknown"), c(3, 3))  # not known from day 3 on
  expect_equal(cday(4, "unknown"), c(4, 5))  # already past the shorter plan
  expect_equal(cday(6, "unknown"), c(4, NA)) # the known days already settle the longer plan
  expect_equal(cday(2, "died", 2), c(NA_real_, NA_real_)) # death on treatment isn't a departure
  expect_equal(unname(unlist(ccw_censor_day(one(2), list(short = c(1, 3), long = c(5, Inf)), gap = 0L))), c(NA, 3))
  # a longer plan with an upper limit
  expect_equal(unname(unlist(ccw_censor_day(one(9), list(short = c(1, 3), long = c(5, 7)), gap = 1L))), c(4, 8))
  expect_equal(unname(unlist(ccw_censor_day(one(6, "unknown"), list(short = c(1, 3), long = c(5, 7)), gap = 1L))), c(4, 7))
})

test_that("each copy has one row per day until it is dropped, the patient dies or the decision period ends", {
  d <- rbind(one(3), one(7), one(2, "died", 2))
  d$unit_id <- c("a", "b", "c")
  x <- ccw_expand(d, ccw_plan, horizon = 30L, gap = 1L)
  n <- function(id, arm) x[x$unit_id == id & x$arm == arm, ]
  expect_equal(attr(x, "last_day"), 5L) # the last day anyone departs
  expect_equal(n("a", "short")$day, 1:5)
  expect_equal(n("a", "long")$day, 1:5)
  expect_equal(n("a", "long")$censored, c(0, 0, 0, 0, 1))
  expect_equal(n("b", "short")$day, 1:4)
  # the death counts in both groups
  expect_equal(n("c", "short")$day, 1:2)
  expect_equal(n("c", "short")$event, c(0, 1))
  expect_equal(n("c", "long")$event, c(0, 1))
})

# Patients with a severity that shortens life and changes how long they are
# treated. `effect` is the log hazard ratio of a day after day 3 on treatment.
ccw_sim <- function(n, seed, effect = 0) {
  withr::with_seed(seed, {
    sev <- stats::rbinom(n, 1, 0.4)
    len <- 1 + stats::rpois(n, ifelse(sev == 1, 6, 2.5))
    death <- rep(NA_real_, n)
    for (t in 1:31) {
      h <- stats::plogis(-4.6 + 1.3 * sev + effect * (t > 3 & len >= 5))
      hit <- is.na(death) & stats::runif(n) < h
      death[hit] <- t
    }
    died <- !is.na(death) & death <= len + 1
    data.frame(unit_id = seq_len(n), known_days = ifelse(died, pmin(len, death), len), reason = ifelse(died, "died", "stopped"), death_day = death, sev = sev)
  })
}

test_that("with no true effect, comparing completed days is biased and the weighted comparison is not", {
  d <- ccw_sim(20000, 1)
  naive <- with(d, mean(!is.na(death_day[known_days >= 5])) - mean(!is.na(death_day[known_days <= 3])))
  x <- ccw_expand(d, ccw_plan, horizon = 30L, gap = 1L)
  unweighted <- ccw_risk(x, rep(1, nrow(x)), attr(x, "tail"))
  w <- ccw_weights(x, d["sev"])
  r <- ccw_risk(x, w$weights, attr(x, "tail"))
  rd <- r$risk[["long"]] - r$risk[["short"]]
  expect_gt(abs(naive), 0.05)
  expect_gt(abs(unweighted$risk[["long"]] - unweighted$risk[["short"]]), 0.03)
  expect_lt(abs(rd), 0.015)
})

test_that("a planted effect is recovered", {
  d <- ccw_sim(20000, 2, effect = 0.8)
  # the truth: the same patients, all given each plan
  truth <- vapply(c(short = 0, long = 0.8), function(e) {
    sev <- d$sev
    s <- vapply(0:1, function(k) prod(1 - stats::plogis(-4.6 + 1.3 * k + e * (1:31 > 3))), 0)
    1 - mean(s[sev + 1])
  }, 0)
  x <- ccw_expand(d, ccw_plan, horizon = 30L, gap = 1L)
  r <- ccw_risk(x, ccw_weights(x, d["sev"])$weights, attr(x, "tail"))
  expect_equal(r$risk[["long"]] - r$risk[["short"]], truth[["long"]] - truth[["short"]], tolerance = 0.15)
})

test_that("intervals come from resampling patients, with a fixed seed", {
  d <- ccw_sim(400, 3)
  e <- ccw_effect(d, d["sev"], ccw_plan, horizon = 30L, gap = 1L, reps = 40L)
  e2 <- ccw_effect(d, d["sev"], ccw_plan, horizon = 30L, gap = 1L, reps = 40L)
  expect_identical(e$rd, e2$rd)
  expect_true(e$rd$lo < e$rd$estimate && e$rd$estimate < e$rd$hi)
  expect_equal(nrow(e$curve), 2L * 31L)
  expect_true(all(c("departed", "unknown") %in% names(e$censored)))
  # the session's own random numbers are left alone
  set.seed(1); a <- stats::runif(1); set.seed(1); ccw_effect(d, d["sev"], ccw_plan, 30L, 1L, reps = 2L); expect_equal(stats::runif(1), a)
})
