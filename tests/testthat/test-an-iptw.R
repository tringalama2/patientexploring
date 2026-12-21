# Pathway B analysis layer (plan M5 task 2): IPTW with stabilized weights for
# the ATE, balance, weighted risks with RD and RR, B feasibility checks.

# Simulated data with known truth: age drives both treatment and death, and
# treatment has no effect, so the true RD is 0 and the true RR is 1.
sim_tte <- function(n = 4000, seed = 1, split = FALSE) {
  set.seed(seed)
  age <- if (split) c(runif(n / 2, 82, 95), runif(n / 2, 40, 58)) else runif(n, 50, 95)
  treated <- if (split) rep(c(TRUE, FALSE), each = n / 2) else stats::runif(n) < stats::plogis(2 - 0.06 * (age - 50))
  death <- stats::runif(n) < stats::plogis(-4 + 0.06 * (age - 50))
  tibble::tibble(unit_id = paste0("u", seq_len(n)), patient_id = paste0("p", seq_len(n)), t0 = as.Date("2022-01-01"),
    treated = treated, treated_day = ifelse(treated, 0L, NA_integer_), died_in_grace = FALSE,
    age = age, sex = sample(c("Female", "Male"), n, TRUE), death_90d = death)
}
sim_study <- function() {
  s <- t5_study()
  s$outcome$variable <- "death_90d"
  s$covariates <- list("age", "sex")
  s
}

test_that("IPTW removes the planted confounding: weighted RD near the truth, crude RD not", {
  df <- sim_tte()
  lib <- lib_load()
  fit <- an_iptw(df, sim_study(), lib)
  w <- fit$w$weights
  expect_equal(mean(w), 1, tolerance = 0.1) # stabilized
  eff <- an_iptw_effect(fit, sim_study(), lib)
  crude <- mean(df$death_90d[df$treated]) - mean(df$death_90d[!df$treated])
  expect_lt(crude, -0.03)
  expect_lt(abs(eff$rd$estimate), abs(crude) / 2)
  expect_lt(abs(eff$rd$estimate), 0.03)
  expect_true(eff$rr$lo <= 1 && eff$rr$hi >= 1)
  expect_equal(eff$risks$arm, levels(fit$data$.group))
  expect_true(all(eff$risks$lo < eff$risks$risk & eff$risks$risk < eff$risks$hi))
})

test_that("balance after weighting is under 0.1 and the love plot is a ggplot", {
  df <- sim_tte()
  fit <- an_iptw(df, sim_study(), lib_load())
  b <- an_balance(fit, sim_study(), lib_load())
  expect_true(all(c("variable", "label", "smd_before", "smd_after") %in% names(b$table)))
  expect_gt(b$table$smd_before[b$table$variable == "age"], 0.1)
  expect_true(all(b$table$smd_after < 0.1))
  expect_s3_class(b$love, "ggplot")
})

test_that("the weighted Table 1 has percentages, medians and SMDs but no counts", {
  df <- sim_tte()
  fit <- an_iptw(df, sim_study(), lib_load())
  t1w <- an_table1_weighted(fit, sim_study(), lib_load())
  expect_false("n" %in% names(t1w$data))
  expect_true(all(c("variable", "label", "level", "group", "pct", "median", "q1", "q3", "smd") %in% names(t1w$data)))
  age <- t1w$data[t1w$data$variable == "age", ]
  expect_lt(abs(diff(age$median[age$group != "Overall"])), 3)
  expect_false(is.null(t1w$gt))
})

test_that("weight and overlap plots are ggplots", {
  fit <- an_iptw(sim_tte(), sim_study(), lib_load())
  pl <- an_weight_plots(fit)
  expect_s3_class(pl$weights, "ggplot")
  expect_s3_class(pl$overlap, "ggplot")
})

test_that("no overlap between arms is a hard fail, with no R error", {
  df <- sim_tte(split = TRUE)
  fit <- an_iptw(df, sim_study(), lib_load())
  f <- feas_check(df, sim_study(), lib_load(), iptw = fit)
  expect_equal(f$status[f$check == "overlap"], "hard_fail")
  expect_false(pe_feasible(f))
})

test_that("an arm under 50 is a hard fail; good data passes every B check", {
  lib <- lib_load()
  df <- sim_tte()
  fit <- an_iptw(df, sim_study(), lib)
  f <- feas_check(df, sim_study(), lib, iptw = fit)
  expect_true(all(c("events", "exposed", "overlap", "max_weight", "balance", "ess") %in% f$check))
  expect_true(pe_feasible(f))
  small <- df[c(which(df$treated)[1:30], which(!df$treated)), ]
  f2 <- feas_check(small, sim_study(), lib)
  expect_equal(f2$status[f2$check == "exposed"], "hard_fail")
})

test_that("pathway B Table 1 groups are No treatment vs the treatment", {
  t1 <- an_table1(sim_tte(), sim_study(), lib_load())
  expect_equal(t1$groups, c("No treatment", "Systemic corticosteroids"))
})
