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
  # the app's table shows the SMD after weighting (Steve, 2026-12-21)
  b <- t1w$gt$table_body
  bal <- an_balance(fit, sim_study(), lib_load())$table
  expect_equal(b$smd[b$variable == "age" & b$row_type == "label"], sprintf("%.2f", bal$smd_after[bal$variable == "age"]))
  expect_match(t1w$gt$table_styling$header$label[t1w$gt$table_styling$header$column == "smd"], "after weighting")
  expect_true("SMD after weighting" %in% names(out_table1_weighted(t1w, fit$prep$groups)))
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

# Small and one-sided covariate groups (Steve, 2026-12-21: rare race groups
# that were all treated or all untreated blocked the CAP study).
sim_race <- function(n = 2000, seed = 2) {
  df <- sim_tte(n, seed)
  df$race <- ifelse(seq_len(n) %% 2 == 0, "White", "Hispanic")
  tr <- which(df$treated); un <- which(!df$treated)
  df$race[tr[1:4]] <- "Unknown"           # all treated, tiny
  df$race[un[1:5]] <- "American Indian"   # all untreated, tiny
  df$insurance <- "Unknown"               # constant: no coverage file
  df
}

test_that("small categories are combined for the treatment model, so rare race groups no longer block it", {
  lib <- lib_load()
  s <- sim_study(); s$covariates <- list("age", "sex", "race")
  df <- sim_race()
  fit <- an_iptw(df, s, lib)
  expect_setequal(fit$merged$race, c("Unknown", "American Indian"))
  expect_true(PE_SMALL_GROUP_LABEL %in% fit$data$race)
  f <- feas_check(df, s, lib, iptw = fit)
  expect_equal(f$status[f$check == "overlap"], "pass")
  expect_match(f$message[f$check == "small_groups"], "American Indian")
  # Table 1 keeps the original categories
  expect_true("American Indian" %in% an_prepare(df, s, lib)$df$race)
})

test_that("a group that is still one-sided after combining is named in the overlap message", {
  lib <- lib_load()
  s <- sim_study(); s$covariates <- list("age", "race")
  df <- sim_race()
  df$race[df$race == "American Indian"] <- "White"
  df$race[df$treated][1:30] <- "Asian" # treated only: combined with Unknown, still treated only
  fit <- an_iptw(df, s, lib)
  f <- feas_check(df, s, lib, iptw = fit)
  expect_equal(f$status[f$check == "overlap"], "hard_fail")
  expect_match(f$message[f$check == "overlap"],
    sprintf("Race: everyone recorded as \u201c%s\u201d (Asian) was in the intervention group", PE_SMALL_GROUP_LABEL), fixed = TRUE)
  expect_false(grepl("[0-9]", sub("^.*fairly\\.", "", f$message[f$check == "overlap"]))) # no counts
})

test_that("a covariate with one value for everyone is left out and reported, not a crash", {
  lib <- lib_load()
  s <- sim_study(); s$covariates <- list("age", "insurance")
  df <- sim_race()
  fit <- an_iptw(df, s, lib)
  expect_equal(fit$constant, "insurance")
  f <- feas_check(df, s, lib, iptw = fit)
  expect_match(f$message[f$check == "constant"], "Insurance had the same value for every patient")
  expect_s3_class(an_balance(fit, s, lib)$table, "tbl_df")
})

test_that("one yes/no covariate alone gives a balance table (cobalt names the score rows differently)", {
  lib <- lib_load()
  s <- sim_study(); s$covariates <- list("sex")
  fit <- an_iptw(sim_tte(500), s, lib)
  expect_equal(an_balance(fit, s, lib)$table$variable, "sex")
})

test_that("the methods say which categories were combined and which covariate was left out", {
  s <- sim_study(); s$covariates <- list("age", "race", "insurance")
  m <- out_methods(s, lib_load(), list(merged = list(race = c("American Indian", "Unknown")), constant = "insurance"))
  expect_match(m, "categories with fewer than 10 patients in either group were combined (race: American Indian, Unknown)", fixed = TRUE)
  expect_match(m, "Insurance had the same value for every patient", fixed = TRUE)
})
