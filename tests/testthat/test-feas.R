# Feasibility checks (plan M3 task 5; design 6 screen 7; Fourati 2026 p.11).

fx <- function(n_exp, n_ref, ev_exp, ev_ref, miss = 0) {
  n <- n_exp + n_ref
  tibble::tibble(unit_id = sprintf("E%d", seq_len(n)), patient_id = sprintf("P%d", seq_len(n)),
    t0 = as.Date("2022-01-01"),
    elix_hf = rep(c(TRUE, FALSE), c(n_exp, n_ref)),
    inhospital_death = c(rep(c(TRUE, FALSE), c(ev_exp, n_exp - ev_exp)), rep(c(TRUE, FALSE), c(ev_ref, n_ref - ev_ref))),
    sex = rep(c("Female", "Male"), length.out = n)) |>
    (\(d) { if (miss) d$inhospital_death[seq_len(miss)] <- NA; d })()
}
fs <- function(cov = list()) {
  s <- t1_study(); s$exposure$variable <- "elix_hf"; s$covariates <- cov; s
}
chk <- function(f, name) f[f$check == name, ]

test_that("fewer than 10 events is a hard fail; 10 passes", {
  f <- feas_check(fx(60, 60, 4, 5), fs(), lib_load())
  expect_equal(chk(f, "events")$status, "hard_fail")
  expect_false(pe_feasible(f))
  expect_match(chk(f, "events")$message, "Fewer than 10 patients had the outcome")
  f <- feas_check(fx(60, 60, 5, 5), fs(), lib_load())
  expect_equal(chk(f, "events")$status, "pass")
})

test_that("an exposed group under 50 is a hard fail; 50 passes", {
  expect_equal(chk(feas_check(fx(49, 100, 10, 10), fs(), lib_load()), "exposed")$status, "hard_fail")
  expect_equal(chk(feas_check(fx(50, 100, 10, 10), fs(), lib_load()), "exposed")$status, "pass")
})

test_that("events per variable under 10 is a soft fail", {
  df <- fx(100, 100, 5, 5) # 10 events, 1 df -> EPV 10
  expect_equal(chk(feas_check(df, fs(), lib_load()), "epv")$status, "pass")
  # sex adds 1 df -> EPV 5
  f <- feas_check(df, fs(list("sex")), lib_load())
  expect_equal(chk(f, "epv")$status, "soft_fail")
  expect_equal(chk(f, "epv")$value, 5)
  expect_true(pe_feasible(f))
})

test_that("an exposure group with no events is flagged as unstable", {
  f <- feas_check(fx(60, 60, 0, 12), fs(), lib_load())
  expect_equal(chk(f, "separation")$status, "soft_fail")
  expect_match(chk(f, "separation")$message, "Yes")
})

test_that("more than 5% missing outcomes is a soft fail (6 of 120 is exactly 5%)", {
  expect_equal(chk(feas_check(fx(60, 60, 10, 10, miss = 7), fs(), lib_load()), "outcome_missing")$status, "soft_fail")
  expect_equal(chk(feas_check(fx(60, 60, 10, 10, miss = 6), fs(), lib_load()), "outcome_missing")$status, "pass")
})

test_that("messages never quote counts under 11", {
  f <- feas_check(fx(49, 60, 2, 3), fs(), lib_load())
  nums <- as.numeric(unlist(regmatches(f$message, gregexpr("[0-9]+", f$message))))
  expect_false(any(nums >= 1 & nums <= 10 & !nums %in% c(PE_MIN_EVENTS, PE_MIN_EPV, 5)))
})
