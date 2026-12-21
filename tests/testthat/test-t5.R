# Test case T5 (design spec 8): TAVR vs. no TAVR within 2 days of the index
# aortic stenosis admission, 90-day death, pathway B (plan M5 task 4).

test_that("T5 runs end to end: arms, checks, balance, risks first, sensitivity analyses", {
  r <- t5_results()
  expect_s3_class(r, "pe_results")
  expect_equal(r$table1$groups, c("No treatment", "Transcatheter aortic valve replacement"))
  expect_false(any(r$feasibility$status == "hard_fail"))
  expect_true(all(c("overlap", "max_weight", "balance", "ess") %in% r$feasibility$check))
  expect_true(all(r$balance$smd_after < PE_MAX_SMD))
  expect_equal(r$effect$risks$arm, r$table1$groups)
  expect_true(all(c("love", "weights", "overlap") %in% names(r$plots)))
  expect_equal(nrow(r$sensitivity), 3L)
  expect_match(r$sensitivity$description[3], "grace period")
  expect_lte(r$sensitivity$n[3], r$sensitivity$n[1])
  expect_equal(nrow(r$protocol), 7L)
  expect_match(r$flow$step[8], "New users")
})

test_that("T5 weighting moves the planted confounded risk difference toward the truth (0)", {
  r <- t5_results()
  d <- build_analytic(pe_t5_con(), t5_study(), lib_load())$data
  crude <- mean(d$death_90d[d$treated]) - mean(d$death_90d[!d$treated])
  expect_lt(crude, 0) # TAVR goes to younger patients, who die less
  expect_lt(abs(r$effect$rd$estimate), abs(crude))
  expect_true(r$effect$rd$lo <= 0 && r$effect$rd$hi >= 0)
})

test_that("a pathway B study that fails a hard check returns checks and flow but no effect", {
  s <- t5_study()
  s$eligibility$age_min <- 89L
  r <- pe_run_study(pe_t5_con(), s, lib_load())
  expect_false(pe_feasible(r$feasibility))
  expect_null(r$effect$risks)
  expect_true(nrow(r$flow) > 0)
  expect_match(r$effect$reason, "feasibility")
})
