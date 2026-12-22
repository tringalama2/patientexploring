# Test case T5 (design spec 8, plan M5b task 5): systemic corticosteroids
# ordered within 1 day vs. none in CAP admissions (COVID-19 excluded), 30-day
# death, 90-day washout, pathway B. The synthetic data plant age confounding
# and no steroid effect (true risk difference 0).

test_that("T5 runs end to end: arms, checks, balance, risks first, sensitivity analyses", {
  r <- t5_results()
  expect_s3_class(r, "pe_results")
  expect_equal(r$table1$groups, c("No treatment", "Systemic corticosteroids"))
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
  expect_match(r$flow$reason[8], "Treated in the 90 days before admission")
  expect_match(r$flow$reason[4], "outside the study window \\(June 1, 2020 to")
  expect_match(r$flow$reason[6], "COVID-19")
  expect_equal(r$flow_groups$group, paste0(c("Comparison: ", "Intervention: "), r$table1$groups))
  expect_equal(sum(r$flow_groups$n), utils::tail(r$flow$n_units, 1))
})

test_that("T5 weighting moves the planted confounded risk difference toward the truth (0)", {
  r <- t5_results()
  d <- build_analytic(pe_t5_con(), t5_study(), lib_load())$data
  crude <- mean(d$death_30d[d$treated]) - mean(d$death_30d[!d$treated])
  expect_gt(crude, 0) # steroids go to older patients, who die more
  expect_lt(abs(r$effect$rd$estimate), abs(crude))
  expect_true(r$effect$rd$lo <= 0 && r$effect$rd$hi >= 0)
})

test_that("a pathway B study that fails a hard check returns checks and flow but no effect", {
  s <- t5_study()
  s$eligibility$age_max <- 25L # few deaths and few treated at these ages
  r <- pe_run_study(pe_t5_con(), s, lib_load())
  expect_false(pe_feasible(r$feasibility))
  expect_null(r$effect$risks)
  expect_true(nrow(r$flow) > 0)
  expect_match(r$effect$reason, "feasibility")
})

# Review fixes (M5 final review): extreme cases end in plain checks, not R errors.
t5_b <- function() build_analytic(pe_t5_con(), t5_study(), lib_load())

test_that("a treated subgroup certain to be treated is a hard fail on overlap (review I1)", {
  b <- t5_b()
  tr <- which(b$data$treated)
  b$data$insurance[tr[seq_len(length(tr) %/% 2)]] <- "Only treated"
  a <- .analyse_tte(b, t5_study(), lib_load())
  expect_equal(a$feasibility$status[a$feasibility$check == "overlap"], "hard_fail")
  expect_null(a$effect)
})

test_that("a group with no events gives no estimate, with a plain reason (review I2)", {
  b <- t5_b()
  b$data$death_30d[b$data$treated] <- FALSE
  a <- .analyse_tte(b, t5_study(), lib_load())
  expect_null(a$effect)
  expect_true(any(a$feasibility$status == "hard_fail" & grepl("no patients with the outcome|without the outcome", a$feasibility$message)))
})

test_that("an unexpected error in the effect step becomes a hard-fail row (review I5)", {
  local_mocked_bindings(an_iptw_effect = function(...) stop("boom"))
  a <- .analyse_tte(t5_b(), t5_study(), lib_load())
  expect_null(a$effect)
  expect_true(any(a$feasibility$status == "hard_fail"))
})
