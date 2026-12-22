# The Risks tab explains itself (Steve, 2026-12-21).

fake_tte_results <- function(events = c(16, 11)) {
  s <- t5_study()
  s$covariates <- list("age", "sex")
  list(study = s, effect = list(
    risks = tibble::tibble(arm = c("No treatment", "Systemic corticosteroids"), risk = c(0.101, 0.048), lo = c(0.063, 0.019), hi = c(0.158, 0.12)),
    rd = tibble::tibble(estimate = -0.052, lo = -0.117, hi = 0.012, p = 0.1),
    rr = tibble::tibble(estimate = 0.48, lo = 0.17, hi = 1.36, p = 0.1),
    arms = tibble::tibble(arm = c("No treatment", "Systemic corticosteroids"), n = c(153, 63), events = events)))
}

test_that("the risk table has a title with the outcome and notes that read its numbers", {
  tx <- out_effect_text(fake_tte_results(), lib_load())
  expect_match(tx$title, "^Risk of death within 30 days: systemic corticosteroids within 1 day of admission vs no")
  n <- paste(tx$notes, collapse = " ")
  expect_match(n, "10.1% would have death within 30 days if no one received", fixed = TRUE)
  expect_match(n, "5.2 fewer patients with death within 30 days per 100 treated", fixed = TRUE)
  expect_match(n, "includes 0, so no difference is still plausible", fixed = TRUE)
  expect_match(n, "52% lower", fixed = TRUE)
  expect_match(n, "age and sex", fixed = TRUE)
})

test_that("when the table hides small counts, the notes explain the measures without numbers", {
  tx <- out_effect_text(fake_tte_results(events = c(16, 4)), lib_load())
  n <- paste(tx$notes, collapse = " ")
  expect_false(grepl("10.1%", n, fixed = TRUE))
  expect_match(n, "below 1 means lower risk")
  # the app shows exact counts, so it reads the numbers
  expect_match(paste(out_effect_text(fake_tte_results(events = c(16, 4)), lib_load(), exact_counts = TRUE)$notes, collapse = " "),
    "4.8% if everyone did", fixed = TRUE)
})

test_that("results are numbered in paper order, tables and figures separately, with the supplement last", {
  items <- out_result_items(fake_tte_results(), lib_load())
  labels <- vapply(items, `[[`, "", "label")
  expect_equal(labels, c("Figure 1", "Table 1", "Table 2", "Figure 2", "Table 3", "Table 4",
    "eTable 1", "eTable 2", "eFigure 1", "eFigure 2"))
  expect_equal(items[[5]]$title, "Risk of Death Within 30 Days by Treatment Strategy")
  expect_match(items[[4]]$notes, "love plot")
  expect_true(all(vapply(items[7:10], `[[`, TRUE, "supplement")))
  a <- out_result_items(list(study = t1_study()), lib_load())
  expect_equal(vapply(a, `[[`, "", "label"), c("Figure 1", "Table 1", "Table 2", "Table 3"))
  expect_equal(a[[3]]$title, "Association of Admission Year With In-Hospital Death")
})
