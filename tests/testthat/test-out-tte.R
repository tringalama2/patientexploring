# Pathway B outputs (plan M5 task 3).

test_that("pathway B methods use conditional causal wording and name the design choices", {
  txt <- t5_results()$methods
  expect_match(txt, "would have been observed under the emulated trial, assuming no unmeasured confounding")
  expect_match(txt, "within 1 day of admission")
  expect_match(txt, "90 days before admission")
  expect_match(txt, "inpatient medication orders \\(orders, not administrations\\)")
  expect_match(txt, "ordered")
  expect_no_match(txt, "billed")
  expect_match(txt, "stabilized inverse probability of treatment weights")
  expect_match(txt, "risk difference and risk ratio")
  expect_match(txt, "died within the grace period")
  expect_match(txt, "glucocorticoid_systemic_v1")
  expect_false(grepl("\\{\\{", txt))
  cpt <- out_methods(tavr_study(), lib_load())
  expect_match(cpt, "billed procedure codes in the tavr_cpt_v1, version 1 code set")
  expect_match(cpt, "within 2 days of admission")
})

test_that("the protocol table has the seven target trial components", {
  p <- out_protocol_table(t5_study(), lib_load())
  expect_equal(p$Component, c("Eligibility criteria", "Treatment strategies", "Assignment procedures",
    "Follow-up period", "Outcome", "Causal contrast", "Analysis plan"))
  expect_match(p$Emulation[2], "after day 1")
  expect_match(p$Emulation[2], "inpatient medication orders")
  expect_match(p$Emulation[1], "no systemic corticosteroids order running in the 90 days")
  expect_match(p$`Target trial`[2], "within 1 day of admission")
  expect_match(p$`Target trial`[4], "30 days")
  q <- out_protocol_table(tavr_study(), lib_load())
  expect_match(q$Emulation[2], "billed procedure codes")
  expect_match(q$Emulation[1], "no billed")
})

test_that("the effect table shows risks first, then RD and RR", {
  e <- out_effect(t5_results()$effect)
  expect_equal(e$Measure, c("Risk, No treatment", "Risk, Systemic corticosteroids",
    "Risk difference (percentage points)", "Risk ratio"))
  expect_match(e$`Weighted estimate (95% CI)`[1], "%")
})

test_that("small arms hide the risks in the export but not on screen", {
  eff <- t5_results()$effect
  eff$arms$events[2] <- 7
  expect_true(all(out_effect(eff)$`Weighted estimate (95% CI)` == ""))
  expect_equal(out_effect(eff)$Events[2], "<11")
  expect_true(all(nzchar(out_effect(eff, exact_counts = TRUE)$`Weighted estimate (95% CI)`)))
})

test_that("the weighted Table 1 export carries no counts", {
  r <- t5_results()
  w <- out_table1_weighted(r$table1_weighted, r$table1$groups)
  expect_false(any(w$Characteristic == "N"))
  body <- unlist(w[, c("Overall", r$table1$groups)])
  expect_true(all(body == "" | body == "<11" | grepl("%$|\\[", body)))
})

test_that("the pathway B bundle has every table, the plots and a Word file, and no patient-level columns", {
  dir <- withr::local_tempdir()
  out_bundle(t5_results(), dir)
  f <- list.files(dir)
  expect_true(all(c("table1.csv", "table1_weighted.csv", "balance.csv", "effect.csv", "protocol.csv", "flow.csv",
    "sensitivity.csv", "feasibility.csv", "love.png", "weights.png", "overlap.png", "results.docx", "study.json") %in% f))
  for (csv in f[grepl("csv$", f)]) {
    d <- utils::read.csv(file.path(dir, csv), check.names = FALSE)
    expect_false(any(c("patient_id", "unit_id", "treated_day") %in% names(d)), info = csv)
  }
})

test_that("pathway A methods still pass the banned-word test", {
  pat <- paste0("\\b(", paste(PE_BANNED_CAUSAL, collapse = "|"), ")\\b")
  expect_false(grepl(pat, tolower(out_methods(t1_study(), lib_load()))))
})

test_that("the weighted Table 1 export hides a weighted percentage whose cell has 1 to 10 patients (review C1)", {
  r <- t5_results()
  t1w <- r$table1_weighted
  expect_true("n_raw" %in% names(t1w$data))
  i <- which(t1w$data$level != "")[1]
  t1w$data$n_raw[i] <- 3
  w <- out_table1_weighted(t1w, r$table1$groups)
  row <- t1w$data[i, ]
  label <- if (row$level == "Yes") row$label else paste0("    ", row$level)
  k <- which(w$Characteristic == label)[1]
  expect_equal(w[[row$group]][k], "<11")
  expect_true(nzchar(out_table1_weighted(t1w, r$table1$groups, exact_counts = TRUE)[[row$group]][k]))
  expect_false(out_table1_weighted(t1w, r$table1$groups, exact_counts = TRUE)[[row$group]][k] == "<11")
})
