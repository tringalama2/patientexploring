# Methods paragraph and flow diagram (plan M3 task 7).

banned_hits <- function(txt) {
  pat <- paste0("\\b(", paste(PE_BANNED_CAUSAL, collapse = "|"), ")\\b")
  regmatches(tolower(txt), gregexpr(pat, tolower(txt)))[[1]]
}
methods_studies <- function() {
  a <- t1_study()
  b <- t1_study("los"); b$unit <- "all_admissions"; b$eligibility$dx_position <- "principal"
  c <- t1_study("readmit_30d"); c$exposure$variable <- "elix_hf"
  c$covariates <- list("age", "charlson_score", "hfrs_group", "elix_diab_cx")
  list(a = a, b = b, c = c)
}

test_that("pathway A methods text never uses causal words", {
  for (s in methods_studies()) {
    txt <- out_methods(s, lib_load())
    expect_equal(banned_hits(txt), character(0), info = txt)
  }
})

test_that("methods text names code sets, rules, model and sources", {
  local_draft_codesets()
  st <- methods_studies()
  a <- out_methods(st$a, lib_load())
  expect_match(a, "pe_i26_v1")
  expect_match(a, "present on admission")
  expect_match(a, "as the principal diagnosis") # sensitivity
  expect_match(a, "logistic regression")
  expect_match(a, "linear trend")
  expect_match(a, "not yet signed off")
  b <- out_methods(st$b, lib_load())
  expect_match(b, "clustered by patient")
  expect_match(b, "ratios of geometric means")
  c <- out_methods(st$c, lib_load())
  expect_match(c, "AHRQ Elixhauser Comorbidity Software Refined")
  expect_match(c, "Quan 2005")
  expect_match(c, "Gilbert 2018")
  expect_match(c, "at least 30 days of follow-up after discharge")
  expect_match(c, "Adjusted models included age, Charlson comorbidity index, Hospital Frailty Risk Score group, and diabetes")
  expect_false(grepl("\\{\\{", c))
})

test_that("the flow diagram has a box per step, a side box per exclusion with its reason, and shows hidden counts as <11", {
  f <- tibble::tibble(step_order = 1:3, step = c("a", "b", "c"), n_units = c(500, 300, NA), n_patients = c(400, 250, NA),
    reason = c("", "Too old", "No outcome"))
  g <- out_flow(f)
  expect_s3_class(g, "ggplot")
  expect_equal(nrow(ggplot2::layer_data(g, 1)), 5) # 3 steps + 2 exclusion boxes
  txt <- ggplot2::layer_data(g, 2)$label
  expect_true(any(grepl("Excluded: 200 admissions\nToo old", txt)))
  expect_true(any(grepl("Excluded: at least 290 admissions\nNo outcome", txt))) # 300 - <11 isn't shown exactly
  expect_true(any(grepl("<11", txt)))
  expect_gt(attr(g, "height_in"), 1)
})

test_that("the flow diagram splits the analysed admissions into the groups and lists merged reasons", {
  f <- tibble::tibble(step_order = 1:2, step = c("a", "b; c"), n_units = c(500, 300), n_patients = c(400, 250),
    reason = c("", "Too old\nNo outcome"))
  grp <- tibble::tibble(group = c("Comparison: No treatment", "Intervention: Steroids"), n = c(200, 100))
  g <- out_flow(f, grp)
  txt <- ggplot2::layer_data(g, 2)$label
  expect_true(any(grepl("\u2022 Too old\n\u2022 No outcome", txt)))
  expect_true(any(grepl("Intervention: Steroids\n100 admissions", txt)))
  expect_equal(nrow(ggplot2::layer_data(g, 1)), 5) # 2 steps, 1 exclusion, 2 groups
  many <- tibble::tibble(group = paste("Year", 2020:2025), n = rep(50, 6))
  expect_true(any(grepl("Analysed, by group", ggplot2::layer_data(out_flow(f, many), 2)$label)))
})

test_that("the methods state the POA rule, and pathway B's principal rule needs POA (review I4)", {
  lib <- lib_load()
  a <- out_methods(t1_study(), lib)
  expect_match(a, "unless its present-on-admission indicator was N")
  expect_no_match(a, "principal diagnosis also had to be present")
  b <- t5_study(); b$eligibility$dx_position <- "principal"
  expect_match(out_methods(b, lib), "principal diagnosis also had to be present on admission")
  expect_no_match(out_methods(t5_study(), lib), "\\barms?\\b")
})
