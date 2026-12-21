# Table-1-only variables (Steve, 2026-12-20): describe the 38 AHRQ Elixhauser
# conditions as N (%) without putting them in the adjusted model.

describe_study <- function() {
  s <- t1_study()
  s$describe <- list("elix_anemdef", "elix_alcohol", "elix_cancer_solid")
  s
}

test_that("a new app study describes all 38 Elixhauser conditions and adjusts for the count", {
  s <- app_new_study()
  expect_length(s$describe, 38L)
  expect_true(all(startsWith(unlist(s$describe), "elix_")))
  expect_true("elix_count" %in% unlist(s$covariates))
  expect_false(any(unlist(s$describe) %in% unlist(s$covariates)))
})

test_that("described variables appear in Table 1 but not in the model", {
  r <- pe_run_study(pe_test_con(), describe_study(), lib_load())
  expect_true(all(c("elix_anemdef", "elix_alcohol", "elix_cancer_solid") %in% r$table1$data$variable))
  terms <- paste(r$model$table$term, collapse = " ")
  expect_false(grepl("elix_", terms))
  expect_match(r$methods, "not adjusted for", fixed = TRUE)
})

test_that("a described variable must be one allowed before time zero", {
  s <- describe_study()
  s$describe <- list("los")
  v <- study_validate(s, lib_load())
  expect_false(v$ok)
})

test_that("reconcile drops a described variable that becomes the exposure", {
  s <- describe_study()
  s$exposure$variable <- "elix_alcohol"
  r <- study_reconcile(s, lib_load())
  expect_false("elix_alcohol" %in% unlist(r$study$describe))
})
