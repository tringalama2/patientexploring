# Screens 4 to 6: exposure, outcome, covariates (M4 task 5).

app_state_for <- function(study) {
  shiny::reactiveValues(data_dir = pe_test_dir(), summary = list(patients = 1), con = pe_test_con(),
    study = study, count = NULL, results = list(x = 1), notes = character(0), study_rev = 0L)
}

test_that("a new study in the app starts with the suggested covariates", {
  expect_equal(as.character(unlist(app_new_study()$covariates)), PE_SUGGESTED_COVARIATES)
  expect_equal(PE_SUGGESTED_COVARIATES, c("age", "sex", "race", "ethnicity", "insurance", "elix_count"))
})

test_that("reconcile removes a covariate that became the exposure or the outcome, and says so", {
  lib <- lib_load()
  s <- t1_study()
  s$covariates <- list("age", "cirrhosis", "insurance")
  s$exposure$variable <- "cirrhosis"
  r <- study_reconcile(s, lib)
  expect_equal(as.character(unlist(r$study$covariates)), c("age", "insurance"))
  expect_match(r$notes, "Cirrhosis was removed from the covariates because it is now the exposure", fixed = TRUE)
  expect_length(study_reconcile(r$study, lib)$notes, 0L)
  s$exposure$variable <- "los" # not a pathway A exposure
  r <- study_reconcile(s, lib)
  expect_null(r$study$exposure$variable)
  expect_match(paste(r$notes, collapse = " "), "can't be the exposure")
})

test_that("choosing an exposure reconciles the covariates and clears old results", {
  s <- t1_study()
  s$covariates <- list("age", "insurance")
  pe_test_server(mod_exposure_server, args = list(state = app_state_for(s)), {
    session$setInputs(exposure = "insurance")
    expect_equal(state$study$exposure$variable, "insurance")
    expect_equal(as.character(unlist(state$study$covariates)), "age")
    expect_null(state$results)
    expect_match(state$notes, "Insurance was removed", fixed = TRUE)
  })
})

test_that("choosing readmission shows its follow-up rule and caveat", {
  pe_test_server(mod_outcome_server, args = list(state = app_state_for(t1_study())), {
    session$setInputs(outcome = "readmit_30d")
    expect_equal(state$study$outcome$variable, "readmit_30d")
    html <- paste(as.character(output$about$html), collapse = "")
    expect_match(html, "30 days after discharge")
    expect_match(html, "Only readmissions to CHS hospitals")
  })
})

test_that("the covariate screen offers library variables and greys out ones measured after time zero", {
  o <- covariate_options(lib_load(), t1_study())
  expect_true(all(PE_SUGGESTED_COVARIATES %in% o$id[o$allowed]))
  expect_false(o$allowed[o$id == "los"])
  expect_match(o$reason[o$id == "los"], "after")
  expect_false(o$allowed[o$id == "admission_year"]) # it's the exposure
  pe_test_server(mod_covariates_server, args = list(state = app_state_for(t1_study())), {
    session$setInputs(cov_General = c("age", "sex"))
    expect_true(all(c("age", "sex") %in% unlist(state$study$covariates)))
  })
})

test_that("the Table 1 description of the Elixhauser conditions can be switched off and on", {
  pe_test_server(mod_covariates_server, args = list(state = app_state_for(app_new_study())), {
    session$setInputs(describe_elix = FALSE)
    expect_length(state$study$describe, 0L)
    session$setInputs(describe_elix = TRUE)
    expect_length(state$study$describe, 38L)
  })
})

test_that("the suggested covariates survive app start while screen 6 is hidden (review finding 1)", {
  pe_test_server(mod_covariates_server, args = list(state = app_state_for(app_new_study())), {
    session$flushReact()
    expect_equal(as.character(unlist(state$study$covariates)), PE_SUGGESTED_COVARIATES)
    # once a group has reported, unticking all of it still removes the group
    session$setInputs(cov_General = c("age", "sex"))
    session$setInputs(cov_General = NULL)
    expect_false(any(c("age", "sex") %in% unlist(state$study$covariates)))
  })
})

test_that("ticking a covariate keeps the groups drawn, so open panels stay open (Steve, 2026-12-21)", {
  pe_test_server(mod_covariates_server, args = list(state = app_state_for(t1_study())), {
    session$flushReact()
    before <- output$groups$html
    session$setInputs(cov_General = c("age", "sex"))
    session$flushReact()
    expect_identical(output$groups$html, before)
    expect_true(all(c("age", "sex") %in% unlist(state$study$covariates)))
  })
})
