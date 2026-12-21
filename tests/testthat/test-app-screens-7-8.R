# Screens 7 and 8: check and run, results and export (M4 task 6).

app_state_run <- function(study) {
  shiny::reactiveValues(data_dir = pe_test_dir(), summary = list(patients = 1), con = pe_test_con(),
    study = study, count = NULL, results = NULL, notes = character(0), study_rev = 0L)
}

test_that("running T1 fills the results and shows the feasibility checks", {
  pe_test_server(mod_analysis_server, args = list(state = app_state_run(t1_study())), {
    expect_equal(problems(), character(0))
    session$setInputs(run = 1)
    expect_s3_class(state$results, "pe_results")
    html <- paste(as.character(output$feasibility$html), collapse = "")
    expect_match(html, "outcome")
  })
})

test_that("an invalid study can't be run and says why", {
  s <- t1_study()
  s$outcome["variable"] <- list(NULL)
  pe_test_server(mod_analysis_server, args = list(state = app_state_run(s)), {
    expect_match(paste(problems(), collapse = " "), "outcome")
    session$setInputs(run = 1)
    expect_null(state$results)
  })
})

test_that("a hard feasibility failure keeps the regression off the results screen", {
  s <- t1_study()
  s$eligibility$age_min <- 18L
  s$eligibility$age_max <- 19L
  r <- pe_run_study(pe_test_con(), s, lib_load())
  expect_false(pe_feasible(r$feasibility))
  pe_test_server(mod_results_server, args = list(state = { st <- app_state_run(s); st$results <- r; st }), {
    html <- paste(as.character(output$regression$html), collapse = "")
    expect_match(html, "feasibility check failed")
  })
})

test_that("export writes the bundle, suppressed by default and with the warning when exact", {
  r <- pe_run_study(pe_test_con(), t1_study(), lib_load())
  out <- withr::local_tempdir()
  pe_test_server(mod_results_server, args = list(state = { st <- app_state_run(t1_study()); st$results <- r; st }), {
    export_dir(file.path(out, "a"))
    session$setInputs(exact = FALSE, export = 1)
    expect_true(file.exists(file.path(out, "a", "results.docx")))
    expect_false(any(grepl("exact counts", readLines(file.path(out, "a", "table1.csv")), ignore.case = TRUE)))
    export_dir(file.path(out, "b"))
    session$setInputs(exact = TRUE, export = 2)
    expect_match(readLines(file.path(out, "b", "table1.csv"))[1], "exact counts", ignore.case = TRUE)
  })
})

test_that("the default export folder sits inside the data folder's app folder", {
  d <- export_default_dir(pe_test_dir(), "Trends in PE: 2020/2025")
  expect_true(startsWith(d, file.path(pe_paths(pe_test_dir())$app_dir, "exports")))
  expect_false(grepl("[:/]2025", basename(d)))
})

test_that("Run says why it can't run when no data is loaded (review finding 4)", {
  st <- app_state_run(t1_study())
  st$con <- NULL
  pe_test_server(mod_analysis_server, args = list(state = st), {
    session$setInputs(run = 1)
    expect_null(state$results)
    expect_match(run_msg(), "Load")
  })
})
