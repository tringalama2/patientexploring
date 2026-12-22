# Screens 1 to 3: question, eligibility with live count, time zero (M4 task 4).

app_test_state <- function(study = study_new()) {
  shiny::reactiveValues(data_dir = pe_test_dir(), summary = list(patients = 1), con = pe_test_con(),
    study = study, count = NULL, results = NULL, notes = character(0), study_rev = 0L)
}

test_that("the question screen offers both pathways and keeps the title", {
  html <- as.character(mod_question_ui("q"))
  expect_no_match(html, "Coming in the next version")
  expect_match(html, 'value="tte"')
  pe_test_server(mod_question_server, args = list(state = app_test_state()), {
    session$setInputs(pathway = "tte")
    expect_equal(state$study$pathway, "tte")
    session$setInputs(title = "PE trends")
    expect_equal(state$study$title, "PE trends")
  })
})

test_that("choosing the PE set gives the same live count as the engine, and principal-only is no larger", {
  want <- count_units(pe_test_con(), t1_study(), lib_load())
  st <- t1_study()
  st$eligibility$index_codeset <- NULL
  pe_test_server(mod_eligibility_server, args = list(state = app_test_state(st)), {
    session$setInputs(index_set = "pe_i26_v1")
    session$elapse(700)
    expect_equal(state$count[["units"]], want[["units"]])
    expect_equal(state$count[["patients"]], want[["patients"]])
    poa <- state$count[["units"]]
    session$setInputs(dx_position = "principal")
    session$elapse(700)
    expect_lte(state$count[["units"]], poa)
    session$setInputs(age_min = 120)
    session$elapse(700)
    expect_match(count_message(), "Ages must be")
  })
})

test_that("the live count works before an exposure or outcome is chosen", {
  st <- study_new()
  st$eligibility$index_codeset <- "pe_i26_v1"
  n <- count_units(pe_test_con(), .count_study(st), lib_load())
  expect_gt(n[["units"]], 0)
})

test_that("the time-zero picture builds for every outcome without warnings", {
  lib <- lib_load()
  outs <- lib_choices(lib, "outcome")$id
  for (o in c(NA, outs)) {
    st <- t1_study()
    st$outcome$variable <- if (is.na(o)) NULL else o
    p <- timeline_plot(st, lib)
    expect_s3_class(p, "ggplot")
    expect_no_warning(ggplot2::ggplot_build(p))
  }
})

test_that("screen 2 shows the study's actual enrollment window for the chosen outcome", {
  lib <- lib_load()
  s <- t1_study("death_90d")
  txt <- enrollment_window_text(s, lib)
  expect_match(txt, "June 1, 2020 to March 2, 2025")
  expect_match(txt, "90-day")
  expect_match(enrollment_window_text(t1_study("inhospital_death"), lib), "June 1, 2020 to May 31, 2025")
  s$outcome$variable <- NULL
  expect_match(enrollment_window_text(s, lib), "outcome you choose")
})

test_that("the exposure and covariate screens explain why there is no season, month or weekday", {
  expect_match(as.character(mod_covariates_ui("c")), "season")
  pe_test_server(mod_exposure_server, args = list(state = app_test_state(t1_study())), {
    expect_match(paste(as.character(output$body$html), collapse = ""), "season")
  })
})

test_that("picking an exclusion doesn't refresh the exclusion dropdown, which closed it (Steve, 2026-12-21)", {
  n <- 0L
  testthat::local_mocked_bindings(updateSelectizeInput = function(...) n <<- n + 1L, .package = "shiny")
  pe_test_server(mod_eligibility_server, args = list(state = app_test_state(t1_study())), {
    session$flushReact()
    start <- n
    session$setInputs(exclusions = "covid19_v1")
    session$flushReact()
    expect_equal(unlist(state$study$eligibility$exclusions), "covid19_v1")
    expect_equal(n, start)
  })
})
