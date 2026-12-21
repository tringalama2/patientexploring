# Pathway B on the screens (plan M5 task 5).

tte_state <- function(study, results = NULL, con = NULL) {
  shiny::reactiveValues(data_dir = pe_test_dir(), summary = list(patients = 1), con = con,
    study = study, count = NULL, results = results, notes = character(0), study_rev = 0L)
}

test_that("switching an association study to a treatment decision clears what doesn't fit, with notes", {
  s <- t1_study("los")
  s$unit <- "all_admissions"
  s$exposure$variable <- "cirrhosis"
  s$pathway <- "tte"
  r <- study_reconcile(s, lib_load())
  expect_null(r$study$exposure$variable)
  expect_equal(r$study$unit, "index_admission")
  expect_null(r$study$outcome$variable)
  expect_equal(r$study$strategies$grace_days, PE_GRACE_DAYS)
  notes <- paste(r$notes, collapse = " ")
  expect_match(notes, "Cirrhosis")
  expect_match(notes, "first qualifying admission")
  expect_match(notes, "Length of stay")
})

test_that("switching back to an association clears the treatment, with a note", {
  r <- study_reconcile(within_study(t5_study(), pathway = "association"), lib_load())
  expect_null(r$study$strategies)
  expect_null(r$study$analysis)
  expect_match(paste(r$notes, collapse = " "), "treatment")
})

test_that("screen 1 offers pathway B and switching clears old results", {
  pe_test_server(mod_question_server, args = list(state = tte_state(t1_study(), results = list(x = 1))), {
    session$setInputs(pathway = "tte")
    expect_equal(state$study$pathway, "tte")
    expect_null(state$results)
    expect_equal(state$study$strategies$control, "none")
  })
})

test_that("screen 4 in pathway B picks the treatment, grace period and washout, and refuses a bad grace", {
  s <- t5_study(); s$strategies$treat <- NULL
  pe_test_server(mod_exposure_server, args = list(state = tte_state(s)), {
    session$setInputs(treat = "tavr_cpt_v1", grace = 3, new_user = 180)
    expect_equal(state$study$strategies$treat, "tavr_cpt_v1")
    expect_equal(state$study$strategies$grace_days, 3L)
    expect_equal(state$study$strategies$new_user_days, 180L)
    session$setInputs(grace = 40)
    expect_equal(state$study$strategies$grace_days, 3L)
    expect_match(strategy_msg(), "grace")
  })
})

test_that("pathway B offers yes/no outcomes only", {
  ch <- outcome_choices(lib_load(), t5_study())
  expect_false("los" %in% ch$id)
  expect_true(all(c("death_90d", "inhospital_death") %in% ch$id))
  expect_true("los" %in% outcome_choices(lib_load(), t1_study())$id)
})

test_that("the step list needs a treatment, not an exposure, in pathway B", {
  st <- list(loaded = TRUE, has_results = FALSE)
  s <- t5_study()
  expect_true(app_step_ready("outcome", s, st))
  s$strategies$treat <- NULL
  expect_match(app_step_ready("outcome", s, st), "treatment")
})

test_that("the results screen shows the risks, balance and protocol for a T5 run", {
  pe_test_server(mod_results_server, args = list(state = tte_state(t5_study(), results = t5_results())), {
    html <- paste(as.character(output$effect$html), collapse = "")
    expect_match(html, "Risk difference")
    expect_match(paste(as.character(output$protocol$html), collapse = ""), "Causal contrast")
    expect_match(paste(as.character(output$balance$html), collapse = ""), "after weighting")
  })
})

test_that("the live count works in pathway B before and after the treatment is chosen", {
  con <- pe_t5_con()
  s <- t5_study(); s$strategies$treat <- NULL; s$outcome$variable <- NULL
  before <- NULL
  pe_test_server(mod_eligibility_server, args = list(state = tte_state(s, con = con)), {
    session$flushReact()
    expect_null(count_message())
    before <<- state$count
    expect_gt(before[["units"]], 0)
  })
  s$strategies$treat <- "tavr_cpt_v1"
  pe_test_server(mod_eligibility_server, args = list(state = tte_state(s, con = con)), {
    session$flushReact()
    expect_null(count_message())
    # new users only once a treatment is chosen, so never more than before
    expect_lte(state$count[["units"]], before[["units"]])
  })
})

test_that("screen 4 lists medication strategies before procedure strategies (plan M5b task 6)", {
  ch <- strategy_choices(t5_study())
  cs <- lib_codesets()
  kinds <- cs$kind[match(ch, cs$id)]
  expect_equal(kinds[1], "medication")
  expect_true(all(diff(kinds != "medication") >= 0))
  expect_true(all(c("glucocorticoid_systemic_v1", "tavr_cpt_v1") %in% ch))
})
