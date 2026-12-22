# The builder on the screens (plan M8 task 5).

app_state_b <- function(study, con = pe_test_con()) {
  shiny::reactiveValues(data_dir = pe_test_dir(), summary = list(patients = 1), con = con,
    study = study, count = NULL, results = list(x = 1), notes = character(0), study_rev = 0L)
}
.steroid <- function(role, ...) c(list(role = role, title = "My steroids", what = "med",
  rows = data.frame(field = "pharm_class", value = "GLUCOCORTICOIDS", match = "exact", include = TRUE)), list(...))

test_that("a diagnosis covariate built on screen 6 joins the model; delete takes it out", {
  s <- t1_study()
  s$covariates <- list("age")
  pe_test_server(mod_builder_server, args = list(state = app_state_b(s), role = "covariate"), {
    session$setInputs(what = "dx", q = "E11")
    session$elapse(400)
    session$setInputs(tick = "E11", add = 1, title = "")
    session$setInputs(save = 1)
    expect_match(msg(), "Give it a name")
    session$setInputs(title = "Type 2 diabetes (mine)", save = 2)
    expect_equal(unlist(state$study$covariates), c("age", "custom_var_1"))
    expect_null(state$results)
    expect_true(study_validate(state$study, lib_load())$ok)
    session$setInputs(pick = "custom_var_1", edit = 1)
    expect_equal(codes$picked()$code, "E11")
    expect_equal(editing(), "custom_var_1")
    session$setInputs(title = "Diabetes, renamed", save = 3)
    expect_length(state$study$custom_variables, 1L)
    expect_equal(state$study$custom_variables[[1]]$title, "Diabetes, renamed")
    session$setInputs(pick = "custom_var_1", delete = 1)
    expect_equal(unlist(state$study$covariates), "age")
    expect_null(state$study$custom_codesets)
  })
})

test_that("a treatment built on screen 4 becomes the intervention, and appears in the menu", {
  s <- t5_study()
  s$strategies$treat <- NULL
  pe_test_server(mod_builder_server, args = list(state = app_state_b(s), role = "treat"), {
    session$setInputs(mq = "glucocort")
    session$elapse(400)
    expect_true("GLUCOCORTICOIDS" %in% meds$hits()$value)
    session$setInputs(mtick = "pharm_class|GLUCOCORTICOIDS", madd = 1, title = "My steroids")
    session$setInputs(mq = "PREDNISO")
    session$elapse(400)
    session$setInputs(mtick = "drug|PREDNISONE", mexcl = 1)
    expect_equal(meds$picked()$include, c(TRUE, FALSE))
    session$setInputs(mroutes = "ORAL", save = 1)
    expect_equal(state$study$strategies$treat, "custom_1")
    expect_equal(study_custom_codesets(state$study)$custom_1$field, c("pharm_class", "drug", "route"))
    expect_true("custom_1" %in% strategy_choices(state$study))
  })
})

test_that("the medication outcome starts after the grace period, and the days are kept on edit", {
  s <- t5_study()
  pe_test_server(mod_builder_server, args = list(state = app_state_b(s), role = "outcome"), {
    session$setInputs(what = "med", when = "within", mtyped = "furosemide", maddtyped = 1, title = "Started a diuretic", from_day = 5, days = 20)
    session$setInputs(save = 1)
    v <- state$study$custom_variables[[1]]
    expect_equal(c(v$from_day, v$days), c(5L, 20L))
    expect_equal(state$study$outcome$variable, "custom_var_1")
    expect_match(cv_sentence(v, state$study), "from day 5 to day 20 after admission: drugs starting with")
  })
})

test_that("only choices that fit the role are offered", {
  pe_test_server(mod_builder_server, args = list(state = app_state_b(t1_study()), role = "covariate"), {
    session$setInputs(what = "med")
    h <- as.character(output$when_ui$html)
    expect_match(h, "Taking it at admission")
    expect_no_match(h, "during the stay")
  })
})

test_that("no preview shows an outcome by group (design rule 7)", {
  con <- pe_test_con()
  p <- builder_preview(con, t1_study(), .steroid("outcome", when = "stay_after", from_day = 1L))
  expect_named(p, c("lines", "drugs"))
  expect_length(grep("In your study", p$lines), 1L)
  expect_named(p$drugs, c("drug", "patients"))
  p <- builder_preview(con, t5_study(), .steroid("treat"))
  expect_match(p$lines, "in the intervention group", all = FALSE)
  expect_false(any(grepl("death|died|outcome", p$lines, ignore.case = TRUE)))
  p <- builder_preview(con, t1_study(), .steroid("covariate", when = "active_t0"))
  expect_match(p$lines, "are \u201cyes\u201d", all = FALSE)
})

test_that("editing a definition keeps its uses", {
  s <- study_with_definition(t1_study(), .steroid("covariate", when = "baseline"))
  d <- study_definition(s, "custom_var_1", "covariate")
  expect_equal(d$rows$value, "GLUCOCORTICOIDS")
  d$when <- "active_t0"
  s2 <- study_with_definition(s, d)
  expect_length(s2$custom_variables, 1L)
  expect_length(s2$custom_codesets, 1L)
  expect_equal(s2$custom_variables[[1]]$when, "active_t0")
  expect_identical(s2$covariates, s$covariates)
})

test_that("editing shows the saved days again, even when the boxes are already on screen", {
  s <- study_with_definition(t1_study(), .steroid("outcome", when = "stay_after", from_day = 5L))
  pe_test_server(mod_builder_server, args = list(state = app_state_b(s), role = "outcome"), {
    session$setInputs(what = "med", when = "stay_after", from_day = 1)
    expect_match(as.character(output$days_ui$html), "value=\"1\"")
    session$setInputs(pick = "custom_var_1", edit = 1)
    expect_match(as.character(output$days_ui$html), "value=\"5\"")
  })
})

test_that("a definition deleted on another screen while open here doesn't end the session", {
  s <- study_with_definition(t1_study(), .steroid("covariate", when = "baseline"))
  pe_test_server(mod_builder_server, args = list(state = app_state_b(s), role = "covariate"), {
    session$setInputs(what = "med", pick = "custom_var_1", edit = 1)
    state$study <- study_drop_definition(state$study, "custom_var_1", "covariate")
    session$flushReact()
    expect_null(editing())
  })
  d <- study_definition(s, "custom_var_1", "covariate")
  gone <- study_drop_definition(s, "custom_var_1", "covariate")
  expect_length(study_with_definition(gone, d)$custom_variables, 1L)
})

test_that("local routes start unticked, and leaving none ticked is refused", {
  con <- mem_con()
  DBI::dbWriteTable(con, "std_medication_orders", data.frame(patient_id = c("a", "b", "c", "d"), medication_generic_name = "hydrocortisone",
    medication_name = NA_character_, medication_therapeutic_class = "X", medication_pharmaceutical_class = "Y",
    medication_pharmaceutical_subclass = NA_character_, medication_route = c("Oral", "Intravenous", "Topical", "Injection")))
  pe_test_server(mod_builder_server, args = list(state = app_state_b(t1_study(), con), role = "covariate"), {
    session$setInputs(what = "med", mtyped = "hydrocort", maddtyped = 1, title = "Steroids")
    r <- meds$rows()
    expect_equal(r[r$field == "route", c("value", "include")], data.frame(value = "TOPICAL", include = FALSE), ignore_attr = TRUE)
    session$setInputs(mroutes = c("ORAL"))
    expect_equal(meds$rows()$value, c("HYDROCORT", "ORAL"))
    session$setInputs(mroutes = NULL)
    session$setInputs(save = 1)
    expect_match(msg(), "at least one route")
  })
})

test_that("the treatment menus refresh only when a definition changes, not on every choice", {
  s <- t5_study()
  sent <- 0L
  local_mocked_bindings(updateSelectInput = function(...) sent <<- sent + 1L, .package = "shiny")
  pe_test_server(mod_exposure_server, args = list(state = app_state_b(s)), {
    session$setInputs(treat = "glucocorticoid_systemic_v1", control = "none", grace = 2, new_user = 365)
    session$setInputs(treat = "")
    expect_equal(sent, 0L)
    state$study <- study_with_definition(state$study, .steroid("treat"))
    session$flushReact()
    expect_gt(sent, 0L)
  })
})
