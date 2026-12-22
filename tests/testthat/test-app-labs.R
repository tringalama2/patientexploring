# Lab, readmission and combined definitions on the screens (plan M8 part 2).

lab_app_con <- function(env = parent.frame()) {
  con <- mem_con(env)
  setup(con, lapply(1:30, function(i) pe_adm(paste0("E", i), paste0("P", i), "2022-01-10", encounterdischargedate = as.Date("2022-01-20"))))
  one <- function(i, name, loinc, unit, v) data.frame(patient_id = paste0("P", i), lab_collection_date = as.Date("2022-01-10"), lab_collection_time = "08:00",
    lab_common_name = name, lab_name = name, lab_unit = unit, lab_value = as.character(v), loinc_code = loinc)
  DBI::dbWriteTable(con, "std_lab", rbind(one(1:20, "Ferritin", "2276-4", "ng/mL", rep(c(50, 500), 10)), one(21:22, "Ferritin", "2276-4", "ug/L", 50),
    one(1:25, "Transferrin saturation", "2502-3", "%", 10), one(1:12, "Ferritin", "2276-4", "ug/L", 50)))
  con
}
lab_app_state <- function(study, con) shiny::reactiveValues(data_dir = pe_test_dir(), summary = list(patients = 1), con = con,
  study = study, count = NULL, results = list(x = 1), notes = character(0), study_rev = 0L)
pick_lab <- function(session, q, key) {
  session$setInputs(what = "lab", lq = q)
  session$elapse(400)
  session$setInputs(ltick = key, ladd = as.integer(Sys.time()) + stats::runif(1))
}

test_that("labs saved for later, then combined, decide who is in the study", {
  con <- lab_app_con()
  s <- t1_study(); s$covariates <- list("age"); s$describe <- list()
  pe_test_server(mod_builder_server, args = list(state = lab_app_state(s, con), role = "eligibility"), {
    pick_lab(session, "ferritin", "loinc|2276-4")
    expect_match(output$lunit_ui$html, "ug/L")
    session$setInputs(lop = "below", title = "Low ferritin", save = 1)
    expect_match(msg(), "Enter the number")
    session$setInputs(lval = 100, preview = 1)
    expect_match(shown()$lines, "14 results are in another unit", all = FALSE)
    expect_match(shown()$lines, "10 of 30 patients are", all = FALSE)
    expect_match(shown()$lines, "10 it is not known or not measured", all = FALSE)
    session$setInputs(keep = TRUE, save = 2)
    expect_match(msg(), "Nothing uses it yet")
    expect_length(state$study$eligibility$require_vars, 0L)
    expect_equal(nrow(labs$picked()), 0L)
    pick_lab(session, "2502", "loinc|2502-3")
    session$setInputs(lval = 20, title = "Low TSAT", keep = FALSE, save = 3)
    expect_equal(unlist(state$study$eligibility$require_vars), "custom_var_2")
    session$setInputs(what = "combine", when = "any", parts = c("custom_var_1", "custom_var_2"), title = "Iron deficiency", save = 4)
    # the combination takes the place of its part
    expect_equal(unlist(state$study$eligibility$require_vars), "custom_var_3")
    expect_true(study_validate(state$study, lib_load())$ok)
    expect_equal(count_units(con, state$study)[["units"]], 25)
    session$setInputs(pick = "custom_var_1", delete = 1)
    expect_match(msg(), "part of \u201cIron deficiency\u201d")
    # not offered as a part of itself
    session$setInputs(pick = "custom_var_3", edit = 1)
    expect_false("custom_var_3" %in% part_choices())
  })
})

test_that("a change from baseline is kept when a lab outcome is edited", {
  con <- lab_app_con()
  pe_test_server(mod_builder_server, args = list(state = lab_app_state(t1_study(), con), role = "outcome"), {
    pick_lab(session, "ferritin", "loinc|2276-4")
    session$setInputs(when = "within", from_day = 1, days = 7, ltype = "change", ldir = "rise", lmeas = "ratio", lamt = 1.5, lstat = "highest",
      title = "Ferritin rise", save = 1)
    v <- state$study$custom_variables[[1]]
    expect_equal(v$rule, list(type = "change", op = "rise", measure = "ratio", value = 1.5, stat = "highest"))
    expect_equal(state$study$outcome$variable, "custom_var_1")
    expect_match(cv_sentence(v, state$study), "the highest result from day 1 to day 7 after admission was at least 1.5 times the baseline result: Ferritin \\(LOINC 2276-4\\), in ng/mL")
    session$setInputs(pick = "custom_var_1", edit = 1)
    expect_equal(labs$rows()$value, c("2276-4", "ng/mL"))
  })
})

test_that("a readmission for a cause is built from codes and days; discharge studies refuse admission outcomes", {
  con <- lab_app_con()
  s <- t5_study(); s$time_zero$anchor <- "discharge_date"
  pe_test_server(mod_builder_server, args = list(state = lab_app_state(s, con), role = "outcome"), {
    session$setInputs(what = "dx", q = "I50"); session$elapse(400)
    session$setInputs(tick = "I50", add = 1, title = "HF", save = 1)
    expect_match(msg(), "study starts at discharge")
    session$setInputs(what = "readmit", when = "after_discharge", days = 90, save = 2)
    expect_equal(state$study$custom_variables[[1]]$days, 90L)
    expect_match(cv_sentence(state$study$custom_variables[[1]], state$study), "within 90 days of discharge whose principal diagnosis")
  })
})

test_that("screen 2 moves a definition between keep and leave out", {
  con <- lab_app_con()
  s <- lab_elig <- study_add_custom_labset(t1_study(), "F", data.frame(field = c("loinc", "unit"), value = c("2276-4", "ng/mL"), label = c("Ferritin", "")))
  s <- study_add_custom_variable(s, list(title = "Low ferritin", what = "lab", when = "baseline", set = "custom_1", rule = list(type = "cutoff", op = "below", value = 100)))
  s$eligibility$require_vars <- list("custom_var_1")
  pe_test_server(mod_eligibility_server, args = list(state = lab_app_state(s, con)), {
    session$elapse(600)
    expect_equal(state$count[["units"]], 10)
    expect_match(output$defs_ui$html, "Low ferritin")
    session$setInputs(require_vars = character(0), exclude_vars = "custom_var_1")
    session$elapse(600)
    expect_equal(state$count[["units"]], 10)
    expect_length(state$study$eligibility$require_vars, 0L)
    expect_null(state$results)
  })
})

test_that("the keep and leave-out boxes always show what the study uses (review, finding 8)", {
  con <- lab_app_con()
  s <- study_add_custom_labset(t1_study(), "F", data.frame(field = c("loinc", "unit"), value = c("2276-4", "ng/mL"), label = c("Ferritin", "")))
  s <- study_add_custom_variable(s, list(title = "Low ferritin", what = "lab", when = "baseline", set = "custom_1", rule = list(type = "cutoff", op = "below", value = 100)))
  s$eligibility$require_vars <- list("custom_var_1")
  pe_test_server(mod_eligibility_server, args = list(state = lab_app_state(s, con)), {
    session$setInputs(require_vars = "custom_var_1", exclude_vars = character(0))
    before <- output$defs_ui$html
    session$setInputs(require_vars = character(0))
    expect_length(state$study$eligibility$require_vars, 0L)
    expect_identical(output$defs_ui$html, before) # a pick here doesn't close the box
    state$study <- s; state$study_rev <- state$study_rev + 1L # the same file again
    session$flushReact()
    expect_false(identical(output$defs_ui$html, before))
    expect_match(output$defs_ui$html, "value=\"custom_var_1\" selected")
  })
})

test_that("a change elsewhere in the study leaves a half-built definition alone (review, finding 11)", {
  con <- lab_app_con()
  pe_test_server(mod_builder_server, args = list(state = lab_app_state(t1_study(), con), role = "outcome"), {
    session$setInputs(what = "lab", when = "within", from_day = 2, days = 30)
    html <- output$days_ui$html
    session$setInputs(days = 90)
    s <- state$study; s$covariates <- list("age"); state$study <- s
    session$flushReact()
    expect_identical(output$days_ui$html, html) # not redrawn, so the 90 stays
    session$setInputs(when = "stay_after"); session$setInputs(when = "within")
    expect_match(output$days_ui$html, "value=\"90\"")
  })
  s <- t1_study()
  for (v in c(50, 100, 200)) s <- study_with_definition(s, list(role = "covariate", keep_only = TRUE, title = paste("F", v), what = "lab", when = "baseline",
    rows = data.frame(field = c("loinc", "unit"), value = c("2276-4", "ng/mL"), label = c("Ferritin", "")), rule = list(type = "cutoff", op = "below", value = v)))
  pe_test_server(mod_builder_server, args = list(state = lab_app_state(s, con), role = "covariate"), {
    session$setInputs(what = "combine", when = "any")
    html <- output$parts_ui$html
    session$setInputs(parts = c("custom_var_1", "custom_var_2"))
    s2 <- state$study; s2$covariates <- list("age"); state$study <- s2
    session$flushReact()
    expect_identical(output$parts_ui$html, html)
    state$study <- study_drop_definition(state$study, "custom_var_3", "covariate")
    session$flushReact()
    expect_equal(lengths(regmatches(output$parts_ui$html, gregexpr("checked=\"checked\"", output$parts_ui$html))), 2L)
  })
})

test_that("every definition is asked for as what, when and rule, and labs can be browsed without typing", {
  for (role in c("treat", "covariate", "outcome", "eligibility")) {
    h <- as.character(mod_builder_ui("b", role))
    at <- vapply(c("1. What", "2. When", "3. Rule", "Name"), function(x) regexpr(x, h, fixed = TRUE)[[1]], 1)
    expect_true(all(at > 0) && !is.unsorted(at), label = role)
  }
  con <- lab_app_con()
  pe_test_server(mod_builder_server, args = list(state = lab_app_state(t1_study(), con), role = "outcome"), {
    session$setInputs(what = "lab", lq = "")
    session$elapse(400)
    expect_match(output$lhits$html, "Transferrin saturation (LOINC 2502-3), %: 25 patients", fixed = TRUE)
    expect_null(output$rule_ui)
    session$setInputs(what = "combine")
    expect_match(output$when_ui$html, "keeps the time")
    expect_match(output$rule_ui$html, "A patient has it with")
    session$setInputs(what = "dx")
    expect_match(output$rule_ui$html, "Any code in your list")
  })
})

test_that("a group chosen in one download doesn't hide the labs of the next, and the unit chosen stays (review)", {
  con <- lab_app_con()
  DBI::dbExecute(con, "alter table std_lab add column loinc_level_1 varchar")
  DBI::dbExecute(con, "update std_lab set loinc_level_1 = case when loinc_code = '2276-4' then 'Chem' else 'Iron' end")
  st <- lab_app_state(t1_study(), con)
  pe_test_server(mod_builder_server, args = list(state = st, role = "covariate"), {
    session$setInputs(what = "lab", lq = "", lbrowse = "IRON")
    session$elapse(400)
    expect_equal(labs$hits()$value, "2502-3")
    session$setInputs(lbrowse = "")
    pick_lab(session, "ferritin", "loinc|2276-4")
    session$setInputs(lunit = "ug/L")
    pick_lab(session, "2502", "loinc|2502-3")
    expect_match(output$lunit_ui$html, '<option value="ug/L" selected', fixed = TRUE)
    session$setInputs(lbrowse = "IRON", lq = "")
    session$elapse(400)
    state$con <- lab_app_con()
    session$flushReact()
    expect_setequal(labs$hits()$value, c("2276-4", "2502-3"))
  })
})

test_that("the preview counts a change that came before counting starts apart from what isn't known (review)", {
  con <- lab_app_con()
  one <- function(i, day, v) data.frame(patient_id = paste0("P", i), lab_collection_date = as.Date("2022-01-10") + day, lab_collection_time = "08:00",
    lab_common_name = "Creatinine", lab_name = "Creatinine", lab_unit = "mg/dL", lab_value = as.character(v), loinc_code = "2160-0")
  DBI::dbWriteTable(con, "std_lab", rbind(one(1:30, 0, 1), one(1:12, 1, 2), one(1:28, 4, 2)), overwrite = TRUE)
  d <- list(role = "outcome", title = "Rise", what = "lab", when = "within", from_day = 3L, days = 7L,
    rows = data.frame(field = c("loinc", "unit"), value = c("2160-0", "mg/dL"), label = c("Creatinine", "")),
    rule = list(type = "change", op = "rise", measure = "ratio", value = 1.5, stat = "highest"))
  l <- builder_preview(con, t1_study(), d, lib_load())$lines
  expect_match(l, "16 of 30 patients are", all = FALSE)
  expect_match(l, "12 already had it before counting starts", all = FALSE)
  expect_match(l, "For 2 it is not known", all = FALSE)
})
