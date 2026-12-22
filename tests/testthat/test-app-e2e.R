# End to end through the real app (plan M4 task 7): T1 through every screen
# on tiny synthetic data, then export. Linux CI only: it needs headless Chrome.
# Also the PHI checks of dev spec 9 on what the run leaves behind.

# Starts the app on data folder d with a throwaway config folder and home.
.e2e_start <- function(d, env = parent.frame()) {
  cfg <- withr::local_tempdir(.local_envir = env)
  home <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(PE_START_DIR = d, PE_APP_ROOT = pe_repo_root(), PE_CONFIG_DIR = cfg, HOME = home, .local_envir = env)
  app <- shinytest2::AppDriver$new(file.path(pe_repo_root(), "inst", "app"),
    name = "e2e", load_timeout = 90 * 1000, timeout = 60 * 1000)
  withr::defer(app$stop(), envir = env)
  # Slow CI runners need longer than the 30 s default once the adjusted model
  # renders; on failure print the app's own log (synthetic data only).
  nxt <- function() {
    app$click("next_step")
    tryCatch(app$wait_for_idle(timeout = 120 * 1000), error = function(e) {
      print(app$get_logs())
      stop(e)
    })
  }
  list(app = app, nxt = nxt, cfg = cfg, home = home)
}

# PHI (dev spec 9): no patient ID in logs or exports, no files outside the
# data folder, the config folder and the fake home's browser/R caches.
.e2e_phi_check <- function(d, out, e) {
  ids <- DBI::dbGetQuery(pe_build_db(d), "select distinct patient_id from std_patients")$patient_id
  pe_close(pe_paths(d)$db)
  docx <- withr::local_tempdir()
  utils::unzip(file.path(out, "results.docx"), exdir = docx)
  texts <- c(list.files(file.path(d, ".patientexploring", "logs"), full.names = TRUE),
    list.files(out, full.names = TRUE), list.files(docx, recursive = TRUE, full.names = TRUE, pattern = "[.]xml$"))
  texts <- texts[!grepl("[.](docx|png)$", texts)]
  body <- paste(unlist(lapply(texts, readLines, warn = FALSE)), collapse = "\n")
  testthat::expect_equal(.ids_in_text(ids, body), character(0))
  stray <- list.files(e$home, recursive = TRUE, all.files = TRUE)
  stray <- stray[!grepl("^\\.(cache|config/chromium|config/google-chrome-for-testing|local/share|pki)", stray)]
  testthat::expect_equal(stray, character(0))
  testthat::expect_equal(list.files(e$cfg), "recent.json")
}

# Every patient ID found anywhere in text, in one pass: IDs are alphanumeric,
# so any occurrence sits inside an alphanumeric token, and every window of an
# ID's length in every token is looked up at once (one grepl per ID took
# minutes on the 30,000-patient T5 data).
.ids_in_text <- function(ids, text) {
  stopifnot(all(grepl("^[A-Za-z0-9]+$", ids)))
  tok <- unique(regmatches(text, gregexpr("[A-Za-z0-9]+", text, perl = TRUE, useBytes = TRUE))[[1]])
  win <- unlist(lapply(unique(nchar(ids)), function(L) {
    t <- tok[nchar(tok) >= L]
    unlist(lapply(t, function(x) substring(x, seq_len(nchar(x) - L + 1L), seq_len(nchar(x) - L + 1L) + L - 1L)))
  }))
  intersect(ids, as.character(win))
}

.e2e_skip <- function() {
  testthat::skip_on_cran()
  testthat::skip_on_os(c("windows", "mac"))
  testthat::skip_if_not_installed("shinytest2")
  testthat::skip_if(is.null(chromote::find_chrome()), "no Chrome available")
}

test_that("a resident can run T1 through all nine screens and export, leaving no patient IDs behind", {
  .e2e_skip()

  d <- file.path(tempdir(), "pe e2e \u00e9")
  unlink(d, recursive = TRUE)
  dir.create(d)
  synth_generate(d, n_patients = 2000, seed = 42, profile = "light")
  e <- .e2e_start(d)
  app <- e$app
  nxt <- e$nxt

  app$click("step_load-load")
  app$wait_for_js("document.querySelector('#n_patients') !== null", timeout = 180 * 1000)
  nxt() # question
  app$set_inputs(`step_question-title` = "E2E PE trends")
  nxt() # eligibility
  app$set_inputs(`step_eligibility-index_set` = "pe_i26_v1")
  app$wait_for_js("document.querySelector('#live_count') !== null", timeout = 60 * 1000)
  nxt() # time zero
  nxt() # exposure
  app$set_inputs(`step_exposure-exposure` = "admission_year")
  nxt() # outcome
  app$set_inputs(`step_outcome-outcome` = "inhospital_death")
  nxt() # covariates
  nxt() # analysis
  app$click("step_analysis-run")
  app$wait_for_js("document.querySelector('#step_analysis-feasibility table') !== null", timeout = 120 * 1000)
  nxt() # results: Figure 1 (flow) opens first, as in a paper; open Table 1
  app$wait_for_js("Array.from(document.querySelectorAll('a.nav-link')).some(a => a.textContent.startsWith('Table 1'))", timeout = 60 * 1000)
  app$run_js("Array.from(document.querySelectorAll('a.nav-link')).find(a => a.textContent.startsWith('Table 1')).click()")
  app$wait_for_js("document.querySelector('#step_results-table1 table') !== null", timeout = 60 * 1000)
  app$click("step_results-export")
  app$wait_for_js("document.querySelector('#step_results-export_msg .alert-success') !== null", timeout = 120 * 1000)

  out <- list.dirs(file.path(d, ".patientexploring", "exports"), recursive = FALSE)
  expect_length(out, 1L)
  expect_true(all(c("results.docx", "table1.csv", "regression.csv", "study.json") %in% list.files(out)))

  # The exported Table 1 equals the engine's, run on the exported study file.
  st <- study_read(file.path(out, "study.json"))
  expect_equal(st$title, "E2E PE trends")
  # nobody touched screen 6, so the suggested variables are still adjusted for
  expect_setequal(as.character(unlist(st$covariates)), PE_SUGGESTED_COVARIATES)
  app$stop()
  pe_close(pe_paths(d)$db)
  r <- pe_run_study(pe_build_db(d), st, lib_load())
  got <- utils::read.csv(file.path(out, "table1.csv"), colClasses = "character", check.names = FALSE)
  want <- out_table1(r$table1, exact_counts = FALSE)
  want[] <- lapply(want, function(x) ifelse(is.na(x), "", as.character(x)))
  expect_equal(unname(as.matrix(got)), unname(as.matrix(want)))

  .e2e_phi_check(d, out, e)
})

test_that("a resident can run T5 (steroids vs none in CAP) through all nine screens and export, leaving no patient IDs behind", {
  .e2e_skip()
  d <- file.path(tempdir(), "pe e2e t5")
  unlink(d, recursive = TRUE)
  dir.create(d)
  synth_generate(d, n_patients = 60000, seed = 7, profile = "light", overrides = list(cap_rate = 0.9))
  e <- .e2e_start(d)
  app <- e$app
  nxt <- e$nxt

  app$click("step_load-load")
  app$wait_for_js("document.querySelector('#n_patients') !== null", timeout = 300 * 1000)
  nxt() # question
  app$set_inputs(`step_question-title` = "E2E CAP steroids", `step_question-pathway` = "tte")
  nxt() # eligibility
  app$set_inputs(`step_eligibility-index_set` = "cap_v1")
  app$set_inputs(`step_eligibility-exclusions` = c("covid19_v1", "pneumonia_not_cap_v1"))
  app$wait_for_js("document.querySelector('#live_count') !== null", timeout = 60 * 1000)
  # pathway B has no choice of admissions: index admission only
  expect_null(app$get_value(input = "step_eligibility-unit"))
  nxt() # time zero
  nxt() # treatment strategy
  app$wait_for_js("document.querySelector('#step_exposure-treat') !== null", timeout = 60 * 1000)
  app$set_inputs(`step_exposure-treat` = "glucocorticoid_systemic_v1")
  app$set_inputs(`step_exposure-grace` = 1, `step_exposure-new_user` = 90)
  nxt() # outcome
  app$set_inputs(`step_outcome-outcome` = "death_30d")
  nxt() # covariates
  nxt() # analysis
  app$click("step_analysis-run")
  app$wait_for_js("document.querySelector('#step_analysis-feasibility table') !== null", timeout = 180 * 1000)
  nxt() # results: open Table 3 (outcomes)
  app$wait_for_js("Array.from(document.querySelectorAll('a.nav-link')).some(a => a.textContent.startsWith('Table 3'))", timeout = 60 * 1000)
  app$run_js("Array.from(document.querySelectorAll('a.nav-link')).find(a => a.textContent.startsWith('Table 3')).click()")
  app$wait_for_js("document.querySelector('#step_results-effect table') !== null", timeout = 60 * 1000)
  app$click("step_results-export")
  app$wait_for_js("document.querySelector('#step_results-export_msg .alert-success') !== null", timeout = 180 * 1000)

  out <- list.dirs(file.path(d, ".patientexploring", "exports"), recursive = FALSE)
  expect_length(out, 1L)
  want_files <- c("results.docx", "study.json", "table1.csv", "table1_weighted.csv", "balance.csv",
    "effect.csv", "protocol.csv", "sensitivity.csv", "love.png", "weights.png", "overlap.png")
  expect_true(all(want_files %in% list.files(out)))
  expect_false("regression.csv" %in% list.files(out))

  # The exported risks equal the engine's, run on the exported study file.
  st <- study_read(file.path(out, "study.json"))
  expect_equal(st$pathway, "tte")
  expect_equal(st$strategies$treat, "glucocorticoid_systemic_v1")
  expect_equal(st$strategies$grace_days, 1L)
  expect_equal(st$strategies$new_user_days, 90L)
  expect_setequal(as.character(unlist(st$eligibility$exclusions)), c("covid19_v1", "pneumonia_not_cap_v1"))
  expect_equal(st$unit, "index_admission")
  app$stop()
  pe_close(pe_paths(d)$db)
  r <- pe_run_study(pe_build_db(d), st, lib_load())
  got <- utils::read.csv(file.path(out, "effect.csv"), colClasses = "character", check.names = FALSE)
  want <- out_effect(r$effect, exact_counts = FALSE)
  want[] <- lapply(want, function(x) ifelse(is.na(x), "", as.character(x)))
  expect_equal(unname(as.matrix(got)), unname(as.matrix(want)))

  .e2e_phi_check(d, out, e)
})

test_that("an investigator can build both treatments on screen 4 and get the same result as in code (T9)", {
  .e2e_skip()
  d <- file.path(tempdir(), "pe e2e t9")
  unlink(d, recursive = TRUE)
  dir.create(d)
  file.copy(list.files(pe_hf_dir(), "[.]csv$", full.names = TRUE), d)
  e <- .e2e_start(d)
  app <- e$app
  nxt <- e$nxt
  app$click("step_load-load")
  app$wait_for_js("document.querySelector('#n_patients') !== null", timeout = 300 * 1000)
  nxt()
  app$set_inputs(`step_question-title` = "E2E built iron", `step_question-pathway` = "tte")
  nxt()
  codes <- function(x) paste0("step_eligibility-pick_index-", x)
  app$run_js(sprintf("document.getElementById('%s').closest('.accordion-item').querySelector('.accordion-button').click()", codes("title")))
  for (k in list(c("I50", "I50"), c("I11.0", "I110"))) {
    do.call(app$set_inputs, stats::setNames(list(k[1]), codes("q")))
    app$wait_for_js(sprintf("document.querySelector('#%s input[value=\"%s\"]') !== null", codes("tick"), k[2]), timeout = 60 * 1000)
    do.call(app$set_inputs, stats::setNames(list(k[2]), codes("tick")))
    app$click(codes("add"))
    app$wait_for_js(sprintf("document.querySelector('#%s input[value=\"%s\"]') !== null", codes("drop"), k[2]), timeout = 60 * 1000)
  }
  do.call(app$set_inputs, stats::setNames(list("Heart failure"), codes("title")))
  app$click(codes("save"))
  app$wait_for_js("document.querySelector('#live_count') !== null", timeout = 60 * 1000)
  nxt()
  app$set_inputs(`step_timezero-anchor` = "discharge_date")
  nxt()
  build <- function(role, words, ticks, route, title) {
    id <- function(x) sprintf("step_exposure-build_%s-%s", role, x)
    app$run_js(sprintf("document.getElementById('%s').closest('.accordion-item').querySelector('.accordion-button').click()", id("title")))
    app$wait_for_js(sprintf("document.getElementById('%s') !== null", id("mbrowse")), timeout = 60 * 1000)
    do.call(app$set_inputs, stats::setNames(list(words), id("mq")))
    app$wait_for_js(sprintf("document.querySelector('#%s input') !== null", id("mtick")), timeout = 60 * 1000)
    do.call(app$set_inputs, stats::setNames(list(ticks), id("mtick")))
    app$click(id("madd"))
    app$wait_for_js(sprintf("document.getElementById('%s') !== null", id("mdrop")), timeout = 60 * 1000)
    do.call(app$set_inputs, stats::setNames(list(route, title), id(c("mroutes", "title"))))
    app$click(id("save"))
    app$wait_for_idle(timeout = 60 * 1000)
  }
  build("treat", "iron", "pharm_class|IRON PREPARATIONS", "INTRAVENOUS", "IV iron")
  build("control", "ferrous", c("drug|FERROUS SULFATE", "drug|FERROUS GLUCONATE"), "ORAL", "Oral iron")
  expect_equal(app$get_value(input = "step_exposure-treat"), "custom_2")
  expect_equal(app$get_value(input = "step_exposure-control"), "custom_3")
  nxt()
  app$set_inputs(`step_outcome-outcome` = "readmit_30d")
  nxt()
  nxt()
  app$click("step_analysis-run")
  app$wait_for_js("document.querySelector('#step_analysis-feasibility table') !== null", timeout = 180 * 1000)
  nxt()
  app$click("step_results-export")
  app$wait_for_js("document.querySelector('#step_results-export_msg .alert-success') !== null", timeout = 120 * 1000)
  out <- list.dirs(file.path(d, ".patientexploring", "exports"), recursive = FALSE)
  st <- study_read(file.path(out, "study.json"))
  con <- pe_hf_con()
  same <- comparator_study()
  same$covariates <- st$covariates
  same$describe <- st$describe # the app lists the 38 conditions in Table 1 by default
  same$strategies$new_user_days <- st$strategies$new_user_days
  expect_identical(build_analytic(con, st, lib_load())$data, build_analytic(con, same, lib_load())$data)
  expect_equal(utils::read.csv(file.path(out, "definitions.csv"))$Definition, c("Heart failure", "IV iron", "Oral iron"))
  app$stop()
  .e2e_phi_check(d, out, e)
})

test_that("an investigator can build T7 (myxedema coma) through the screens, with live P, I and C counts", {
  .e2e_skip()
  d <- file.path(tempdir(), "pe e2e t7")
  unlink(d, recursive = TRUE)
  dir.create(d)
  file.copy(list.files(pe_nis_dir(), "[.]csv$", full.names = TRUE), d)
  e <- .e2e_start(d)
  app <- e$app
  nxt <- e$nxt
  there <- function(js) app$wait_for_js(js, timeout = 60 * 1000)
  app$click("step_load-load")
  app$wait_for_js("document.querySelector('#n_patients') !== null", timeout = 300 * 1000)
  nxt()
  app$set_inputs(`step_question-title` = "E2E myxedema")
  nxt()
  # a list of codes, typed, ticked and named, on screen 2 or 4
  codes <- function(prefix, q, code, title) {
    id <- function(x) paste0(prefix, "-", x)
    app$run_js(sprintf("document.getElementById('%s').closest('.accordion-item').querySelector('.accordion-button').click()", id("title")))
    do.call(app$set_inputs, stats::setNames(list(q), id("q")))
    there(sprintf("document.querySelector('#%s input[value=\"%s\"]') !== null", id("tick"), code))
    do.call(app$set_inputs, stats::setNames(list(code), id("tick")))
    app$click(id("add"))
    there(sprintf("document.getElementById('%s') !== null", id("drop")))
    do.call(app$set_inputs, stats::setNames(list(title), id("title")))
  }
  codes("step_eligibility-pick_index", "E03", "E03", "Hypothyroidism")
  app$click("step_eligibility-pick_index-save")
  app$set_inputs(`step_eligibility-dx_position` = "principal", `step_eligibility-admission_types` = "nonelective")
  there("document.querySelector('#step_eligibility-count').innerText.includes('study population (P)')")
  nxt()
  nxt()
  codes("step_exposure-build", "E035", "E035", "Myxedema coma")
  app$set_inputs(`step_exposure-build-when` = "principal")
  app$click("step_exposure-build-save")
  there("document.querySelector('#pico_counts') !== null")
  pico <- app$get_text("#pico_counts")
  nxt()
  app$set_inputs(`step_outcome-outcome` = "los")
  nxt()
  nxt()
  there("document.getElementById('step_analysis-mean_difference') !== null")
  app$set_inputs(`step_analysis-mean_difference` = TRUE)
  app$click("step_analysis-run")
  app$wait_for_js("document.querySelector('#step_analysis-feasibility table') !== null", timeout = 180 * 1000)
  nxt()
  app$click("step_results-export")
  app$wait_for_js("document.querySelector('#step_results-export_msg .alert-success') !== null", timeout = 120 * 1000)
  out <- list.dirs(file.path(d, ".patientexploring", "exports"), recursive = FALSE)
  st <- study_read(file.path(out, "study.json"))
  expect_equal(st$eligibility$admission_types, "nonelective")
  n <- count_groups(pe_nis_con(), st)
  for (k in n$n) expect_match(pico, format(k, big.mark = ","), fixed = TRUE)
  reg <- utils::read.csv(list.files(out, "regression.*csv$", full.names = TRUE))
  expect_match(reg$Comparison, "Difference in means, days", all = FALSE)
  app$stop()
  .e2e_phi_check(d, out, e)
})
