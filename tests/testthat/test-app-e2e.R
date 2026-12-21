# End to end through the real app (plan M4 task 7): T1 through every screen
# on tiny synthetic data, then export. Linux CI only: it needs headless Chrome.
# Also the PHI checks of dev spec 9 on what the run leaves behind.

test_that("a resident can run T1 through all nine screens and export, leaving no patient IDs behind", {
  skip_on_cran()
  skip_on_os(c("windows", "mac"))
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "no Chrome available")

  d <- file.path(tempdir(), "pe e2e \u00e9")
  unlink(d, recursive = TRUE)
  dir.create(d)
  synth_generate(d, n_patients = 2000, seed = 42, profile = "light")
  cfg <- withr::local_tempdir()
  home <- withr::local_tempdir()
  withr::local_envvar(PE_START_DIR = d, PE_APP_ROOT = pe_repo_root(), PE_CONFIG_DIR = cfg, HOME = home)

  app <- shinytest2::AppDriver$new(file.path(pe_repo_root(), "inst", "app"),
    name = "e2e", load_timeout = 90 * 1000, timeout = 60 * 1000)
  withr::defer(app$stop())
  # Slow CI runners need longer than the 30 s default once the adjusted model
  # renders; on failure print the app's own log (synthetic data only).
  nxt <- function() {
    app$click("next_step")
    tryCatch(app$wait_for_idle(timeout = 120 * 1000), error = function(e) {
      print(app$get_logs())
      stop(e)
    })
  }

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
  nxt() # results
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

  # PHI (dev spec 9): no patient ID in logs or exports, no files outside the
  # data folder, the config folder and the fake home's browser/R caches.
  ids <- DBI::dbGetQuery(pe_build_db(d), "select distinct patient_id from std_patients")$patient_id
  pe_close(pe_paths(d)$db)
  docx <- withr::local_tempdir()
  utils::unzip(file.path(out, "results.docx"), exdir = docx)
  texts <- c(list.files(file.path(d, ".patientexploring", "logs"), full.names = TRUE),
    list.files(out, full.names = TRUE), list.files(docx, recursive = TRUE, full.names = TRUE, pattern = "[.]xml$"))
  texts <- texts[!grepl("[.]docx$", texts)]
  body <- paste(unlist(lapply(texts, readLines, warn = FALSE)), collapse = "\n")
  hits <- ids[vapply(ids, function(i) grepl(i, body, fixed = TRUE), TRUE)]
  expect_equal(hits, character(0))
  stray <- list.files(home, recursive = TRUE, all.files = TRUE)
  stray <- stray[!grepl("^\\.(cache|config/chromium|config/google-chrome-for-testing|local/share|pki)", stray)]
  expect_equal(stray, character(0))
  expect_equal(list.files(cfg), "recent.json")
})
