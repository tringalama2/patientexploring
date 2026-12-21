# App shell: wizard steps, readiness rules, help text, PHI-safe errors (M4 task 1).

test_that("the wizard has the nine design-spec screens in order", {
  s <- app_steps()
  expect_equal(nrow(s), 9L)
  expect_equal(s$number, 0:8)
  expect_equal(s$id, c("load", "question", "eligibility", "timezero", "exposure", "outcome", "covariates", "analysis", "results"))
})

test_that("a step is locked, with a plain reason, until the steps before it are done", {
  st <- study_new()
  expect_match(app_step_ready("eligibility", st, list(loaded = FALSE)), "Load a data folder")
  expect_true(isTRUE(app_step_ready("load", st, list(loaded = FALSE))))
  expect_true(isTRUE(app_step_ready("eligibility", st, list(loaded = TRUE))))
  expect_match(app_step_ready("timezero", st, list(loaded = TRUE)), "qualifying diagnosis")
  st$eligibility$index_codeset <- "pe_i26_v1"
  expect_true(isTRUE(app_step_ready("exposure", st, list(loaded = TRUE))))
  expect_match(app_step_ready("outcome", st, list(loaded = TRUE)), "exposure")
  st$exposure$variable <- "admission_year"
  expect_match(app_step_ready("covariates", st, list(loaded = TRUE)), "outcome")
  st$outcome$variable <- "inhospital_death"
  expect_true(isTRUE(app_step_ready("analysis", st, list(loaded = TRUE))))
  expect_match(app_step_ready("results", st, list(loaded = TRUE, has_results = FALSE)), "Run the analysis")
  expect_true(isTRUE(app_step_ready("results", st, list(loaded = TRUE, has_results = TRUE))))
})

test_that("help text comes from inst/text/help.yaml and unknown ids are an error", {
  expect_true(nzchar(help_text("load.folder")))
  expect_error(help_text("no.such.id"), "no help text")
})

test_that("every help_text() id used in the app exists in help.yaml", {
  files <- list.files(testthat::test_path("..", "..", "R"), pattern = "^(app|mod_).*[.]R$", full.names = TRUE)
  src <- unlist(lapply(files, readLines, warn = FALSE))
  ids <- unique(unlist(regmatches(src, gregexpr('help_text\\("[^"]+"\\)', src))))
  ids <- sub('help_text\\("([^"]+)"\\)', "\\1", ids)
  expect_gt(length(ids), 0L)
  known <- names(yaml::read_yaml(system.file("text", "help.yaml", package = "patientexploring")))
  expect_equal(setdiff(ids, known), character(0))
})

test_that("an error shown to the resident never carries the condition text into the log or the message", {
  log <- withr::local_tempfile(fileext = ".log")
  r <- phi_handle_error(stop("could not cast 'SYN0000123' to DATE"), where = "eligibility", log_file = log)
  expect_false(r$ok)
  expect_false(grepl("SYN0000123", r$message))
  expect_match(r$message, as.character(r$ref))
  expect_false(any(grepl("SYN0000123", readLines(log))))
  expect_true(any(grepl("app_error", readLines(log))))
  ok <- phi_handle_error(1 + 1, where = "x", log_file = log)
  expect_true(ok$ok)
  expect_equal(ok$value, 2)
})

test_that("the app UI builds and binds only to localhost", {
  ui <- app_ui()
  expect_s3_class(ui, "shiny.tag.list")
  expect_equal(.app_options()$shiny.host, "127.0.0.1")
  expect_true(.app_options()$shiny.sanitize.errors)
})

test_that("Next stays on a locked step and moves once the step is open", {
  pe_test_server(app_server(), {
    session$setInputs(next_step = 1)
    expect_equal(state$step, "load")
    state$summary <- list(patients = 1)
    session$setInputs(next_step = 2)
    expect_equal(state$step, "question")
    session$setInputs(back = 1)
    expect_equal(state$step, "load")
  })
})
