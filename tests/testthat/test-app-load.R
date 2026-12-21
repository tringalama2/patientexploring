# Screen 0: load data, recent folders, open and save a study (M4 task 2).

test_that("recent folders keep the newest five, without duplicates", {
  cfg <- withr::local_tempdir()
  withr::local_options(patientexploring.config_dir = cfg)
  for (i in 1:7) recent_add(file.path("/data", paste0("export", i)))
  recent_add("/data/export3")
  r <- recent_folders()
  expect_length(r, 5L)
  expect_equal(r[1], "/data/export3")
  expect_equal(sum(r == "/data/export3"), 1L)
})

test_that("a saved study opens, and a broken or newer one is refused in plain words", {
  dir <- withr::local_tempdir()
  ok <- file.path(dir, "ok.json")
  study_write(t1_study(), ok)
  r <- app_open_study(ok)
  expect_true(r$ok)
  expect_s3_class(r$study, "pe_study")
  expect_equal(r$study$eligibility$index_codeset, "pe_i26_v1")

  newer <- file.path(dir, "newer.json")
  s <- unclass(t1_study()); s$schema_version <- 99L
  writeLines(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null"), newer)
  r <- app_open_study(newer)
  expect_false(r$ok)
  expect_match(r$message, "newer version")

  broken <- file.path(dir, "broken.json")
  writeLines('{"title": "x"}', broken)
  r <- app_open_study(broken)
  expect_false(r$ok)
  expect_match(r$message, "isn't a PatientExploring study")

  junk <- file.path(dir, "junk.json")
  writeLines("not json at all {", junk)
  r <- app_open_study(junk)
  expect_false(r$ok)
  expect_match(r$message, "isn't a PatientExploring study")
})

test_that("loading a folder fills the summary and opens a connection", {
  cfg <- withr::local_tempdir()
  withr::local_options(patientexploring.config_dir = cfg)
  dir <- pe_test_dir()
  pe_test_server(app_server(), {
    state$data_dir <- dir
    .load_finish(state, .load_run(dir, progress_file = tempfile()))
    expect_gt(state$summary$patients, 0)
    expect_true(DBI::dbIsValid(state$con))
    expect_equal(recent_folders()[1], normalizePath(dir, winslash = "/"))
  })
})

test_that("hand-edited study files with wrong shapes are refused, not opened (review finding 3)", {
  dir <- withr::local_tempdir()
  base <- unclass(t1_study())
  bad_cases <- list(
    exposure_string = function(s) { s$exposure <- "cirrhosis"; s },
    exposure_two = function(s) { s$exposure <- list(variable = list("cirrhosis", "age")); s },
    custom_string = function(s) { s$custom_codesets <- "oops"; s },
    custom_codes_string = function(s) { s$custom_codesets <- list(list(id = "custom_1", title = "x", codes = "I26")); s },
    covariates_nested = function(s) { s$covariates <- list(list("age")); s },
    schema_text = function(s) { s$schema_version <- "abc"; s },
    schema_zero = function(s) { s$schema_version <- 0L; s },
    age_text = function(s) { s$eligibility$age_min <- "adult"; s }
  )
  for (nm in names(bad_cases)) {
    f <- file.path(dir, paste0(nm, ".json"))
    writeLines(jsonlite::toJSON(bad_cases[[nm]](base), auto_unbox = TRUE, null = "null"), f)
    r <- app_open_study(f)
    expect_false(r$ok, info = nm)
    expect_match(r$message, "isn't a PatientExploring study", info = nm)
  }
})

test_that("a study file missing optional fields opens with the defaults filled in", {
  dir <- withr::local_tempdir()
  s <- unclass(t1_study())
  s$eligibility$dx_position <- NULL
  s$describe <- NULL
  s$time_zero <- NULL
  f <- file.path(dir, "old.json")
  writeLines(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null"), f)
  r <- app_open_study(f)
  expect_true(r$ok)
  expect_equal(r$study$eligibility$dx_position, "poa_any")
  expect_equal(r$study$time_zero$anchor, "admission_date")
  expect_true(study_validate(r$study, lib_load())$ok)
})

test_that("an opened study listing its exposure as a covariate is reconciled with a note", {
  dir <- withr::local_tempdir()
  s <- unclass(t1_study())
  s$covariates <- c(s$covariates, list(s$exposure$variable))
  f <- file.path(dir, "dup.json")
  writeLines(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null"), f)
  r <- app_open_study(f)
  expect_true(r$ok)
  expect_false(s$exposure$variable %in% unlist(r$study$covariates))
  expect_match(paste(r$notes, collapse = " "), "removed")
})

test_that("a database held by another window is reported as locked, not rebuilt (review finding 4)", {
  d <- withr::local_tempdir()
  file.copy(list.files(pe_test_dir(), full.names = TRUE, all.files = FALSE), d, recursive = TRUE)
  p <- pe_paths(d)
  dir.create(dirname(p$db), recursive = TRUE, showWarnings = FALSE)
  writeLines("x", p$db)
  local_mocked_bindings(db_connect = function(...) stop("IO Error: Could not set lock on file \"x.duckdb\": Conflicting lock is held"))
  expect_error(pe_build_db(d), class = "pe_db_locked")
  expect_true(isTRUE(.load_run(d, tempfile())$locked))
})

test_that("a missing folder or a new load locks the later screens and says why next to Load (review finding 4)", {
  pe_test_server(app_server(), {
    state$data_dir <- file.path(tempdir(), "gone-folder-xyz")
    state$summary <- list(patients = 1)
    state$results <- list(x = 1)
    session$setInputs(`step_load-load` = 1)
    expect_null(state$summary)
    expect_null(state$results)
  })
  pe_test_server(mod_load_server, args = list(state = shiny::reactiveValues(data_dir = file.path(tempdir(), "gone-folder-xyz"),
    summary = list(patients = 1), results = NULL, con = NULL, study = app_new_study(), notes = character(0), study_rev = 0L)), {
    session$setInputs(load = 1)
    expect_match(load_msg(), "can't be found")
  })
})
