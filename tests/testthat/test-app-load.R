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
