test_that("scan detects tables by header and flags decoys", {
  s <- load_scan(pe_test_dir())
  expect_equal(s$table[s$file == "subset03labs.csv"], "lab")
  expect_equal(s$status[s$file == "subset03labs.csv"], "use")
  expect_equal(s$table[s$file == "diagnoses2of2.csv"], "diagnoses")
  expect_equal(s$status[s$file == "FLOWSHEETROWDIM.csv"], "excluded_ucsf_only")
})

test_that("a CSV that matches no table is listed as unknown and skipped", {
  d <- withr::local_tempdir(pattern = "pe scan ")
  writeLines(c("foo,bar,baz", "1,2,3"), file.path(d, "notes.csv"))
  s <- load_scan(d)
  expect_equal(s$status, "unknown")
  expect_true(is.na(s$table))
})

test_that("build keeps Fresno rows only and every Fresno row", {
  con <- pe_test_con()
  m <- pe_test_manifest()
  for (t in names(m$rows)) {
    expect_equal(
      DBI::dbGetQuery(con, glue::glue("SELECT count(*) n FROM std_{t}"))$n,
      m$rows[[t]] - m$sf_rows[[t]],
      label = t
    )
  }
  # the reordered third labs file: values landed in the right columns
  bad_lab <- DBI::dbGetQuery(con, "SELECT count(*) n FROM std_lab WHERE NOT starts_with(patient_id, 'SYN')")$n
  expect_equal(bad_lab, 0)
  expect_equal(DBI::dbGetQuery(con, "SELECT count(DISTINCT data_source) n FROM std_patients")$n, 1)
})

test_that("bad casts become NULL and are counted, values never logged", {
  con <- pe_test_con()
  m <- pe_test_manifest()
  iss <- DBI::dbGetQuery(con, "SELECT * FROM _load_issues WHERE table_name='encounters' AND column_name='encounterdate'")
  expect_equal(iss$n_failed, m$n_bad_encounterdate)
  expect_equal(iss$issue, "cast_failed")
  log <- readLines(file.path(pe_test_dir(), ".patientexploring/logs/load.log"))
  expect_false(any(grepl("N/A", log)))
  expect_false(any(grepl("SYN[0-9]", log))) # no patient IDs in the log
})

test_that("1899 sentinel dates become NULL", {
  con <- pe_test_con()
  expect_equal(DBI::dbGetQuery(con, "SELECT count(*) n FROM std_diagnoses WHERE diagnosis_start_date < DATE '1900-01-01'")$n, 0)
  n_sent <- DBI::dbGetQuery(con, "SELECT n_failed FROM _load_issues WHERE column_name = 'diagnosis_start_date' AND issue = 'before_1900'")$n_failed
  expect_gt(n_sent, 0)
})

test_that("types and flags are applied", {
  con <- pe_test_con()
  types <- DBI::dbGetQuery(con, "SELECT column_name, data_type FROM information_schema.columns WHERE table_name = 'std_encounters'")
  ty <- stats::setNames(types$data_type, types$column_name)
  expect_equal(ty[["encounterdate"]], "DATE")
  expect_equal(ty[["is_inpatient_admission"]], "BOOLEAN")
  expect_equal(ty[["encounter_los_in_days"]], "INTEGER")
  s <- pe_db_summary(con)
  expect_gt(s$admissions, 0)
  expect_gt(s$dropped_non_fresno, 0)
  expect_gte(s$date_min, as.Date("2010-01-01"))
  expect_lte(s$date_max, as.Date("2025-05-31"))
})

test_that("phi_log refuses anything but names and numbers", {
  f <- withr::local_tempfile()
  expect_error(phi_log(f, "x", value = "SYN0000001"), "not an allowed")
  expect_silent(phi_log(f, "x", table = "lab", n = 3))
  expect_match(readLines(f), "x table=lab n=3")
})

test_that("reopen reuses the database unless a file changed", {
  dir <- pe_test_dir()
  pe_test_con()
  t1 <- system.time(con <- pe_build_db(dir))[["elapsed"]]
  expect_lt(t1, 2) # reused
  expect_false(attr(con, "rebuilt"))
  # Blank CRLF lines appended (what Windows text-mode writes): the file
  # changed, so rebuild; and the loader must still read every row.
  cat("\r\n\r\n", file = file.path(dir, "coverage.csv"), append = TRUE)
  con <- pe_build_db(dir)
  expect_true(attr(con, "rebuilt"))
  m <- pe_test_manifest()
  expect_equal(
    DBI::dbGetQuery(con, "SELECT count(*) n FROM std_coverage")$n,
    m$rows$coverage - m$sf_rows$coverage
  )
  expect_false(attr(pe_build_db(dir), "rebuilt"))
  # also when the session closed its connection first (a fresh app start)
  pe_close(pe_paths(dir)$db)
  expect_false(attr(pe_build_db(dir), "rebuilt"))
})
