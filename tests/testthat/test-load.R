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

test_that("scan handles the layout of a real Fresno export", {
  s <- load_scan(pe_real_shaped_dir())
  st <- stats::setNames(s$status, s$file)
  tb <- stats::setNames(s$table, s$file)
  expect_equal(unname(st[c("patient ids.csv", "id_subsets/patient_ids_01.csv")]), c("id_list", "id_list"))
  expect_equal(unname(tb["patients.csv"]), "patients")
  expect_true(s$has_race[s$file == "patients.csv"])
  expect_equal(unname(tb["coverage.csv"]), "coverage")
  expect_equal(unname(tb["labs/subset01labs.csv"]), "lab")
  expect_equal(unname(st["allergies.csv"]), "unknown")
})

test_that("a real-shaped export loads the same Fresno rows as the tidy one", {
  m <- pe_test_manifest()
  con <- pe_build_db(pe_real_shaped_dir())
  n <- function(t) DBI::dbGetQuery(con, glue::glue("SELECT count(*)::DOUBLE n FROM std_{t}"))$n
  for (t in c("patients", "patient_race", "coverage", "lab", "encounters")) {
    expect_equal(n(t), m$rows[[t]] - m$sf_rows[[t]], label = t)
  }
  src <- DBI::dbGetQuery(con, "SELECT data_source FROM _meta_sources WHERE table_name = 'lab'")$data_source
  expect_match(src, "no column")
  pe_close(pe_paths(pe_real_shaped_dir())$db)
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

test_that("flag spellings from the real Fresno export are read as intended", {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  .create_macros(con)
  v <- c("Yes", "No", "0", "1", "Inpatient", "Outpatient", "Unknown", "*Unspecified", "*Not Applicable", "maybe")
  DBI::dbWriteTable(con, "t", data.frame(x = v))
  got <- DBI::dbGetQuery(con, sprintf(
    "SELECT x, pe_flag(x) AS b, (%s) AS issue FROM t", .issue_conds("x", "flag")[["cast_failed"]]
  ))
  got <- got[match(v, got$x), ]
  expect_equal(got$b, c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, NA, NA, NA, NA))
  expect_equal(got$issue, c(rep(FALSE, 9), TRUE))
})

test_that("POA labels map to CMS codes and heights in feet and inches parse", {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  .create_macros(con)
  poa <- c("Yes", "No", "Unknown", "Clinically Undetermined", "Exempt from POA reporting", "*Not Applicable", "*Unspecified")
  DBI::dbWriteTable(con, "p", data.frame(x = poa))
  got <- DBI::dbGetQuery(con, "SELECT x, pe_poa(x) AS code FROM p")
  expect_equal(got$code[match(poa, got$x)], c("Y", "N", "U", "W", "E", NA, NA))

  h <- c("5' 7\"", "5'7\"", "5' 10.5\"", "6' .5\"", "6'", "67", "170.2", "tall")
  DBI::dbWriteTable(con, "h", data.frame(x = h))
  got <- DBI::dbGetQuery(con, "SELECT x, pe_height(x) AS inches FROM h")
  expect_equal(got$inches[match(h, got$x)], c(67, 67, 70.5, 72.5, 72, 67, 170.2, NA))
  # the doubled quote seen in the export's failed-value shapes
  expect_equal(DBI::dbGetQuery(con, "SELECT pe_height('5'' 7\"\"') AS v")$v, 67)
})

test_that("rows repeated across split files are counted once, repeats within a file are kept", {
  d <- withr::local_tempdir(pattern = "pe split ")
  file.copy(list.files(pe_test_dir(), full.names = TRUE), d)
  # A second cohort export in a subfolder repeats some patients' rows.
  sub <- file.path(d, "cohort 2")
  dir.create(sub)
  file.copy(file.path(d, "patients.csv"), sub)
  dx1 <- readLines(file.path(d, "diagnoses1of2.csv"))
  dx2 <- readLines(file.path(d, "diagnoses2of2.csv"))
  # 50 + 30 rows already in other files, and one of them twice in this file:
  # that row then has 2 copies in one file, so it is kept twice.
  writeLines(c(dx1[1], dx1[2:51], dx2[2:31], dx1[2]), file.path(sub, "diagnoses.csv"))
  m <- pe_test_manifest()
  con <- pe_build_db(d)
  n <- function(t) DBI::dbGetQuery(con, glue::glue("SELECT count(*)::DOUBLE n FROM std_{t}"))$n
  expect_equal(n("diagnoses"), m$rows$diagnoses - m$sf_rows$diagnoses + 1)
  expect_equal(n("patients"), m$rows$patients - m$sf_rows$patients)
  mt <- DBI::dbGetQuery(con, "SELECT table_name, n_duplicate_rows FROM _meta_tables")
  expect_equal(mt$n_duplicate_rows[mt$table_name == "diagnoses"], 80)
  expect_equal(pe_db_summary(con)$duplicate_rows, 80 + mt$n_duplicate_rows[mt$table_name == "patients"])
  expect_equal(pe_db_summary(con)$capped_files, 0)
  pe_close(pe_paths(d)$db)
})

test_that("a file at the PatientExploreR export limit is flagged as cut off", {
  expect_equal(PE_EXPORT_ROW_CAP, 1e6)
  expect_equal(
    .capped_files(c(a = 10, b = 1e6, c = 999999, d = 1e6 + 1)),
    c("b", "c", "d")
  )
  expect_length(.capped_files(numeric(0)), 0)
})
