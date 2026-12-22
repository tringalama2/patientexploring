source(file.path(pe_repo_root(), "tools", "validate", "fresno_checks.R"), local = TRUE)

test_that("Fresno checks run on synthetic data and return aggregates only", {
  res <- fresno_checks(pe_test_con(), pe_test_dir())
  expect_length(res, 19 + 2 + 2 + 3 + 4 + 3 + 4 - 5 + 2 + 10) # check 25 (HF iron) has ten tables; check 26 (ICU) has two tables; TAVR tables removed: check 19 (1), check 20 (1), check 21 (3); check 23 has four tables; check 22 has three; check 21 has one; check 20 has two; check 19 removed; check 18 has three tables # check 4 and check 8 have two tables each
  expect_true(nrow(res$principal_dx_candidate) > 0)
  # the synthetic set has unparseable encounter dates; their shapes are listed
  expect_true("encounterdate" %in% res$failed_value_shapes$column_name)
  expect_true(nrow(res$diagnosis_types) > 0)
  for (nm in names(res)) {
    tb <- res[[nm]]
    expect_s3_class(tb, "tbl_df")
    expect_false(any(c("patient_id", "encounter_id") %in% names(tb)), label = nm)
    expect_false(any(vapply(tb, inherits, TRUE, what = "Date")), label = nm)
    expect_false(any(grepl("SYN[0-9]|E[0-9]{9}", unlist(lapply(tb, as.character)))), label = nm)
  }
  expect_true(any(res$data_source$is_fresno_value))
  expect_true(all(res$flag_spellings$read_as[!is.na(res$flag_spellings$raw_value)] %in% c("Yes", "No", "Unknown (NULL)")))
})

test_that("small counts are suppressed", {
  expect_equal(.fc_small(c(0, 5, 10, 11, 12345)), c("0", "<11", "<11", "11", "12,345"))
  expect_equal(.fc_share(5, 100), "hidden")
})

test_that("Fresno checks run on a real-shaped export", {
  d <- pe_real_shaped_dir()
  res <- fresno_checks(pe_build_db(d))
  expect_true("id_list" %in% res$files$status)
  expect_true(all(c("patients", "lab", "coverage") %in% res$tables$table_name))
  pe_close(pe_paths(d)$db)
})

test_that("milestone 1 checks report dispositions, classes and both PE cohorts", {
  res <- fresno_checks(pe_test_con(), pe_test_dir())
  m <- pe_test_manifest()
  for (nm in c("discharge_dispositions", "financial_classes", "rows_per_hospital_admission",
               "admissions_summary", "pe_cohort_sizes")) {
    expect_s3_class(res[[nm]], "tbl_df")
  }
  # deaths in the window are under 11 on tiny, so "Expired" is folded away
  expect_true("Home or Self Care" %in% res$discharge_dispositions$label)
  expect_false("Expired" %in% res$discharge_dispositions$label)
  expect_equal(res$rows_per_hospital_admission$rows_per_id, "1")
  expect_equal(res$pe_cohort_sizes$value[1:2],
    .fc_small(c(m$n_pe_index_poa_in_window, m$n_pe_index_principal_in_window)))
})

test_that("rare or long labels are folded", {
  df <- data.frame(label = c("Expired", "Home", "x", strrep("y", 61), NA), n = c(50, 500, 3, 40, 20))
  out <- .fc_labels(df)
  expect_equal(out$label, c("Home", "Expired", "(empty)", "(other labels, each rare or long)"))
  expect_equal(out$admissions, c("500", "50", "20", "43"))
})

test_that("check 18 shows where a specified insurance class can be found", {
  res <- fresno_checks(pe_test_con(), pe_test_dir())
  ins <- res$insurance_sources
  expect_equal(nrow(ins), 4)
  expect_equal(ins$value[1], .fc_small(80))
  expect_s3_class(res$financial_classes_lookback, "tbl_df")
  expect_s3_class(res$benefit_plan_types, "tbl_df")
  expect_false("*Unspecified" %in% res$financial_classes_lookback$label)
})

test_that("check 20 shows billed CPT days in bins, with no small counts", {
  res <- fresno_checks(pe_test_con(), pe_test_dir())
  tt <- res$cpt_service_days
  expect_equal(tt$measure[1], "CPT lines billed on admissions in window")
  expect_null(res$tavr_timing)
  expect_false(any(grepl("^([1-9]|10)$", tt$value)))
})

test_that("check 23 uses the shipped CAP code sets and check 26 counts ICU stays, with no small counts", {
  res <- fresno_checks(pe_test_con(), pe_test_dir())
  expect_match(res$cap_cohort$measure[2], "non-CAP pneumonia")
  iu <- res$icu_stays
  expect_equal(iu$measure[1], "T5 (CAP) admissions")
  expect_false(any(grepl("^([1-9]|10)$", iu$value)))
  expect_s3_class(res$icu_unit_names, "tbl_df")
})

test_that("check 25 (heart failure and iron, plan M7) returns its tables with no raw small counts", {
  res <- fresno_checks(pe_test_con(), pe_test_dir())
  nm <- c("hf_iron_cohort", "hf_dispositions", "hf_iron_drugs", "hf_iron_classes", "hf_iron_modes",
    "hf_iron_timing", "hf_iron_groups", "hf_iron_labs", "hf_iron_lab_names", "hf_iron_name_match")
  expect_true(all(nm %in% names(res)))
  expect_equal(nrow(res$hf_iron_cohort), 9L)
  expect_equal(nrow(res$hf_iron_labs), 11L)
  for (n in c("hf_iron_cohort", "hf_iron_timing", "hf_iron_groups", "hf_iron_labs", "hf_iron_name_match")) {
    v <- suppressWarnings(as.numeric(gsub(",", "", res[[n]]$value)))
    expect_false(any(v %in% 1:10), label = n)
  }
  for (n in c("hf_dispositions", "hf_iron_drugs", "hf_iron_classes", "hf_iron_modes", "hf_iron_lab_names")) {
    expect_false(any(res[[n]]$admissions %in% 1:10), label = n)
  }
})

test_that("check 25 scores how many iron orders the app's iron sets find", {
  res <- fresno_checks(pe_t6_con(), pe_t6_dir())
  nm <- res$hf_iron_name_match
  expect_setequal(unique(nm$route), c("IV", "oral"))
  expect_equal(nm$value[grepl("found by", nm$measure)], c("100.0%", "100.0%"))
})

test_that("export_files lists files per table and suppresses small counts", {
  ef <- fc_export_files(pe_test_con())
  expect_true(all(c("table", "files", "rows_read", "rows_in_2_files_counted_once",
    "files_at_1m_limit_probably_cut_off") %in% names(ef)))
  expect_equal(ef$files[ef$table == "lab"], 3)
  expect_true(all(ef$files_at_1m_limit_probably_cut_off == 0))
  expect_equal(.fc_small(c(0, 5, 11)), c("0", "<11", "11"))
})

test_that("check 28 says whether a heart failure export can confirm names and run T6", {
  r <- fc_readiness(pe_t6_con(), pe_t6_dir())
  expect_setequal(names(r), c("ready_files", "ready_rows_by_year", "ready_history",
    "ready_t6_flow", "ready_t6_feasibility", "ready_verdict"))
  v <- stats::setNames(r$ready_verdict$answer, r$ready_verdict$question)
  expect_equal(unname(v[grepl("^Run the T6", names(v))]), "yes")
  expect_match(unname(v[grepl("iron deficiency coded", names(v))]), "%$")
  expect_equal(unname(v[grepl("IV iron names", names(v))]), "enough")
  f <- r$ready_files
  expect_false(any(f$rows == "NA"))
  pr <- as.numeric(gsub(",", "", f[f$file == "patients.csv", c("rows", "fresno_rows")]))
  expect_true(pr[2] > 0 && pr[2] <= pr[1])
  expect_true("all years" %in% r$ready_history$admission_year)
  for (n in c("ready_files", "ready_rows_by_year", "ready_history", "ready_t6_flow", "ready_verdict")) {
    v <- suppressWarnings(as.numeric(gsub(",", "", unlist(r[[n]][, -1]))))
    expect_false(any(v %in% 1:10), label = n)
  }
  # the tiny export has no heart failure: the studies say they can't run
  t <- fc_readiness(pe_test_con(), pe_test_dir())
  expect_match(t$ready_verdict$answer[5], "^no")
})

test_that("check 25's iron search skips spironolactone but finds ferrous and ferric salts", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  x <- DBI::dbGetQuery(con, "select n, regexp_matches(upper(n), '(^|[^A-Z])IRON|FERR|FERUMOXYTOL') as hit from (values
    ('spironolactone 25 mg tablet'), ('ferrous sulfate 325 mg (65 mg iron) tablet'), ('iron sucrose 20 mg/mL'),
    ('ferric carboxymaltose'), ('POLYSACCHARIDE IRON COMPLEX')) t(n)")
  expect_equal(x$hit, c(FALSE, TRUE, TRUE, TRUE, TRUE))
  # and the app's sets never match spironolactone
  ms <- .normalize_codeset(lib_codeset("iron_oral_v1"))
  expect_false(any(startsWith("SPIRONOLACTONE 25 MG TABLET", ms$value[ms$field == "generic_name"])))
})
