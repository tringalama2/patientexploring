source(file.path(pe_repo_root(), "tools", "validate", "fresno_checks.R"), local = TRUE)

test_that("Fresno checks run on synthetic data and return aggregates only", {
  res <- fresno_checks(pe_test_con(), pe_test_dir())
  expect_length(res, 12 + 2) # check 4 and check 8 have two tables each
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
  expect_true(all(res$flag_spellings$read_as[!is.na(res$flag_spellings$raw_value)] %in% c("Yes", "No", "NOT RECOGNIZED")))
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
