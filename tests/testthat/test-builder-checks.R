source(file.path(pe_repo_root(), "tools", "validate", "fresno_checks.R"), local = TRUE)
source(file.path(pe_repo_root(), "tools", "validate", "builder_checks.R"), local = TRUE)

test_that("builder checks return aggregates only", {
  res <- builder_checks(pe_test_con())
  expect_setequal(names(res), c("med_fields", "med_distinct", "med_therapeutic_classes", "med_stop_dates",
    "med_course_length", "lab_fields", "lab_names_without_loinc", "lab_baseline", "vitals"))
  for (nm in names(res)) {
    expect_s3_class(res[[nm]], "tbl_df")
    txt <- unlist(lapply(res[[nm]], as.character))
    expect_false(any(grepl("SYN[0-9]|E[0-9]{9}|[0-9]{4}-[0-9]{2}-[0-9]{2}", txt)), label = nm)
    num <- unlist(lapply(res[[nm]][intersect(names(res[[nm]]), c("value", "admissions", "distinct_values", "share"))], as.character))
    expect_false(any(grepl("^([1-9]|10)$", num)), label = nm)
  }
})

test_that("a stop date counts the discontinued date first, and discharge prescriptions are split out", {
  res <- builder_checks(pe_test_con())
  expect_setequal(unique(res$med_stop_dates$orders), c("Discharge prescription", "Inpatient order"))
  # every synthetic order has a scheduled end date
  s <- res$med_stop_dates
  expect_equal(s$value[s$measure == "... either (a usable stop)"], c("100.0%", "100.0%"))
})
