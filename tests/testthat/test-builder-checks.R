source(file.path(pe_repo_root(), "tools", "validate", "fresno_checks.R"), local = TRUE)
source(file.path(pe_repo_root(), "tools", "validate", "builder_checks.R"), local = TRUE)

test_that("builder checks return aggregates only", {
  res <- builder_checks(pe_test_con())
  expect_setequal(names(res), c("med_fields", "med_distinct", "med_therapeutic_classes", "med_stop_dates",
    "med_course_length", "lab_fields", "lab_names_without_loinc", "lab_baseline", "vitals", "table_reach"))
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

test_that("a table that starts late is reported, and baselines use covered admissions only", {
  con <- mem_con()
  fixture_std(con, rbind(
    adm("E1", "P1", "2022-03-01", encounterdischargedate = as.Date("2022-03-04")),
    adm("E2", "P2", "2023-06-01", encounterdischargedate = as.Date("2023-06-04")),
    adm("E3", "P3", "2024-06-01", encounterdischargedate = as.Date("2024-06-04"))))
  one <- function(t, cols) {
    all <- pe_dictionary("v1"); all <- all$column[all$table == t]
    ty <- c(date = "DATE", integer = "INTEGER", double = "DOUBLE", flag = "BOOLEAN", text = "VARCHAR")
    dt <- pe_dictionary("v1"); dt <- stats::setNames(dt$type[dt$table == t], dt$column[dt$table == t])
    sel <- vapply(all, function(cl) sprintf("%s::%s as %s", cols[[cl]] %||% "null", ty[[dt[[cl]]]], cl), "")
    DBI::dbExecute(con, sprintf("create table std_%s as select %s from (values ('P1'), ('P2'), ('P3')) p(pid)", t, paste(sel, collapse = ", ")))
  }
  one("medication_orders", list(patient_id = "pid", medication_order_start_date = "date '2023-01-01'"))
  one("lab", list(patient_id = "pid", lab_collection_date = "date '2023-01-01'"))
  one("vitals", list(patient_id = "pid", vitals_date = "date '2023-01-01'"))
  .fc_small <- function(n) format(n, trim = TRUE)
  .fc_share <- function(num, den) paste0(num, "/", den)
  environment(builder_checks) <- environment()
  res <- builder_checks(con)
  lab <- res$table_reach[res$table_reach$table == "lab", ]
  expect_equal(c(lab$admissions, lab$after_table_starts, lab$with_a_full_year_before), c("3", "2/3", "1/3"))
  expect_equal(res$lab_baseline$value[1], "1")
  expect_equal(res$vitals$value[1], "1")
})
