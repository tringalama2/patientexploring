source(file.path(pe_repo_root(), "tools", "validate", "fresno_checks.R"), local = TRUE)
source(file.path(pe_repo_root(), "tools", "validate", "builder_checks.R"), local = TRUE)

test_that("builder checks return aggregates only", {
  res <- builder_checks(pe_test_con())
  expect_setequal(names(res), c("med_fields", "med_distinct", "med_therapeutic_classes", "med_stop_dates",
    "med_course_length", "lab_fields", "lab_names_without_loinc", "lab_baseline", "vitals", "table_reach",
    "vitals_source", "encounters_with_vitals", "vitals_encounter_types", "vitals_years",
    "inpatient_stop_vs_discharge", "last_inpatient_stop", "rows_by_encounter_kind"))
  for (nm in names(res)) {
    expect_s3_class(res[[nm]], "tbl_df")
    txt <- unlist(lapply(res[[nm]], as.character))
    expect_false(any(grepl("SYN[0-9]|E[0-9]{9}|[0-9]{4}-[0-9]{2}-[0-9]{2}", txt)), label = nm)
    num <- unlist(lapply(res[[nm]][intersect(names(res[[nm]]), c("value", "admissions", "distinct_values", "share",
      "vitals_rows", "patients", "in_download", "with_a_vitals_row", "with_weight", "with_blood_pressure",
      "scheduled_end", "discontinued", "earlier_of_the_two", "rows"))], as.character))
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

test_that("vitals are traced to the kind of encounter they came from", {
  con <- mem_con()
  fixture_std(con, rbind(
    adm("E1", "P1", "2023-06-01", encounterdischargedate = as.Date("2023-06-04"), encounter_is_inpatient = TRUE),
    adm("E2", "P1", "2023-08-01", encounterdischargedate = as.Date("2023-08-01"), encounter_is_inpatient = FALSE),
    adm("E3", "P2", "2023-09-01", encounterdischargedate = as.Date("2023-09-01"), encounter_is_inpatient = FALSE)))
  dt <- pe_dictionary("v1")
  ty <- c(date = "DATE", integer = "INTEGER", double = "DOUBLE", flag = "BOOLEAN", text = "VARCHAR")
  put <- function(t, df) {
    d <- dt[dt$table == t, ]
    duckdb::duckdb_register(con, "_v", df)
    on.exit(duckdb::duckdb_unregister(con, "_v"))
    sel <- sprintf("%s::%s as %s", ifelse(d$column %in% names(df), d$column, "null"), ty[d$type], d$column)
    DBI::dbExecute(con, sprintf("create table std_%s as select %s from _v", t, paste(sel, collapse = ", ")))
  }
  put("medication_orders", data.frame(patient_id = "P1"))
  put("lab", data.frame(patient_id = "P1"))
  put("vitals", data.frame(
    patient_id = c("P1", "P1", "P1", "P2", "P2"),
    vitals_encounter_id = c("E2", "E2", NA, "E9", "E1"),   # E9 is not in the download; E1 is another patient's
    vitals_encounter_is_inpatient = c(FALSE, FALSE, NA, FALSE, TRUE),
    vitals_date = as.Date(c("2023-08-01", "2023-08-01", "2023-06-02", "2021-01-01", "2023-06-01")),
    vitals_weight_in_pounds = c(150, NA, 150, 150, 150)))
  .fc_small <- function(n) format(n, trim = TRUE)
  .fc_share <- function(num, den) paste0(num, "/", den)
  environment(builder_checks) <- environment()
  res <- builder_checks(con)
  s <- res$vitals_source
  n <- stats::setNames(s$vitals_rows, s$rows_from)
  expect_equal(n[["All vitals rows"]], "5")
  expect_equal(n[["Other outpatient encounter"]], "2")
  expect_equal(n[["No encounter link"]], "1")
  expect_equal(n[["Encounter not in the download, marked outpatient"]], "1")
  expect_equal(n[["Encounter not in the download, marked inpatient"]], "1")
  expect_equal(s$with_weight[s$rows_from == "Other outpatient encounter"], "1/2")
  e <- res$encounters_with_vitals
  expect_equal(e$with_a_vitals_row[e$encounters == "Inpatient encounter"], "0/1")
  expect_equal(e$with_a_vitals_row[e$encounters == "Other outpatient encounter"], "1/2")
  # every year here has under 11 patients, so none is named
  expect_equal(res$vitals_years$shifted_year, "(years with few patients)")
  expect_equal(res$vitals_years$vitals_rows, "5")
})

test_that("inpatient stops are placed relative to discharge, using the earlier date", {
  con <- mem_con()
  fixture_std(con, rbind(
    adm("E1", "P1", "2023-06-01", encounterdischargedate = as.Date("2023-06-10"), encounter_is_inpatient = TRUE),
    adm("E2", "P2", "2023-06-01", encounterdischargedate = as.Date("2023-06-10"), encounter_is_inpatient = TRUE)))
  dt <- pe_dictionary("v1")
  ty <- c(date = "DATE", integer = "INTEGER", double = "DOUBLE", flag = "BOOLEAN", text = "VARCHAR")
  put <- function(t, df) {
    d <- dt[dt$table == t, ]
    duckdb::duckdb_register(con, "_v", df)
    on.exit(duckdb::duckdb_unregister(con, "_v"))
    sel <- sprintf("%s::%s as %s", ifelse(d$column %in% names(df), d$column, "null"), ty[d$type], d$column)
    DBI::dbExecute(con, sprintf("create table std_%s as select %s from _v", t, paste(sel, collapse = ", ")))
  }
  put("lab", data.frame(patient_id = "P1", lab_encounter_id = "E7"))
  put("vitals", data.frame(patient_id = "P1"))
  put("medication_orders", data.frame(
    patient_id = c("P1", "P1", "P2", "P2"), medication_orders_encounter_id = c("E1", "E1", "E2", "E2"),
    medication_order_mode = "Inpatient", medication_name = "furosemide injection", medication_route = "Intravenous",
    medication_order_start_date = as.Date(c("2023-06-01", "2023-06-02", "2023-06-01", "2023-06-05")),
    # planned to day 4 but closed after discharge; stopped early; open-ended; cancelled
    medication_order_end_date = as.Date(c("2023-06-04", "2024-06-02", NA, "2023-06-08")),
    medication_order_discontinued_date = as.Date(c("2023-07-20", "2023-06-05", NA, "2023-06-04"))))
  .fc_small <- function(n) format(n, trim = TRUE)
  .fc_share <- function(num, den) paste0(num, "/", den)
  environment(builder_checks) <- environment()
  res <- builder_checks(con)
  d <- res$inpatient_stop_vs_discharge
  d <- d[d$drugs == "IV loop diuretics", ]
  at <- function(w, col) d[[col]][d$stop_falls == w]
  expect_equal(at("(orders)", "scheduled_end"), "3")
  expect_equal(at("before the discharge day", "earlier_of_the_two"), "2/3")
  expect_equal(at("31-364 days after", "discontinued"), "1/3")
  expect_equal(at("31-364 days after", "scheduled_end"), "1/3")
  expect_equal(at("no date", "earlier_of_the_two"), "1/3")
  l <- res$last_inpatient_stop
  l <- l[l$drugs == "IV loop diuretics", ]
  expect_equal(l$value[1:5], c("2", "1/2", "0/2", "0/2", "1/2"))
  k <- res$rows_by_encounter_kind
  expect_equal(k$rows_from[k$table == "lab"], "Encounter not in the download")
  expect_equal(k$rows_from[k$table == "medication_orders"], "Inpatient encounter")
})
