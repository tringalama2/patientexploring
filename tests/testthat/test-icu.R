# ICU transfer after admission (Steve, 2026-12-21): from the untimed units in
# PEDB DEPARTMENTS. Stays admitted straight to an ICU leave the cohort.

dept <- function(enc, name, type) {
  data.frame(departments_encounter_id = enc, department_name = name, department_type = type,
    stringsAsFactors = FALSE)
}

test_that("ICU unit names match ICUs (a spelled-out pediatric ICU too), not CVU, step-down, NICU or PICU", {
  icu <- c("4N ICU CRMC", "10W NEURO ICU CRMC", "1 ICU CCMC", "MICU", "CVICU FHSH", "CCU", "Medical Intensive Care", "4N PEDIATRIC ICU CRMC")
  not <- c("4S CVU CRMC", "CVU1 FHSH", "NICU CRMC", "PICU", "CPCU", "STEPDOWN", "5E MED SURG CRMC", "ICUP RECOVERY")
  expect_true(all(grepl(PE_ICU_UNIT_REGEX, toupper(icu), perl = TRUE)))
  expect_false(any(grepl(PE_ICU_UNIT_REGEX, toupper(not), perl = TRUE)))
})

test_that("icu_transfer: ward then ICU is TRUE, ward only FALSE, straight to ICU leaves the cohort, no rows unknown", {
  con <- mem_con()
  setup(con, list(
    pe_adm("E1", "P1", "2021-03-01"), pe_adm("E2", "P2", "2021-04-01"),
    pe_adm("E3", "P3", "2021-05-01"), pe_adm("E4", "P4", "2021-06-01"),
    pe_adm("E5", "P5", "2021-07-01")
  ))
  DBI::dbWriteTable(con, "std_departments", rbind(
    dept("E1", "5E MED SURG CRMC", "Admit"), dept("E1", "4N ICU CRMC", "Procedure"),
    dept("E1", "5E MED SURG CRMC", "Discharge"),
    dept("E2", "6W TELEMETRY CRMC", "Admit"), dept("E2", "4S CVU CRMC", "Procedure"),
    dept("E3", "4N ICU CRMC", "Admit"), dept("E3", "5E MED SURG CRMC", "Discharge"),
    dept("E5", "4N ICU CRMC", "Procedure") # no admitting unit
  ))
  s <- t1_study("icu_transfer")
  r <- run(con, s)
  v <- stats::setNames(r$data$icu_transfer, r$data$unit_id)
  expect_identical(unname(v[c("E1", "E2")]), c(TRUE, FALSE))
  expect_false("E3" %in% names(v))
  expect_true(is.na(v[["E4"]]))
  expect_true(is.na(v[["E5"]]))
  last <- r$flow[nrow(r$flow), ]
  expect_match(last$step, "Not admitted straight to the ICU")
  expect_equal(last$n_units, 4)
  expect_equal(r$flow$n_units[nrow(r$flow) - 1], 5)
  expect_equal(count_units(con, s, lib_load())[["units"]], 4)
})

test_that("icu_transfer runs on the tiny synthetic export, which has a departments file", {
  con <- pe_test_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  expect_gt(qdb(con, "select count(*) as n from std_departments")$n, 0)
  r <- run(con, t1_study("icu_transfer"))
  y <- r$data$icu_transfer
  # the tiny PE cohort is small (15 stays), so only check the outcome is known
  expect_true(all(!is.na(y)))
  expect_gt(qdb(con, "select count(*) as n from std_departments where department_type = 'Procedure'")$n, 0)
  expect_lt(r$flow$n_units[nrow(r$flow)], r$flow$n_units[nrow(r$flow) - 1])
})

test_that("an outcome's at_risk entry needs a template and a label", {
  lib <- lib_load()
  lib$icu_transfer$at_risk$label <- NULL
  expect_error(.lib_validate(lib), "at_risk needs a template")
})

icu_fixture <- function(con) {
  setup(con, list(
    pe_adm("E1", "P1", "2021-03-01"), pe_adm("E2", "P2", "2021-04-01"),
    pe_adm("E3", "P3", "2021-05-01")
  ))
  DBI::dbWriteTable(con, "std_departments", rbind(
    dept("E1", "4N ICU CRMC", "Admit"), dept("E1", "5E MED SURG CRMC", "Discharge"),
    dept("E2", "4S CVU CRMC", "Admit") # E3 has no department rows
  ))
}

test_that("icu_admit is a baseline covariate from the admitting unit; no rows is unknown", {
  con <- mem_con()
  icu_fixture(con)
  s <- t1_study()
  s$covariates <- list("icu_admit")
  r <- run(con, s)
  v <- stats::setNames(r$data$icu_admit, r$data$unit_id)
  expect_identical(unname(v[c("E1", "E2")]), c(TRUE, FALSE))
  expect_true(is.na(v[["E3"]]))
})

test_that("the ICU eligibility rule keeps ICU admissions only, or leaves them out, with its own flow step", {
  con <- mem_con()
  icu_fixture(con)
  s <- t1_study()
  s$eligibility$icu_admission <- "icu_only"
  r <- run(con, s)
  expect_equal(r$data$unit_id, "E1")
  expect_true("Admitted to the ICU" %in% r$flow$step)
  expect_equal(r$flow$step_order, seq_len(nrow(r$flow)))
  s$eligibility$icu_admission <- "no_icu"
  r <- run(con, s)
  expect_equal(r$data$unit_id, "E2") # unknown admitting unit (E3) can't be placed
  expect_true("Not admitted to the ICU" %in% r$flow$step)
  expect_true(study_validate(s, lib_load())$ok)
  s$eligibility$icu_admission <- "maybe"
  expect_match(study_validate(s, lib_load())$errors, "ICU admission", all = FALSE)
})

test_that("the methods say how ICU stays were handled", {
  s <- t1_study("icu_transfer")
  s$eligibility$icu_admission <- "no_icu"
  m <- out_methods(s, lib_load())
  expect_match(m, "admitting unit was an intensive care unit (ICU) were excluded", fixed = TRUE)
  expect_match(m, "carry no times", fixed = TRUE)
})
