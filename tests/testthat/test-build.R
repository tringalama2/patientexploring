# build_analytic() and count_units() on hand-built std_* tables.


test_that("an index code set that matches nothing gives an empty cohort and a full flow", {
  con <- mem_con()
  setup(con, list(list(enc = adm("E1"), dx = dxrow("I10", poa = "Y"))))
  r <- run(con, t1_study())
  expect_equal(nrow(r$data), 0)
  expect_equal(nrow(r$flow), 7)
  expect_true(all(r$flow$n_units == 0))
})

test_that("index admission is the first in the window, not the first ever", {
  con <- mem_con()
  setup(con, list(pe_adm("E1", "P1", "2019-05-01"), pe_adm("E2", "P1", "2021-03-01"),
                  pe_adm("E3", "P1", "2022-03-01")))
  r <- run(con, t1_study())
  expect_equal(nrow(r$data), 1)
  expect_equal(r$data$t0, as.Date("2021-03-01"))
  expect_equal(r$flow$n_units, c(3, 3, 3, 2, 2, 2, 1))
  s <- t1_study(); s$unit <- "all_admissions"
  expect_equal(nrow(run(con, s)$data), 2)
  expect_equal(count_units(con, t1_study(), lib_load()), c(units = 1, patients = 1))
})

test_that("principal rule keeps only admissions whose principal is the index code", {
  con <- mem_con()
  setup(con, list(pe_adm("E1", "P1", "2021-03-01", princ = TRUE), pe_adm("E2", "P2", "2021-03-01"),
                  pe_adm("E3", "P3", "2021-03-01", poa = "N")))
  expect_equal(sort(run(con, t1_study())$data$patient_id), c("P1", "P2"))
  expect_equal(run(con, t1_study(dx_position = "principal"))$data$patient_id, "P1")
})

test_that("POA blank, exempt and U qualify; principal with POA = N qualifies for associations only (Steve, 2026-12-21)", {
  con <- mem_con()
  setup(con, list(pe_adm("E1", "P1", "2021-03-01", poa = NA), pe_adm("E2", "P2", "2021-03-01", poa = "U"),
                  pe_adm("E3", "P3", "2021-03-01", poa = "E"), pe_adm("E4", "P4", "2021-03-01", poa = "N", princ = TRUE),
                  pe_adm("E5", "P5", "2021-03-01", poa = "Y", princ = TRUE)))
  expect_equal(sort(run(con, t1_study())$data$patient_id), c("P1", "P2", "P3", "P5"))
  expect_equal(sort(run(con, t1_study(dx_position = "principal"))$data$patient_id), c("P4", "P5"))
  DBI::dbExecute(con, paste("create table std_medication_orders (patient_id varchar, medication_orders_encounter_id varchar,",
    "medication_order_mode varchar, medication_pharmaceutical_class varchar, medication_generic_name varchar,",
    "medication_route varchar, medication_order_start_date date, medication_order_discontinued_date date,",
    "medication_order_end_date date, medication_name varchar)"))
  b <- t5_study(); b$eligibility$index_codeset <- "pe_i26_v1"; b$eligibility$exclusions <- list()
  expect_equal(count_units(con, b, lib_load())[["units"]], 4)
  b$eligibility$dx_position <- "principal"
  expect_equal(count_units(con, b, lib_load())[["units"]], 1)
})

test_that("observation stays are left out unless asked for", {
  con <- mem_con()
  setup(con, list(pe_adm("E1", "P1", "2021-03-01", inpt = FALSE, obs = TRUE)))
  expect_equal(nrow(run(con, t1_study())$data), 0)
  s <- t1_study(); s$eligibility$include_observation <- TRUE
  expect_equal(nrow(run(con, s)$data), 1)
})

test_that("age bounds and the T0 upper bound by outcome horizon", {
  con <- mem_con()
  setup(con, list(pe_adm("E1", "P1", "2025-05-20"), pe_adm("E2", "P2", "2021-03-01")),
    patients = data.frame(patient_id = c("P1", "P2"), patient_birth_date = as.Date(c("1950-01-01", "2010-01-01"))))
  expect_equal(run(con, t1_study())$data$patient_id, "P1")
  expect_equal(nrow(run(con, t1_study("death_30d"))$data), 0)
  s <- t1_study(); s$eligibility$age_min <- 0L
  expect_equal(nrow(run(con, s)$data), 2)
})

test_that("insurance: admission row, then lookback row, then Unknown", {
  con <- mem_con()
  cov <- data.frame(
    patient_id = c("P1", "P1", "P2", "P2", "P3"),
    coverage_encounter_id = c("E1", "X1", "X2", "E2", "X3"),
    coverage_date = as.Date(c("2021-03-01", "2021-01-01", "2021-01-01", "2021-03-01", "2018-01-01")),
    coverage_benefit_plan_product_type = c("MCR MA", "PPO", "Medi-Cal", "*Unspecified", "PPO")
  )
  setup(con, list(pe_adm("E1", "P1", "2021-03-01"), pe_adm("E2", "P2", "2021-03-01"),
                  pe_adm("E3", "P3", "2021-03-01")), coverage = cov)
  r <- run(con, t1_study())
  expect_equal(r$data$insurance[order(r$data$patient_id)], c("Medicare", "Medi-Cal/Medicaid", "Unknown"))
  expect_equal(attr(r$data, "insurance_source"), c(admission = 1, lookback = 1, none = 1))
})

test_that("death_within ignores a death date before T0", {
  con <- mem_con()
  setup(con, list(pe_adm("E1", "P1", "2021-03-01"), pe_adm("E2", "P2", "2021-03-01"),
                  pe_adm("E3", "P3", "2021-03-01", encounter_discharge_disposition = "Deceased/Expired",
                         encounterdischargedate = as.Date("2021-03-05"))),
    patients = data.frame(patient_id = c("P1", "P2", "P3"), patient_birth_date = as.Date("1950-01-01"),
      patient_death_date = as.Date(c("2021-02-01", "2021-03-20", NA))))
  r <- run(con, t1_study("death_30d"))
  expect_equal(r$data$death_30d[order(r$data$patient_id)], c(FALSE, TRUE, TRUE))
})

test_that("readmit_within counts admissions after discharge only", {
  con <- mem_con()
  later <- adm("E9", pid = "P1", date = "2021-03-20")
  rows <- list(pe_adm("E1", "P1", "2021-03-01", encounterdischargedate = as.Date("2021-03-05")),
               pe_adm("E2", "P2", "2021-03-01", encounterdischargedate = as.Date("2021-03-05")),
               list(enc = later, dx = dxrow("I10", enc = "E9")),
               list(enc = adm("E8", pid = "P2", date = "2021-05-01"), dx = dxrow("I10", enc = "E8", pid = "P2")))
  setup(con, rows)
  r <- run(con, t1_study("readmit_30d"))
  expect_equal(r$data$readmit_30d[order(r$data$patient_id)], c(TRUE, FALSE))
})

test_that("dx_flag_baseline counts POA on the index stay and prior encounters only", {
  con <- mem_con()
  lib <- lib_load()
  lib$cirr <- list(id = "cirr", label = "Cirrhosis", kind = "binary", roles = c("covariate", "exposure_a"),
    window = list(start = -365L, end = 0L), template = "dx_flag_baseline",
    params = list(codeset = "test_cirr"), version = 1L)
  cs <- list(test_cirr = data.frame(code = "K74", code_type = "icd10", match = "prefix", description = "x"))
  rows <- list(
    pe_adm("E1", "P1", "2021-03-01"), pe_adm("E2", "P2", "2021-03-01"), pe_adm("E3", "P3", "2021-03-01"),
    list(enc = adm("E0", pid = "P3", date = "2020-01-01", inpt = FALSE),
         dx = dxrow("K74.60", "Encounter Diagnosis", start = "2020-01-01", enc = "E0", pid = "P3"))
  )
  rows[[1]]$dx <- rbind(rows[[1]]$dx, dxrow("K74.60", poa = "N", enc = "E1", pid = "P1"))
  rows[[2]]$dx <- rbind(rows[[2]]$dx, dxrow("K74.60", poa = "Y", enc = "E2", pid = "P2"))
  setup(con, rows)
  s <- t1_study(); s$covariates <- list("cirr")
  r <- build_analytic(con, s, lib, codesets = cs)
  expect_equal(r$data$cirr[order(r$data$patient_id)], c(FALSE, TRUE, FALSE))
})

test_that("temporary tables and registered code sets are cleaned up", {
  con <- mem_con()
  setup(con, list(pe_adm("E1", "P1", "2021-03-01")))
  run(con, t1_study())
  left <- DBI::dbGetQuery(con, "SELECT table_name FROM duckdb_tables() WHERE temporary")$table_name
  expect_length(left, 0)
  expect_false(any(grepl("^codeset_", DBI::dbListTables(con))))
})

test_that("a study with two exclusion sets compiles and runs (bug found 2026-12-21)", {
  s <- t1_study()
  s$eligibility$exclusions <- list("sepsis_v1", "cirrhosis_v1")
  sql <- compile_study(s, lib_load())
  expect_false(any(grepl("\n\\s*union", sub("create or replace.*", "", sql[["cand"]]))))
  r <- build_analytic(pe_test_con(), s, lib_load())
  expect_gt(nrow(r$data), 0)
})
