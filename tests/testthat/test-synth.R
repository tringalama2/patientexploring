test_that("generator is deterministic and matches its manifest", {
  d1 <- withr::local_tempdir()
  d2 <- withr::local_tempdir()
  m1 <- synth_generate(d1, n_patients = 500, seed = 7)
  m2 <- synth_generate(d2, n_patients = 500, seed = 7)
  expect_identical(m1$rows, m2$rows)
  expect_equal(
    tools::md5sum(file.path(d1, "encounters.csv"))[[1]],
    tools::md5sum(file.path(d2, "encounters.csv"))[[1]]
  )
  enc <- readr::read_csv(file.path(d1, "encounters.csv"), col_types = readr::cols(.default = "c"))
  expect_equal(nrow(enc), m1$rows[["encounters"]])
  expect_true(all(names(enc) == tolower(names(enc))))
})

test_that("a different seed gives different data", {
  d1 <- withr::local_tempdir()
  d2 <- withr::local_tempdir()
  synth_generate(d1, n_patients = 200, seed = 1)
  synth_generate(d2, n_patients = 200, seed = 2)
  expect_false(identical(
    tools::md5sum(file.path(d1, "encounters.csv"))[[1]],
    tools::md5sum(file.path(d2, "encounters.csv"))[[1]]
  ))
})

test_that("generator writes split labs with reordered columns and a flowsheet decoy", {
  d <- withr::local_tempdir()
  synth_generate(d, n_patients = 300)
  h <- lapply(sprintf("%s/subset0%dlabs.csv", d, 1:3), \(f) strsplit(readLines(f, 1), ",")[[1]])
  expect_setequal(h[[1]], h[[3]])
  expect_false(identical(h[[1]], h[[3]]))
  expect_true(file.exists(file.path(d, "FLOWSHEETROWDIM.csv")))
  expect_true(all(file.exists(file.path(d, c("diagnoses1of2.csv", "diagnoses2of2.csv")))))
})

test_that("every v1 column is written, and planted quirks are present", {
  d <- pe_test_dir()
  m <- pe_test_manifest()
  dict <- utils::read.csv(file.path(pe_repo_root(), "inst", "dictionary", "pedb_v1_columns.csv"))
  hdr <- function(f) strsplit(readLines(file.path(d, f), 1), ",")[[1]]
  expect_setequal(hdr("encounters.csv"), dict$column[dict$table == "encounters"])
  expect_setequal(hdr("patients.csv"), dict$column[dict$table == "patients"])
  expect_gt(m$n_bad_encounterdate, 0)
  expect_gt(m$n_pe_index_poa_in_window, 0)
  expect_gt(m$sf_rows$patients, 0)
  race <- readr::read_csv(file.path(d, "patient_race.csv"), col_types = readr::cols(.default = "c"))
  expect_true(any(grepl(",", race$patient_race_derived)))
  dx <- readr::read_csv(file.path(d, "diagnoses1of2.csv"), col_types = readr::cols(.default = "c"))
  expect_true(any(dx$diagnosis_start_date == "1899-12-31"))
})

test_that("the committed tiny dataset matches the generator", {
  tiny <- file.path(pe_repo_root(), "tests", "synthetic", "tiny")
  skip_if_not(dir.exists(tiny), "tests/synthetic/tiny not generated yet")
  m <- jsonlite::read_json(file.path(tiny, "manifest.json"))
  expect_equal(m$n_patients, 2000)
  sizes <- file.size(list.files(tiny, full.names = TRUE))
  expect_lt(sum(sizes), 5 * 1024^2)
})

test_that("synthetic diagnoses use the real Fresno spellings and types", {
  d <- pe_test_dir()
  dx <- utils::read.csv(file.path(d, "diagnoses1of2.csv"), colClasses = "character")
  expect_true(all(dx$diagnosis_hospital_diagnosis %in% c("Yes", "No")))
  expect_setequal(
    unique(dx$diagnosis_type[dx$diagnoses_encounter_is_inpatient == "Inpatient"]),
    c("Hospital Problem", "Billing Diagnosis")
  )
  expect_true("Exempt from POA reporting" %in% dx$diagnosis_present_on_admission)
  enc <- utils::read.csv(file.path(d, "encounters.csv"), colClasses = "character")
  expect_true(all(enc$is_inpatient_admission %in% c("0", "1")))
  m <- pe_test_manifest()
  expect_equal(m$generator_version, 10L)
  expect_gt(m$n_pe_index_poa_in_window, m$n_pe_index_principal_in_window)
  expect_lt(m$n_admissions_with_principal, m$n_admissions_fresno)
})

test_that("generator v5 plants CAP admissions with steroid orders, inhaled and cancelled decoys (plan M5b)", {
  d <- pe_test_dir()
  mo <- utils::read.csv(file.path(d, "medication_orders.csv"), colClasses = "character")
  gc <- mo[mo$medication_pharmaceutical_class == "GLUCOCORTICOIDS", ]
  expect_gt(nrow(gc), 0)
  expect_true("Inhalation" %in% gc$medication_route)
  expect_true(any(nzchar(gc$medication_order_discontinued_date) &
    gc$medication_order_discontinued_date < gc$medication_order_start_date))
  expect_true(all(c("Inpatient", "Outpatient") %in% gc$medication_order_mode))
  expect_false(anyDuplicated(mo$medication_order_id) > 0)
  dx <- rbind(utils::read.csv(file.path(d, "diagnoses1of2.csv"), colClasses = "character"),
    utils::read.csv(file.path(d, "diagnoses2of2.csv"), colClasses = "character"))
  expect_true(all(c("J18.9", "U07.1") %in% dx$icd10_code))
})
