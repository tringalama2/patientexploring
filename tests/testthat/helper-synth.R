# Synthetic data for the tests: one tiny generated export per test session,
# in a temp folder whose name has a space and a non-ASCII character (spike
# review focus 5: "~/OneDrive - UCSF/PEDB exports/" style paths).
withr::with_envvar(
  c(PE_REPO_ROOT = pe_repo_root()),
  source(file.path(pe_repo_root(), "tools", "synth", "generate.R"), local = TRUE)
)

.synth_cache <- new.env()

pe_test_dir <- function() {
  if (is.null(.synth_cache$dir)) {
    d <- file.path(tempdir(), "pe data \u00e9 tiny")
    unlink(d, recursive = TRUE)
    dir.create(d)
    synth_generate(d, n_patients = 2000, seed = 42, profile = "light")
    .synth_cache$dir <- d
  }
  .synth_cache$dir
}
pe_test_manifest <- function() jsonlite::read_json(file.path(pe_test_dir(), "manifest.json"))
pe_test_con <- function() pe_build_db(pe_test_dir())

# A copy of the tiny export reshaped the way Steve's real Fresno export is laid
# out (Task 8, 2026-12-18): race folded into patients.csv (one row per race),
# UCSF-only patient columns present, every patient column repeated in
# coverage.csv, no data_source column on the lab files, patient-ID-only files
# used to split the export, and a PEDB table v1 does not use.
pe_real_shaped_dir <- function() {
  src <- pe_test_dir()
  d <- file.path(tempdir(), "pe real shaped \u00e9")
  unlink(d, recursive = TRUE)
  dir.create(file.path(d, "id_subsets"), recursive = TRUE)
  dir.create(file.path(d, "labs"))
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  rd <- function(f) sprintf("read_csv('%s', all_varchar = true)", normalizePath(file.path(src, f), winslash = "/"))
  out <- function(f) normalizePath(file.path(d, f), winslash = "/", mustWork = FALSE)
  cp <- function(sql, f) DBI::dbExecute(con, sprintf("COPY (%s) TO '%s' (HEADER, DELIMITER ',')", sql, out(f)))
  ucsf <- paste(sprintf("NULL AS %s", pe_dictionary("ignored")$column), collapse = ", ")
  cp(sprintf(
    "SELECT p.*, %s, r.patient_race, r.patient_race_derived FROM %s p LEFT JOIN %s r USING (patient_id, data_source)",
    ucsf, rd("patients.csv"), rd("patient_race.csv")
  ), "patients.csv")
  cp(sprintf(
    "SELECT p.*, c.* EXCLUDE (patient_id, data_source) FROM %s c JOIN %s p USING (patient_id)",
    rd("coverage.csv"), rd("patients.csv")
  ), "coverage.csv")
  for (f in c("subset01labs.csv", "subset02labs.csv", "subset03labs.csv")) {
    cp(sprintf("SELECT * EXCLUDE (data_source) FROM %s", rd(f)), file.path("labs", f))
  }
  for (f in setdiff(list.files(src, "\\.csv$"), c("patients.csv", "patient_race.csv", "coverage.csv", "subset01labs.csv", "subset02labs.csv", "subset03labs.csv"))) {
    file.copy(file.path(src, f), file.path(d, f))
  }
  cp(sprintf("SELECT patient_id FROM %s", rd("patients.csv")), "patient ids.csv")
  cp(sprintf("SELECT patient_id FROM %s LIMIT 100", rd("patients.csv")), "id_subsets/patient_ids_01.csv")
  writeLines(c("patient_id,allergen,allergy_id,allergy_status", "X,Y,1,Active"), file.path(d, "allergies.csv"))
  d
}

# A larger export for pathway B (plan M5b task 5): many CAP admissions with
# steroid orders (T5), enough of each arm in the enrollment window.
pe_t5_dir <- function() {
  if (is.null(.synth_cache$t5)) {
    d <- file.path(tempdir(), "pe data t5")
    unlink(d, recursive = TRUE)
    dir.create(d)
    synth_generate(d, n_patients = 60000, seed = 7, profile = "light",
      overrides = list(cap_rate = 0.9))
    .synth_cache$t5 <- d
  }
  .synth_cache$t5
}
pe_t5_con <- function() pe_build_db(pe_t5_dir())

# A heart failure export with IV and oral iron orders, for the comparison of
# two treatments (comparator_study()).
pe_hf_dir <- function() {
  if (is.null(.synth_cache$hf)) {
    d <- file.path(tempdir(), "pe data hf")
    unlink(d, recursive = TRUE)
    dir.create(d)
    synth_generate(d, n_patients = 40000, seed = 11, profile = "light",
      overrides = list(hf_rate = 0.5, cap_rate = 0, pe_rate = 0, sepsis_rate = 0, as_rate = 0))
    .synth_cache$hf <- d
  }
  .synth_cache$hf
}
pe_hf_con <- function() pe_build_db(pe_hf_dir())

# NIS-style studies (plan M6): hypothyroidism (T7) and hypertrophic
# cardiomyopathy (T8) admissions.
pe_nis_dir <- function() {
  if (is.null(.synth_cache$nis)) {
    d <- file.path(tempdir(), "pe data nis")
    unlink(d, recursive = TRUE)
    dir.create(d)
    synth_generate(d, n_patients = 40000, seed = 5, profile = "light",
      overrides = list(thy_rate = 0.5, hcm_rate = 1, cap_rate = 0, pe_rate = 0, sepsis_rate = 0, as_rate = 0))
    .synth_cache$nis <- d
  }
  .synth_cache$nis
}
pe_nis_con <- function() pe_build_db(pe_nis_dir())
