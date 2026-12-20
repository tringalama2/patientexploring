# Spike Task 4 (throwaway), now run through the v1 study engine
# (build_analytic): Fresno patients' first inpatient admission with an I26.x
# (pulmonary embolism) code present on admission in any position (design 4.1
# default cohort rule), T0 in [PE_ENROLL_START, PE_DATA_END - 30 days], age
# >= 18 at T0 (capped at 90). The 30-day horizon comes from the study's
# outcome (death within 30 days). LOS and in-hospital death are joined from
# d_admissions for the spike's Table 1.

# The engine functions are internal to the package; the spike app loads the
# package with export_all = FALSE, so reach them through its namespace.
.pe_ns <- function() asNamespace("patientexploring")

spike_study <- function(index_codeset = "pe_i26_v1") {
  s <- .pe_ns()$study_new()
  s$title <- "Spike: PE admissions"
  s$eligibility$index_codeset <- index_codeset
  s$exposure$variable <- "admission_year"
  s$outcome$variable <- "death_30d"
  s$covariates <- list("age", "sex", "race", "ethnicity")
  s
}

#' Fixed spike cohort: one row per patient
#' @param con connection from pe_build_db()
#' @param study a study; the default is the PE spike study
#' @param codesets extra code sets (the bench passes an "any diagnosis" set)
spike_cohort <- function(con, study = spike_study(), codesets = list()) {
  ns <- .pe_ns()
  r <- ns$build_analytic(con, study, ns$lib_load(), codesets = codesets)
  df <- r$data
  if (nrow(df) == 0L) {
    return(tibble::tibble(patient_id = character(0), t0 = as.Date(character(0)), age = numeric(0),
      sex = character(0), race_group = character(0), ethnicity = character(0),
      los_days = numeric(0), inhospital_death = logical(0)))
  }
  duckdb::duckdb_register(con, "_spike_units", data.frame(unit_id = df$unit_id))
  on.exit(duckdb::duckdb_unregister(con, "_spike_units"), add = TRUE)
  adm <- DBI::dbGetQuery(con, "select a.encounter_id as unit_id, a.los_days,
                                      coalesce(a.inhospital_death, false) as inhospital_death
                               from d_admissions a join _spike_units u on u.unit_id = a.encounter_id")
  df <- merge(df, adm, by = "unit_id")
  tibble::tibble(
    patient_id = df$patient_id, t0 = df$t0, age = df$age, sex = df$sex,
    race_group = df$race, ethnicity = df$ethnicity, los_days = df$los_days,
    inhospital_death = df$inhospital_death
  )[order(df$patient_id), ]
}
