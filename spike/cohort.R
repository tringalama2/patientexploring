# Spike Task 4 (throwaway): one fixed cohort, so the platform can be timed
# end to end before the real study engine exists.
#
# Cohort: Fresno patients' first inpatient admission with an I26.x
# (pulmonary embolism) code present on admission in any position (design 4.1
# default cohort rule, read from d_admission_dx) whose admission date (T0)
# falls in [PE_ENROLL_START, PE_DATA_END - 30 days], age >= 18 at T0 (capped
# at 90). "First" means first such admission inside the window (design 4.1:
# T0 must be in the enrollment window; earlier history is lookback only).
# LOS and in-hospital death come from d_admissions (v1 milestone 1).

spike_cohort_sql <- function(pe_only = TRUE) {
  sql <- sprintf("
WITH pe_poa AS (
  SELECT DISTINCT encounter_id
  FROM d_admission_dx
  WHERE starts_with(icd10_norm, 'I26') AND poa_present
), admissions AS (
  SELECT a.patient_id, a.encounter_id, a.t0,
         a.los_days,
         coalesce(a.inhospital_death, false) AS inhospital_death
  FROM d_admissions a
  JOIN pe_poa USING (encounter_id)
  WHERE NOT a.is_observation
    AND a.t0 BETWEEN DATE '%s' AND DATE '%s'
), firsts AS (
  SELECT *, row_number() OVER (PARTITION BY patient_id ORDER BY t0, encounter_id) AS rn
  FROM admissions
), race AS (
  SELECT patient_id,
         CASE WHEN count(DISTINCT patient_race_derived) > 1
                OR bool_or(contains(patient_race_derived, ',')) THEN 'Multiracial'
              ELSE any_value(patient_race_derived) END AS race_raw
  FROM std_patient_race
  GROUP BY patient_id
), joined AS (
  SELECT f.patient_id, f.t0,
         floor(date_diff('day', p.patient_birth_date, f.t0) / 365.25)::INTEGER AS age_raw,
         p.patient_sex AS sex,
         r.race_raw,
         p.patient_ethnicity AS ethnicity,
         f.los_days, f.inhospital_death
  FROM firsts f
  JOIN std_patients p USING (patient_id)
  LEFT JOIN race r USING (patient_id)
  WHERE f.rn = 1
)
SELECT patient_id, t0,
       least(age_raw, %d) AS age,
       sex,
       CASE
         WHEN race_raw = 'Multiracial' THEN 'Multiracial'
         WHEN race_raw = 'White' THEN 'White'
         WHEN race_raw = 'Black or African American' THEN 'Black'
         WHEN race_raw = 'Asian' THEN 'Asian'
         WHEN race_raw = 'American Indian or Alaska Native' THEN 'American Indian or Alaska Native'
         WHEN race_raw = 'Native Hawaiian or Other Pacific Islander' THEN 'Native Hawaiian or Pacific Islander'
         WHEN race_raw IS NULL OR race_raw ILIKE '%%unknown%%' OR race_raw ILIKE '%%declined%%' THEN 'Unknown'
         ELSE 'Other'
       END AS race_group,
       ethnicity, los_days, inhospital_death
FROM joined
WHERE age_raw >= 18
ORDER BY patient_id
", format(PE_ENROLL_START), format(PE_DATA_END - 30), PE_AGE_CAP)
  # pe_only = FALSE drops the PE restriction (any inpatient admission); used
  # by tools/bench/ to get a 50,000-patient cohort for timing.
  if (!pe_only) sql <- sub("JOIN pe_poa USING (encounter_id)", "", sql, fixed = TRUE)
  sql
}

#' Fixed spike cohort: one row per patient
#' @param con connection from pe_build_db()
spike_cohort <- function(con) {
  df <- DBI::dbGetQuery(con, spike_cohort_sql())
  df$t0 <- as.Date(df$t0)
  tibble::as_tibble(df)
}
