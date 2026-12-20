-- PATIENTS: one row per patient.
SELECT
  p AS rid,
  pat_id(p) AS patient_id,
  'MRN' || lpad(p::VARCHAR, 8, '0') AS patient_mrn,
  iso(pat_birth(p)) AS patient_birth_date,
  least(age_at(p, DATE '2025-05-31'), 90)::VARCHAR AS patient_age,
  CASE WHEN u(p, 'dead') < 0.03
       THEN iso(DATE '2015-01-01' + floor(u(p, 'deathd') * 3800)::INTEGER) END
    AS patient_death_date,
  pick(p, 'sex', ['Female', 'Male', 'Female', 'Male', 'Unknown']) AS patient_sex,
  pick(p, 'eth', ['Hispanic or Latino', 'Not Hispanic or Latino',
                  'Not Hispanic or Latino', 'Unknown']) AS patient_ethnicity,
  pick(p, 'eth', ['Hispanic or Latino', 'Not Hispanic or Latino',
                  'Not Hispanic or Latino', 'Unknown/Declined']) AS patient_ethnicity_derived,
  pick(p, 'lang', ['English', 'English', 'English', 'Spanish', 'Hmong', 'Punjabi'])
    AS patient_preferred_language,
  pick(p, 'mar', ['Single', 'Married', 'Divorced', 'Widowed']) AS patient_marital_status,
  pick(p, 'smk', ['Never', 'Former', 'Current Every Day', 'Unknown'])
    AS patient_smoking_status,
  CASE WHEN u(p, 'dead') < 0.03 THEN 'Deceased' ELSE 'Alive' END AS patient_status,
  b01(u(p, 'race_multi') < 0.03) AS patient_is_multiracial,
  'PCP' || (hash(p, {{seed}}, 'pcp') % 500)::VARCHAR AS patient_primary_care_providerkey,
  pat_source(p) AS data_source
FROM range({{n_patients}}) t(p)
