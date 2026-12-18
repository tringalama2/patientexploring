-- DIAGNOSES: {{k_dx}} per encounter. Slot 0 is the visit primary diagnosis; on an
-- inpatient admission it is also the hospital principal problem.
-- Planted PE cohort: slot 0 of a PE admission is I26.x, flagged hospital
-- diagnosis + principal problem + present on admission.
-- Quirk: ~1% of diagnosis_start_date values are the 1899-12-31 sentinel.
SELECT
  r AS rid,
  'D' || r::VARCHAR AS diagnosis_id,
  'DK' || r::VARCHAR AS diagnosis_key,
  'DE' || r::VARCHAR AS diagnosis_event_key,
  pat_id(enc_pat(r // {{k_dx}})) AS patient_id,
  enc_id(r // {{k_dx}}) AS diagnoses_encounter_id,
  yn(enc_inpt(r // {{k_dx}})) AS diagnoses_encounter_is_inpatient,
  CASE WHEN enc_inpt(r // {{k_dx}}) THEN 'Hospital Encounter' ELSE 'Office Visit' END
    AS diagnoses_encounter_type,
  'Encounter Diagnosis' AS diagnosis_event_type,
  age_at(enc_pat(r // {{k_dx}}), enc_date(r // {{k_dx}}))::VARCHAR AS diagnosis_age,
  CASE WHEN u(r, 'sentinel') < 0.01 THEN '1899-12-31'
       ELSE iso(enc_date(r // {{k_dx}})) END AS diagnosis_start_date,
  year(enc_date(r // {{k_dx}}))::VARCHAR AS diagnosis_year,
  CASE WHEN r % {{k_dx}} = 0 AND enc_pe(r // {{k_dx}})
       THEN pick(r, 'pe', ['I26.99', 'I26.09', 'I26.92', 'I26.99'])
       ELSE pick(r, 'dx', ['I10', 'E11.9', 'J18.9', 'N17.9', 'I50.9', 'J44.1',
                           'A41.9', 'K70.30', 'N39.0', 'E78.5', 'F17.210',
                           'I48.91', 'Z79.01', 'K74.60', 'D64.9', 'R07.9'])
  END AS icd10_code,
  yn(enc_inpt(r // {{k_dx}})) AS diagnosis_hospital_diagnosis,
  yn(enc_inpt(r // {{k_dx}}) AND r % {{k_dx}} = 0) AS principal_problem_diagnosis,
  yn(r % {{k_dx}} = 0) AS visit_primary_diagnosis,
  CASE WHEN enc_inpt(r // {{k_dx}}) THEN
    CASE WHEN r % {{k_dx}} = 0 THEN 'Y' ELSE pick(r, 'poa', ['Y', 'Y', 'N', 'U']) END
  END AS diagnosis_present_on_admission,
  yn(u(r, 'chronic') < 0.3) AS diagnosis_chronic,
  yn(u(r, 'eddx') < 0.05) AS diagnosis_emergency_department_diagnosis,
  'Active' AS diagnosis_status,
  pick(r, 'dtype', ['Encounter', 'Problem List', 'Billing']) AS diagnosis_type,
  pat_source(enc_pat(r // {{k_dx}})) AS data_source
FROM range({{n_patients}} * {{k_enc}} * {{k_dx}}) t(r)
