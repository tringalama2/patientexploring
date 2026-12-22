-- DIAGNOSES: {{k_dx}} per encounter, shaped like the real Fresno export (spike
-- Task 8, runs 1-4).
-- Inpatient admission: slot 0 is a Hospital Problem row (no POA), flagged
-- principal problem on ~70% of admissions (enc_princ); the other slots are
-- Billing Diagnosis rows carrying the POA labels the real export uses.
-- Outpatient encounters: Encounter Diagnosis or Problem List rows, no POA.
-- Planted PE admission: slot 0 and slot 1 both I26.x; slot 1 billed with
-- POA Yes, or No on hospital-acquired PE (enc_pe_hac, never principal).
-- Secondary PE (enc_pe2): slot 2 billed I26.99 POA Yes.
-- Repeated principal (enc_princ2): slot 2 is a second flagged Hospital
-- Problem starting one day later.
-- Sepsis admission (enc_sepsis): slots 0 and 1 A41.9, billed POA Yes; slot
-- 2 K74.60 POA Yes on cirrhosis admissions (enc_cirrh), else E78.5.
-- Aortic stenosis (enc_as): slots 0 and 1 I35.0, billed POA Yes.
-- CAP (enc_cap): slots 0 and 1 J18.9, billed POA Yes; slot 2 U07.1 POA Yes
-- on COVID-19 admissions (enc_covid).
-- Heart failure (enc_hf, T6): slots 0 and 1 I50.x or I11.0, billed POA Yes;
-- slot 2 E61.1 (iron deficiency), D50.9 (anemia) or E78.5, POA Yes.
-- Hypothyroidism (enc_thy, T7): slots 0 and 1 E03.5 or E03.9, billed POA Yes.
-- Hypertrophic cardiomyopathy (enc_hcm, T8): slots 0 and 1 I42.1 or I42.2,
-- billed POA Yes; slot 2 I50.9 (POA Yes, or No when it arose in hospital) or
-- I25.2.
-- Background codes exclude sepsis, cirrhosis, aortic stenosis and pneumonia
-- (generator v5 swapped background J18.9 for R05.9) so the
-- planted T2/T3 cohorts and effects are exact.
-- Quirk: ~1% of Billing/outpatient diagnosis_start_date values are the
-- 1899-12-31 sentinel.
WITH d AS (
  SELECT r, r // {{k_dx}} AS e, r % {{k_dx}} AS s FROM range({{n_patients}} * {{k_enc}} * {{k_dx}}) t(r)
), x AS (
  SELECT r, e, s, enc_inpt(e) AS inpt,
    CASE
      WHEN NOT enc_inpt(e) THEN pick(r, 'otype', ['Encounter Diagnosis', 'Problem List'])
      WHEN s = 0 OR (s = 2 AND enc_princ2(e)) THEN 'Hospital Problem'
      ELSE 'Billing Diagnosis'
    END AS dtype,
    CASE
      WHEN enc_hf(e) AND s IN (0, 1) THEN pick(e, 'hfdx', ['I50.9', 'I50.22', 'I50.32', 'I11.0'])
      WHEN enc_hf(e) AND s = 2 THEN CASE WHEN enc_hf_idef(e) THEN 'E61.1' WHEN enc_hf_anem(e) THEN 'D50.9' ELSE 'E78.5' END
      WHEN enc_pe(e) AND s IN (0, 1) THEN pick(e, 'pe', ['I26.99', 'I26.09', 'I26.92', 'I26.99'])
      WHEN enc_pe2(e) AND s = 2 THEN 'I26.99'
      WHEN enc_sepsis(e) AND s IN (0, 1) THEN 'A41.9'
      WHEN enc_sepsis(e) AND s = 2 THEN CASE WHEN enc_cirrh(e) THEN 'K74.60' ELSE 'E78.5' END
      WHEN enc_as(e) AND s IN (0, 1) THEN 'I35.0'
      WHEN enc_cap(e) AND s IN (0, 1) THEN 'J18.9'
      WHEN enc_covid(e) AND s = 2 THEN 'U07.1'
      WHEN enc_thy(e) AND s IN (0, 1) THEN CASE WHEN enc_myx(e) THEN 'E03.5' ELSE 'E03.9' END
      WHEN enc_hcm(e) AND s IN (0, 1) THEN pick(e, 'hcmdx', ['I42.1', 'I42.2'])
      WHEN enc_hcm(e) AND s = 2 THEN CASE WHEN enc_hcm_hf(e) OR enc_hcm_hf_hac(e) THEN 'I50.9' ELSE 'I25.2' END
      ELSE pick(r, 'dx', ['I10', 'E11.9', 'R05.9', 'N17.9', 'I50.9', 'J44.1',
                          'K21.9', 'M54.50', 'N39.0', 'E78.5', 'F17.210',
                          'I48.91', 'Z79.01', 'G47.33', 'D64.9', 'R07.9'])
    END AS code,
    enc_inpt(e) AND ((s = 0 AND enc_princ(e)) OR (s = 2 AND enc_princ2(e))) AS princ
  FROM d
)
SELECT
  r AS rid,
  'D' || r::VARCHAR AS diagnosis_id,
  'DK' || r::VARCHAR AS diagnosis_key,
  'DE' || r::VARCHAR AS diagnosis_event_key,
  pat_id(enc_pat(e)) AS patient_id,
  enc_id(e) AS diagnoses_encounter_id,
  in_out(inpt) AS diagnoses_encounter_is_inpatient,
  CASE WHEN inpt THEN 'Hospital Encounter' ELSE 'Office Visit' END AS diagnoses_encounter_type,
  'Encounter Diagnosis' AS diagnosis_event_type,
  age_at(enc_pat(e), enc_date(e))::VARCHAR AS diagnosis_age,
  CASE WHEN dtype = 'Hospital Problem' AND s = 2 THEN iso(enc_date(e) + 1)
       WHEN dtype = 'Hospital Problem' THEN iso(enc_date(e))
       WHEN u(r, 'sentinel') < 0.01 THEN '1899-12-31'
       ELSE iso(enc_date(e)) END AS diagnosis_start_date,
  year(enc_date(e))::VARCHAR AS diagnosis_year,
  code AS icd10_code,
  yesno(inpt) AS diagnosis_hospital_diagnosis,
  yesno(princ) AS principal_problem_diagnosis,
  yesno(s = 0) AS visit_primary_diagnosis,
  CASE WHEN dtype <> 'Billing Diagnosis' THEN NULL
       WHEN enc_pe(e) AND s = 1 THEN CASE WHEN enc_pe_hac(e) THEN 'No' ELSE 'Yes' END
       WHEN enc_pe2(e) AND s = 2 THEN 'Yes'
       WHEN (enc_sepsis(e) OR enc_as(e) OR enc_cap(e) OR enc_hf(e)) AND s = 1 THEN 'Yes'
       WHEN enc_hf(e) AND s = 2 THEN 'Yes'
       WHEN (enc_thy(e) OR enc_hcm(e)) AND s = 1 THEN 'Yes'
       WHEN enc_hcm(e) AND s = 2 THEN CASE WHEN enc_hcm_hf_hac(e) THEN 'No' ELSE 'Yes' END
       WHEN (enc_sepsis(e) OR enc_as(e) OR enc_covid(e)) AND s = 2 THEN 'Yes'
       ELSE pick(r, 'poa', ['Yes', 'Yes', 'Yes', 'No', 'Unknown', 'Clinically Undetermined',
                            'Exempt from POA reporting', '*Not Applicable'])
  END AS diagnosis_present_on_admission,
  yesno(u(r, 'chronic') < 0.3) AS diagnosis_chronic,
  yesno(u(r, 'eddx') < 0.05) AS diagnosis_emergency_department_diagnosis,
  'Active' AS diagnosis_status,
  dtype AS diagnosis_type,
  pat_source(enc_pat(e)) AS data_source
FROM x
