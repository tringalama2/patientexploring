-- LAB: {{k_lab}} per patient. Written as 3 files (subset01labs.csv ..), the third
-- with its columns in a different order.
SELECT
  r AS rid,
  'L' || r::VARCHAR AS lab_id,
  pat_id(r // {{k_lab}}) AS patient_id,
  enc_id((r // {{k_lab}}) * {{k_enc}} + r % {{k_enc}}) AS lab_encounter_id,
  in_out(enc_inpt((r // {{k_lab}}) * {{k_enc}} + r % {{k_enc}})) AS lab_encounter_is_inpatient,
  iso(enc_date((r // {{k_lab}}) * {{k_enc}} + r % {{k_enc}})) AS lab_collection_date,
  iso(enc_date((r // {{k_lab}}) * {{k_enc}} + r % {{k_enc}})) AS lab_result_date,
  year(enc_date((r // {{k_lab}}) * {{k_enc}} + r % {{k_enc}}))::VARCHAR AS lab_collection_year,
  pick(r, 'loinc', ['2160-0', '718-7', '2951-2', '6690-2', '2524-7', '33762-6']) AS loinc_code,
  pick(r, 'loinc', ['Creatinine', 'Hemoglobin', 'Sodium', 'WBC', 'Lactate', 'NT-proBNP'])
    AS lab_common_name,
  pick(r, 'loinc', ['mg/dL', 'g/dL', 'mmol/L', 'K/uL', 'mmol/L', 'pg/mL']) AS lab_unit,
  round(0.5 + u(r, 'val') * 140, 1)::VARCHAR AS lab_value,
  CASE WHEN u(r, 'abn') < 0.15 THEN 'Abnormal' END AS lab_result_abnormal,
  'Final' AS lab_result_status,
  pat_source(r // {{k_lab}}) AS data_source
FROM range({{n_patients}} * {{k_lab}}) t(r)
