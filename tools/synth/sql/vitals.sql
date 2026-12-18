-- VITALS: {{k_vit}} per patient.
SELECT
  r AS rid,
  pat_id(r // {{k_vit}}) AS patient_id,
  enc_id((r // {{k_vit}}) * {{k_enc}} + r % {{k_enc}}) AS vitals_encounter_id,
  iso(enc_date((r // {{k_vit}}) * {{k_enc}} + r % {{k_enc}})) AS vitals_date,
  year(enc_date((r // {{k_vit}}) * {{k_enc}} + r % {{k_enc}}))::VARCHAR AS vitals_year,
  (95 + floor(u(r, 'sbp') * 80)::INTEGER)::VARCHAR AS vitals_systolic_blood_pressure,
  (55 + floor(u(r, 'dbp') * 45)::INTEGER)::VARCHAR AS vitals_diastolic_blood_pressure,
  round(17 + u(r, 'bmi') * 25, 1)::VARCHAR AS vitals_bmi,
  round(1800 + u(r, 'wt') * 2400, 0)::VARCHAR AS vitals_weight_in_ounces,
  pat_source(r // {{k_vit}}) AS data_source
FROM range({{n_patients}} * {{k_vit}}) t(r)
