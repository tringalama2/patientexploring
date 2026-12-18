-- PROCEDURE_ORDERS: {{k_proc}} per patient, each on one of the patient's encounters.
SELECT
  r AS rid,
  'PO' || r::VARCHAR AS procedure_order_id,
  'POK' || r::VARCHAR AS procedureorderkey,
  pat_id(r // {{k_proc}}) AS patient_id,
  enc_id((r // {{k_proc}}) * {{k_enc}} + r % {{k_enc}}) AS procedure_orders_encounter_id,
  iso(enc_date((r // {{k_proc}}) * {{k_enc}} + r % {{k_enc}})) AS procedure_order_date,
  year(enc_date((r // {{k_proc}}) * {{k_enc}} + r % {{k_enc}}))::VARCHAR AS procedure_order_year,
  pick(r, 'proc', ['71046', '93306', '71275', '80053', '85025', '93000']) AS procedure_cpt_code,
  pick(r, 'proc', ['XR CHEST 2 VIEWS', 'ECHO TTE COMPLETE', 'CT ANGIO CHEST',
                   'CMP', 'CBC W DIFF', 'ECG 12 LEAD']) AS procedure_name,
  pick(r, 'pcat', ['Imaging', 'Cardiology', 'Lab']) AS procedure_category,
  'Completed' AS procedure_status,
  pat_source(r // {{k_proc}}) AS data_source
FROM range({{n_patients}} * {{k_proc}}) t(r)
