-- MEDICATION_ORDERS: {{k_med}} per patient.
SELECT
  r AS rid,
  'MO' || r::VARCHAR AS medication_order_id,
  pat_id(r // {{k_med}}) AS patient_id,
  enc_id((r // {{k_med}}) * {{k_enc}} + r % {{k_enc}}) AS medication_orders_encounter_id,
  iso(enc_date((r // {{k_med}}) * {{k_enc}} + r % {{k_enc}})) AS medication_order_ordered_date,
  iso(enc_date((r // {{k_med}}) * {{k_enc}} + r % {{k_enc}})) AS medication_order_start_date,
  iso(enc_date((r // {{k_med}}) * {{k_enc}} + r % {{k_enc}}) + 30) AS medication_order_end_date,
  year(enc_date((r // {{k_med}}) * {{k_enc}} + r % {{k_enc}}))::VARCHAR AS medication_ordered_year,
  pick(r, 'med', ['apixaban', 'heparin', 'metformin', 'lisinopril', 'atorvastatin',
                  'enoxaparin', 'furosemide', 'insulin glargine', 'prednisone',
                  'oxycodone']) AS medication_generic_name,
  pick(r, 'mode', ['Outpatient', 'Inpatient']) AS medication_order_mode,
  pick(r, 'route', ['Oral', 'Oral', 'Intravenous', 'Subcutaneous']) AS medication_route,
  pick(r, 'pcls', ['Anticoagulants', 'Antidiabetic', 'Cardiovascular', 'Analgesics'])
    AS medication_pharmaceutical_class,
  (floor(u(r, 'ref') * 4)::INTEGER)::VARCHAR AS medication_order_refills_written,
  pat_source(r // {{k_med}}) AS data_source
FROM range({{n_patients}} * {{k_med}}) t(r)
