-- MEDICATION_ORDERS: {{k_med}} per patient, plus (generator v5, new T5) per
-- CAP admission: a systemic steroid order on enc_steroid admissions dated
-- steroid_day(e) from admission (inpatient on the admission's encounter, or
-- outpatient for the -30 prevalent users); an inhaled glucocorticoid on day 0
-- for 10% (never counts); and on 5% of the others a cancelled steroid order
-- (start day 1, discontinued day 0: never counts). Generator v9 (T6): iron
-- orders on heart failure admissions (see the macros and the last block).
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
  NULL::VARCHAR AS medication_order_discontinued_date,
  pat_source(r // {{k_med}}) AS data_source
FROM range({{n_patients}} * {{k_med}}) t(r)
UNION ALL
SELECT
  -- rids stay contiguous: the writer cuts files by rid range
  {{n_patients}} * {{k_med}} + row_number() OVER (ORDER BY e, k) - 1 AS rid,
  'MOS' || (e * 3 + k)::VARCHAR AS medication_order_id,
  pat_id(enc_pat(e)) AS patient_id,
  enc_id(e) AS medication_orders_encounter_id,
  iso(enc_date(e) + d) AS medication_order_ordered_date,
  iso(enc_date(e) + d) AS medication_order_start_date,
  iso(enc_date(e) + d + 5) AS medication_order_end_date,
  year(enc_date(e) + d)::VARCHAR AS medication_ordered_year,
  pick(e, 'sterg', ['prednisone', 'methylprednisolone', 'dexamethasone', 'hydrocortisone']) AS medication_generic_name,
  CASE WHEN d < 0 THEN 'Outpatient' ELSE 'Inpatient' END AS medication_order_mode,
  CASE WHEN k = 1 THEN 'Inhalation' ELSE pick(e, 'sterr', ['Oral', 'Intravenous', 'ORAL', 'IV']) END AS medication_route,
  'GLUCOCORTICOIDS' AS medication_pharmaceutical_class,
  '0' AS medication_order_refills_written,
  CASE WHEN k = 2 THEN iso(enc_date(e) + d - 1) END AS medication_order_discontinued_date,
  pat_source(enc_pat(e)) AS data_source
FROM (
  SELECT e, 0 AS k, steroid_day(e) AS d FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_steroid(e)
  UNION ALL
  SELECT e, 1, 0 FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_cap(e) AND u(e, 'inh') < 0.10
  UNION ALL
  SELECT e, 2, 1 FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_cap(e) AND NOT enc_steroid(e) AND u(e, 'canc') < 0.05
) c
UNION ALL
SELECT
  {{n_patients}} * {{k_med}}
    + (SELECT count(*) FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_steroid(e))
    + (SELECT count(*) FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_cap(e) AND u(e, 'inh') < 0.10)
    + (SELECT count(*) FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_cap(e) AND NOT enc_steroid(e) AND u(e, 'canc') < 0.05)
    + row_number() OVER (ORDER BY e, k) - 1 AS rid,
  'MOI' || (e * 4 + k)::VARCHAR AS medication_order_id,
  pat_id(enc_pat(e)) AS patient_id,
  -- the clinic and prevalent-user decoys sit on the patient's next encounter
  enc_id(CASE WHEN k IN (2, 3) THEN e + 1 ELSE e END) AS medication_orders_encounter_id,
  iso(enc_date(e) + d) AS medication_order_ordered_date,
  iso(enc_date(e) + d) AS medication_order_start_date,
  iso(enc_date(e) + d + CASE WHEN k = 0 THEN 0 ELSE 90 END) AS medication_order_end_date,
  year(enc_date(e) + d)::VARCHAR AS medication_ordered_year,
  CASE WHEN k = 0 THEN pick(e, 'ivg', ['iron sucrose', 'ferric carboxymaltose', 'IRON SUCROSE'])
       ELSE pick(e, 'pog', ['ferrous sulfate', 'ferrous sulfate', 'ferrous gluconate']) END AS medication_generic_name,
  CASE WHEN k = 0 THEN 'Inpatient' ELSE 'Outpatient' END AS medication_order_mode,
  CASE WHEN k = 0 THEN 'Intravenous' ELSE 'Oral' END AS medication_route,
  'Iron Preparations' AS medication_pharmaceutical_class,
  '0' AS medication_order_refills_written,
  NULL::VARCHAR AS medication_order_discontinued_date,
  pat_source(enc_pat(e)) AS data_source
FROM (
  -- 0: IV iron on day 1 of the stay; 1: oral iron at discharge;
  -- 2: oral iron started at a clinic visit 10 days after discharge (never
  -- counts); 3: oral iron 30 days before admission (prevalent: washout)
  SELECT e, 0 AS k, 1 AS d FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_hf_iv(e) AND NOT enc_died(e)
  UNION ALL
  SELECT e, 1, hf_los(e) FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_hf_po(e) AND NOT enc_died(e)
  UNION ALL
  SELECT e, 2, hf_los(e) + 10 FROM range({{n_patients}} * {{k_enc}}) t(e)
    WHERE enc_hf(e) AND NOT enc_hf_iv(e) AND NOT enc_hf_po(e) AND u(e, 'hfclin') < 0.30
  UNION ALL
  SELECT e, 3, -30 FROM range({{n_patients}} * {{k_enc}}) t(e) WHERE enc_hf(e) AND u(e, 'hfprev') < 0.05
) h
