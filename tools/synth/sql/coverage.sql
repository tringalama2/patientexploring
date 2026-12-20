-- COVERAGE: {{k_cov}} per patient.
SELECT
  r AS rid,
  'C' || r::VARCHAR AS coverage_id,
  pat_id(r // {{k_cov}}) AS patient_id,
  enc_id((r // {{k_cov}}) * {{k_enc}} + r % {{k_enc}}) AS coverage_encounter_id,
  iso(enc_date((r // {{k_cov}}) * {{k_enc}} + r % {{k_enc}})) AS coverage_date,
  year(enc_date((r // {{k_cov}}) * {{k_enc}} + r % {{k_enc}}))::VARCHAR AS coverage_year,
  pick(r // {{k_cov}}, 'fin', ['Medicare', 'Medi-Cal', 'Medi-Cal', 'Commercial',
                       'Managed Care', 'Self-pay']) AS coverage_financial_class,
  -- benefit plan type: the field the insurance variable reads (Fresno check
  -- 18: financial class is almost always unspecified, this one isn't)
  pick(r, 'bpt', ['Medicare', 'Medicare', 'Medi-Cal', 'PPO', 'MCR MA', 'HMO',
                  '*Unspecified', '*Unspecified']) AS coverage_benefit_plan_product_type,
  pat_source(r // {{k_cov}}) AS data_source
FROM range({{n_patients}} * {{k_cov}}) t(r)
