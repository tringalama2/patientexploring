-- BILLING: one row per encounter, dated the encounter date (check 20: every
-- CPT billed on a Fresno admission carries the admission date). Generator v7 uses
-- the inpatient E/M and critical-care codes Steve listed (2026-12-21). v6
-- dropped the planted TAVR rows (TAVR removed, Steve 2026-12-21).
SELECT
  e AS rid,
  'BT' || e::VARCHAR AS billing_transaction_id,
  'BPK' || e::VARCHAR AS billingprocedurekey,
  pat_id(enc_pat(e)) AS patient_id,
  enc_id(e) AS billing_encounter_id,
  in_out(enc_inpt(e)) AS billing_encounter_is_inpatient,
  iso(enc_date(e)) AS billing_service_date,
  year(enc_date(e))::VARCHAR AS billing_year,
  age_at(enc_pat(e), enc_date(e))::VARCHAR AS billing_age,
  CASE WHEN enc_inpt(e) THEN pick(e, 'cpti', [
         '99221', '99222', '99223',          -- initial hospital inpatient/observation
         '99231', '99232', '99233',          -- subsequent
         '99234', '99235', '99236',          -- same-date admit/discharge
         '99238', '99239',                   -- discharge day management
         '99252', '99253', '99254', '99255', -- inpatient consultation
         '99291', '99292'])                  -- critical care (Steve, 2026-12-21)
       ELSE pick(e, 'cpto', ['99212', '99213', '99214', '93000', '36415']) END
    AS billing_procedure_code,
  CASE WHEN enc_inpt(e) THEN 'Hospital Encounter' ELSE 'Office Visit' END
    AS billing_encounter_type,
  pat_source(enc_pat(e)) AS data_source
FROM range({{n_patients}} * {{k_enc}}) t(e)
