-- ENCOUNTERS: {{k_enc}} per patient, ~8% inpatient admissions.
-- Quirk: ~0.1% of encounterdate values are 'N/A'.
SELECT
  e AS rid,
  enc_id(e) AS encounter_id,
  'EK' || e::VARCHAR AS encounterkey,
  'VK' || e::VARCHAR AS visitkey,
  pat_id(enc_pat(e)) AS patient_id,
  CASE WHEN enc_bad_date(e) THEN 'N/A' ELSE iso(enc_date(e)) END AS encounterdate,
  CASE WHEN enc_inpt(e) THEN iso(enc_date(e) + enc_los(e)) END AS encounterdischargedate,
  CASE WHEN enc_inpt(e) THEN iso(enc_date(e)) END AS encounter_hospital_admission_date,
  CASE WHEN enc_inpt(e) THEN 'H' || e::VARCHAR END AS hospital_admission_id,
  age_at(enc_pat(e), enc_date(e))::VARCHAR AS encounter_age,
  CASE WHEN enc_inpt(e) THEN 'Hospital Encounter'
       ELSE pick(e, 'etype', ['Office Visit', 'Office Visit', 'Telephone',
                              'Hospital Encounter', 'Lab', 'Refill']) END AS encounter_type,
  CASE WHEN enc_inpt(e) THEN 'Inpatient' END AS encounter_admission_patient_class,
  CASE WHEN enc_inpt(e) THEN pick(e, 'asrc', ['Home', 'Home', 'Transfer', 'SNF']) END
    AS encounter_admission_source,
  CASE WHEN enc_inpt(e) THEN pick(e, 'atype', ['Emergency', 'Emergency', 'Elective', 'Urgent']) END
    AS encounter_admission_type,
  CASE WHEN enc_inpt(e) THEN 'Confirmed' END AS encounter_admissionconfirmationstatus,
  CASE WHEN enc_inpt(e) THEN lpad(floor(u(e, 'atime') * 24)::VARCHAR, 2, '0') || ':00' END
    AS encounter_admission_time,
  CASE WHEN enc_died(e) THEN 'Expired'
       WHEN enc_hf_hospice(e) THEN 'Hospice - Medical Facility'
       WHEN enc_inpt(e) THEN pick(e, 'disp', ['Home or Self Care', 'Home or Self Care',
                                             'Home-Health Care Svc', 'Skilled Nursing Facility',
                                             'Left Against Medical Advice'])
  END AS encounter_discharge_disposition,
  CASE WHEN enc_inpt(e) THEN lpad(floor(u(e, 'dtime') * 24)::VARCHAR, 2, '0') || ':00' END
    AS encounter_discharge_time,
  CASE WHEN enc_pe(e) THEN pick(e, 'drg', ['175', '176'])
       WHEN enc_inpt(e) THEN pick(e, 'drg', ['871', '872', '291', '292', '190', '194', '683', '392'])
  END AS encounter_drg_code,
  CASE WHEN enc_inpt(e) THEN 'MS-DRG' END AS encounter_drg_type,
  CASE WHEN enc_inpt(e) THEN pick(e, 'svc', ['Medicine', 'Medicine', 'Cardiology', 'Surgery', 'ICU']) END
    AS encounter_hospitalservice,
  b01(enc_inpt(e)) AS encounter_is_inpatient,
  b01(u(e, 'walkin') < 0.02) AS encounter_is_walk_in,
  enc_los(e)::VARCHAR AS encounter_los_in_days,
  CASE WHEN enc_inpt(e) THEN CASE WHEN NOT enc_los_fract_na(e) THEN enc_los_fract(e)::VARCHAR END END
    AS encounter_los_in_fract_days,
  CASE WHEN NOT enc_inpt(e) THEN (10 + floor(u(e, 'vlen') * 50)::INTEGER)::VARCHAR END
    AS visit_length_in_minutes,
  pick(e, 'vtype', ['Follow Up', 'New Patient', 'Annual', 'Acute']) AS visit_type,
  b01(u(e, 'bill') < 0.05) AS is_derived_from_billing,
  b01(enc_inpt(e) OR u(e, 'ed') < 0.06) AS is_ed_visit,
  b01(enc_inpt(e)) AS is_hospital_admission,
  b01(NOT enc_inpt(e) AND u(e, 'hov') < 0.05) AS is_hospital_outpatient_visit,
  b01(enc_inpt(e)) AS is_inpatient_admission,
  b01(NOT enc_inpt(e) AND u(e, 'obs') < 0.01) AS is_observation,
  b01(NOT enc_inpt(e) AND u(e, 'f2f') < 0.6) AS is_outpatient_face_to_face_visit,
  b01(NOT enc_inpt(e) AND u(e, 'snf') < 0.005) AS is_skilled_nursing_facility_visit,
  pat_source(enc_pat(e)) AS data_source
FROM range({{n_patients}} * {{k_enc}}) t(e)
