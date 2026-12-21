-- DEPARTMENTS: the units of each encounter, untimed, as in the real Fresno
-- export (check 2026-12-21): one "Admit" row per admission, later units as
-- "Procedure" rows, the last unit as "Discharge". Unit names carry the unit
-- type ("4N ICU CRMC"); specialty is "Inpatient Unit" for wards and ICUs.
-- Admissions: 18% start in an ICU; of the rest, 8% (20% with CAP) move to an
-- ICU later. Outpatient visits are left out to keep the tiny set small.
WITH enc AS (
  SELECT e, enc_inpt(e) AS inpt,
         enc_inpt(e) AND u(e, 'icu0') < 0.18 AS icu_admit,
         u(e, 'icu1') < CASE WHEN enc_cap(e) THEN 0.20 ELSE 0.08 END AS icu_later
  FROM range({{n_patients}} * {{k_enc}}) t(e)
),
rows AS (
  SELECT e, 1 AS k, 'Admit' AS dtype,
         CASE WHEN icu_admit THEN pick(e, 'icuu', ['4N ICU CRMC', '10W NEURO ICU CRMC', '1 ICU CCMC'])
              ELSE pick(e, 'ward', ['5E MED SURG CRMC', '6W TELEMETRY CRMC', '4S CVU CRMC', '3 MED CCMC']) END AS dname
  FROM enc WHERE inpt
  UNION ALL
  SELECT e, 2, 'Procedure', pick(e, 'icuu2', ['4N ICU CRMC', '1 ICU CCMC'])
  FROM enc WHERE inpt AND NOT icu_admit AND icu_later
  UNION ALL
  SELECT e, 3, 'Discharge', pick(e, 'wardd', ['5E MED SURG CRMC', '6W TELEMETRY CRMC'])
  FROM enc WHERE inpt
)
SELECT
  (row_number() OVER (ORDER BY e, k) - 1) AS rid,
  'D' || (hash(dname) % 100000)::VARCHAR AS department_id,
  dname AS department_name,
  CASE WHEN dtype IS NULL THEN 'Clinic' ELSE 'Inpatient Unit' END AS department_specialty,
  dtype AS department_type,
  CASE WHEN dtype IS NULL THEN 'Office Visit' ELSE 'Hospital Encounter' END AS departments_encounter_type,
  in_out(dtype IS NOT NULL) AS departments_encounter_is_inpatient,
  enc_id(e) AS departments_encounter_id,
  pat_id(enc_pat(e)) AS patient_id,
  pat_source(enc_pat(e)) AS data_source
FROM rows
