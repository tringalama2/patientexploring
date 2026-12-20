-- d_admissions: one row per inpatient admission or observation stay
-- (design spec 4.1, dev spec 4.2).
-- Needs: std_encounters, std_patients, std_diagnoses (icd10_norm).
-- Produces: d_admissions. Slots: {{death}} = SQL list of death dispositions
-- (upper case); {{death_unknown}} = dispositions meaning "not recorded".
-- Principal diagnosis (design 4.1, Steve 2026-12-19): the admission's
-- Hospital Problem row flagged principal problem; if several, the latest
-- start date, ties broken by the smallest code. No such row = no principal.
create or replace table d_admissions as
with enc as (
  select patient_id, encounter_id, hospital_admission_id,
         encounterdate as t0, encounterdischargedate as discharge_date,
         coalesce(is_observation, false) and not coalesce(is_inpatient_admission, false) as is_observation,
         encounter_age, encounter_los_in_fract_days, encounter_los_in_days,
         encounter_discharge_disposition, encounter_drg_code
  from std_encounters
  where (coalesce(is_inpatient_admission, false) or coalesce(is_observation, false))
    and encounterdate is not null
),
birth as (
  select patient_id, min(patient_birth_date) as birth_date
  from std_patients
  group by patient_id
),
flagged as (
  select d.diagnoses_encounter_id as encounter_id, d.icd10_norm,
         row_number() over (
           partition by d.diagnoses_encounter_id
           order by d.diagnosis_start_date desc nulls last, d.icd10_norm
         ) as rn,
         count(*) over (partition by d.diagnoses_encounter_id) as n_rows
  from std_diagnoses d
  join enc on enc.encounter_id = d.diagnoses_encounter_id
  where d.diagnosis_type = 'Hospital Problem'
    and d.principal_problem_diagnosis
    and nullif(d.icd10_norm, '') is not null
),
principal as (
  select encounter_id, icd10_norm as principal_dx, n_rows::integer as n_principal_rows
  from flagged
  where rn = 1
)
select enc.patient_id, enc.encounter_id, enc.hospital_admission_id,
       enc.t0, enc.discharge_date, enc.is_observation,
       coalesce(floor(date_diff('day', birth.birth_date, enc.t0) / 365.25)::integer,
                enc.encounter_age) as age_at_t0,
       year(enc.t0)::integer as admission_year,
       coalesce(enc.encounter_los_in_fract_days, enc.encounter_los_in_days::double) as los_days,
       case when enc.encounter_los_in_fract_days is not null then 'fractional'
            when enc.encounter_los_in_days is not null then 'whole_days' end as los_source,
       enc.encounter_discharge_disposition as discharge_disposition,
       case when enc.encounter_discharge_disposition is null
              or upper(trim(enc.encounter_discharge_disposition)) in {{death_unknown}} then null
            else upper(trim(enc.encounter_discharge_disposition)) in {{death}} end as inhospital_death,
       enc.encounter_drg_code as drg_code,
       principal.principal_dx,
       coalesce(principal.n_principal_rows, 0)::integer as n_principal_rows
from enc
left join birth using (patient_id)
left join principal using (encounter_id)
order by enc.patient_id, enc.t0;
