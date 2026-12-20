-- s_dx_base: each unit's baseline diagnosis codes, the input to every
-- comorbidity score (plan M3, decision 4). Two sources:
--   own stay: codes on the unit's admission, except its principal diagnosis
--     (AHRQ counts secondary diagnoses only), with their POA flags;
--   lookback: codes on the patient's other encounters that started in the
--     {{lookback}} days before T0 (design spec 6, screen 6); always count.
-- Each score applies its own POA rule on top.
-- Needs: s_units, d_admission_dx, std_diagnoses. Produces: TEMP TABLE s_dx_base.
create or replace temp table s_dx_base as
with own_stay as (
  select u.unit_id, x.icd10_norm as code, true as own_stay, x.poa_present, x.poa_no
  from s_units u
  join d_admission_dx x on x.encounter_id = u.encounter_id
  where not x.is_principal
),
lookback as (
  select distinct u.unit_id, d.icd10_norm as code, false as own_stay, true as poa_present, false as poa_no
  from s_units u
  join std_diagnoses d on d.patient_id = u.patient_id
  where d.diagnoses_encounter_id is distinct from u.encounter_id
    and d.diagnosis_start_date between u.t0 - {{lookback}} and u.t0 - 1
    and nullif(d.icd10_norm, '') is not null
)
select * from own_stay
union all
select * from lookback
