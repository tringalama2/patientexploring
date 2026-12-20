-- dx_flag_baseline: TRUE when a code from {{codeset}} is (a) on the unit's
-- own admission and present on admission, or (b) on another encounter of the
-- patient that started in the {{lookback}} days before T0. A code first
-- recorded during the stay (not POA) is a complication, not a baseline
-- condition (design spec 4.1). Never NULL.
-- Needs: {{units}}, d_admission_dx, std_diagnoses, {{codeset}}.
-- Produces: unit_id, value (boolean).
with own as (
  select distinct u.unit_id
  from {{units}} u
  join d_admission_dx x on x.encounter_id = u.encounter_id
  join {{codeset}} c on {{match_x}}
  where x.poa_present
),
prior as (
  select distinct u.unit_id
  from {{units}} u
  join std_diagnoses d on d.patient_id = u.patient_id
  join {{codeset}} c on {{match_d}}
  where d.diagnoses_encounter_id is distinct from u.encounter_id
    and d.diagnosis_start_date between u.t0 - {{lookback}} and u.t0 - 1
)
select u.unit_id, (o.unit_id is not null or p.unit_id is not null) as value
from {{units}} u
left join own o using (unit_id)
left join prior p using (unit_id)
