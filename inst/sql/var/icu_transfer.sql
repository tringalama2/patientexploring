-- icu_transfer: the stay reached an ICU after starting on a non-ICU unit
-- (Steve, 2026-12-21). PEDB DEPARTMENTS lists the units of a stay but not
-- when the patient was on each, so this is "ICU transfer at any time during
-- the stay": it can't say whether the move came before or after a treatment.
-- Stays admitted straight to an ICU are not at risk and leave the cohort
-- (icu_admit_direct). A stay with no department rows, or no admitting unit,
-- stays unknown (NULL).
-- Needs: {{units}}, std_departments. Slots: {{icu_regex}}, {{admit_type}}.
-- Produces: unit_id, value (boolean).
with d as (
  select dp.departments_encounter_id as encounter_id,
         upper(trim(dp.department_type)) = '{{admit_type}}' as is_admit,
         regexp_matches(upper(dp.department_name), '{{icu_regex}}') as is_icu
  from std_departments dp
  join {{units}} u on u.encounter_id = dp.departments_encounter_id
),
per as (
  select encounter_id,
         bool_or(is_admit) as has_admit,
         bool_or(is_admit and is_icu) as admit_icu,
         bool_or(not is_admit and is_icu) as later_icu
  from d
  group by encounter_id
)
select u.unit_id,
       case when p.has_admit and not p.admit_icu then coalesce(p.later_icu, false) end as value
from {{units}} u
left join per p on p.encounter_id = u.encounter_id
