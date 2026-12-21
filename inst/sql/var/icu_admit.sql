-- icu_admit: the stay's admitting unit is an ICU (PEDB DEPARTMENTS, the one
-- "Admit" row; Steve 2026-12-21). Known at admission, so usable as a
-- covariate or exposure. No admitting-unit row = unknown (NULL).
-- Needs: {{units}}, std_departments. Slots: {{icu_regex}}, {{admit_type}}.
-- Produces: unit_id, value (boolean).
with a as (
  select dp.departments_encounter_id as encounter_id,
         bool_or(regexp_matches(upper(dp.department_name), '{{icu_regex}}')) as is_icu
  from std_departments dp
  join {{units}} u on u.encounter_id = dp.departments_encounter_id
  where upper(trim(dp.department_type)) = '{{admit_type}}'
  group by 1
)
select u.unit_id, a.is_icu as value
from {{units}} u
left join a on a.encounter_id = u.encounter_id
