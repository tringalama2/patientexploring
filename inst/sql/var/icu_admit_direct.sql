-- icu_admit_direct: stays whose admitting unit is an ICU. They can't have an
-- ICU transfer, so a study with that outcome drops them (an at-risk step,
-- shown in the cohort flow). Needs: {{units}}, std_departments.
-- Slots: {{icu_regex}}, {{admit_type}}. Produces: unit_id.
select distinct u.unit_id
from {{units}} u
join std_departments dp on dp.departments_encounter_id = u.encounter_id
where upper(trim(dp.department_type)) = '{{admit_type}}'
  and regexp_matches(upper(dp.department_name), '{{icu_regex}}')
