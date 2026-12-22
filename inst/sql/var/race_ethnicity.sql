-- race_ethnicity: one group per patient, as the NIS RACE field does (plan
-- M6): Hispanic ethnicity takes precedence over race. A non-Hispanic group
-- needs a recorded "not Hispanic"; an unknown ethnicity stays Unknown rather
-- than being counted as not Hispanic.
-- Needs: {{units}}, std_patients, std_patient_race. Produces: unit_id, value (varchar).
with eth as (
  select patient_id,
         bool_or(regexp_matches(upper(patient_ethnicity), 'HISPANIC|LATIN')
           and not regexp_matches(upper(patient_ethnicity), '^\s*(NOT|NON)')) as hispanic,
         bool_or(regexp_matches(upper(patient_ethnicity), 'HISPANIC|LATIN')
           and regexp_matches(upper(patient_ethnicity), '^\s*(NOT|NON)')) as not_hispanic
  from std_patients
  group by patient_id
),
race as (
  select patient_id,
         count(distinct patient_race_derived) > 1 or bool_or(contains(patient_race_derived, ',')) as multi,
         any_value(patient_race_derived) as race_raw
  from std_patient_race
  group by patient_id
)
select u.unit_id,
       case
         when coalesce(e.hispanic, false) then 'Hispanic'
         when not coalesce(e.not_hispanic, false) then 'Unknown'
         when r.multi then 'Non-Hispanic Other or Multiracial'
         when r.race_raw is null or r.race_raw ilike '%unknown%' or r.race_raw ilike '%declined%'
           or r.race_raw ilike '%unspecified%' then 'Unknown'
         when r.race_raw = 'White' then 'Non-Hispanic White'
         when r.race_raw = 'Black or African American' then 'Non-Hispanic Black'
         when r.race_raw = 'Asian' then 'Non-Hispanic Asian'
         else 'Non-Hispanic Other or Multiracial'
       end as value
from {{units}} u
left join eth e using (patient_id)
left join race r using (patient_id)
