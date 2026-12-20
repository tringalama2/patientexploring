-- demo_race: race group. More than one race (several rows, or a
-- comma-separated value) is Multiracial (dev spec 4.1 step 4).
-- Needs: {{units}}, std_patient_race. Produces: unit_id, value (varchar).
with race as (
  select patient_id,
         case when count(distinct patient_race_derived) > 1
                or bool_or(contains(patient_race_derived, ',')) then 'Multiracial'
              else any_value(patient_race_derived) end as race_raw
  from std_patient_race
  group by patient_id
)
select u.unit_id,
       case
         when race_raw = 'Multiracial' then 'Multiracial'
         when race_raw = 'White' then 'White'
         when race_raw = 'Black or African American' then 'Black'
         when race_raw = 'Asian' then 'Asian'
         when race_raw = 'American Indian or Alaska Native' then 'American Indian or Alaska Native'
         when race_raw = 'Native Hawaiian or Other Pacific Islander' then 'Native Hawaiian or Pacific Islander'
         when race_raw is null or race_raw ilike '%unknown%' or race_raw ilike '%declined%'
           or race_raw ilike '%unspecified%' then 'Unknown'
         else 'Other'
       end as value
from {{units}} u
left join race r using (patient_id)
