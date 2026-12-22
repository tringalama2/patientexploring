-- age_group: age at T0 in the bands NIS papers often use (plan M6). Levels
-- match the library entry's `levels`. Unknown age is NULL.
-- Needs: {{units}}, d_admissions. Produces: unit_id, value (text).
select u.unit_id,
       case when a.age_at_t0 < 18 then 'Under 18'
            when a.age_at_t0 < 45 then '18 to 44'
            when a.age_at_t0 < 65 then '45 to 64'
            when a.age_at_t0 < 80 then '65 to 79'
            when a.age_at_t0 >= 80 then '80 and over' end as value
from {{units}} u
join d_admissions a on a.encounter_id = u.encounter_id
