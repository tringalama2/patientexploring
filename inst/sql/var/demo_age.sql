-- demo_age: age at T0, capped at {{age_cap}} (PEDB records older ages as 90).
-- Needs: {{units}}, d_admissions. Produces: unit_id, value (double).
select u.unit_id, least(a.age_at_t0, {{age_cap}})::double as value
from {{units}} u
join d_admissions a on a.encounter_id = u.encounter_id
