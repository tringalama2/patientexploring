-- los: length of stay in days (fractional where present; d_admissions).
-- Needs: {{units}}, d_admissions. Produces: unit_id, value (double).
select u.unit_id, a.los_days as value
from {{units}} u
join d_admissions a on a.encounter_id = u.encounter_id
