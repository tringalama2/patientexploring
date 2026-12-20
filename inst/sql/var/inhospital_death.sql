-- inhospital_death: death during the index stay, from the discharge
-- disposition (d_admissions). A missing disposition stays unknown (NULL).
-- Needs: {{units}}, d_admissions. Produces: unit_id, value (boolean).
select u.unit_id, a.inhospital_death as value
from {{units}} u
join d_admissions a on a.encounter_id = u.encounter_id
