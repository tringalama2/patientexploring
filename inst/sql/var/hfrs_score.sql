-- hfrs_score: Hospital Frailty Risk Score (Gilbert 2018). 0 when none.
-- Needs: {{units}}, s_hfrs. Produces: unit_id, value (double).
select u.unit_id, coalesce(h.score, 0)::double as value
from {{units}} u
left join s_hfrs h using (unit_id)
