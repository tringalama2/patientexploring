-- charlson_score: sum of {{weight}} over the unit's Charlson conditions
-- (after the hierarchy). 0 when the unit has none.
-- Needs: {{units}}, s_charlson, {{charlson_weights}}. Produces: unit_id, value (integer).
select u.unit_id, coalesce(s.w, 0)::integer as value
from {{units}} u
left join (
  select c.unit_id, sum(w.{{weight}}::integer) as w
  from s_charlson c
  join {{charlson_weights}} w using (condition)
  group by c.unit_id
) s using (unit_id)
