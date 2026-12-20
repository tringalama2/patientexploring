-- elix_index: AHRQ Elixhauser index, the sum of {{weight}} over the unit's
-- measures (AHRQ CMR index program). 0 when the unit has none.
-- Needs: {{units}}, s_elix, {{elix_measures}}. Produces: unit_id, value (integer).
select u.unit_id, coalesce(s.w, 0)::integer as value
from {{units}} u
left join (
  select e.unit_id, sum(m.{{weight}}::integer) as w
  from s_elix e
  join {{elix_measures}} m using (measure)
  group by e.unit_id
) s using (unit_id)
