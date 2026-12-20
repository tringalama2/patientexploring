-- elix_count: number of AHRQ Elixhauser measures the unit has (0 to 38).
-- Needs: {{units}}, s_elix. Produces: unit_id, value (integer).
select u.unit_id, coalesce(n.k, 0)::integer as value
from {{units}} u
left join (select unit_id, count(*) as k from s_elix group by unit_id) n using (unit_id)
