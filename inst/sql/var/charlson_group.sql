-- charlson_group: the Charlson score (see charlson_score.sql) as 0, 1, 2 and
-- 3 or more (plan M6). Levels match the library entry's `levels`.
-- Needs: {{units}}, s_charlson, {{charlson_weights}}. Produces: unit_id, value (text).
with score as (
  select c.unit_id, sum(w.{{weight}}::integer) as w
  from s_charlson c
  join {{charlson_weights}} w using (condition)
  group by c.unit_id
)
select u.unit_id,
       case when coalesce(s.w, 0) >= 3 then '3 or more' else coalesce(s.w, 0)::integer::varchar end as value
from {{units}} u
left join score s using (unit_id)
