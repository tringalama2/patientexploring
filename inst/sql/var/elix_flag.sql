-- elix_flag: TRUE when the unit has AHRQ Elixhauser measure {{measure}}
-- (s_elix, after POA rules and hierarchy). Never NULL.
-- Needs: {{units}}, s_elix. Produces: unit_id, value (boolean).
select u.unit_id,
       exists (select 1 from s_elix e where e.unit_id = u.unit_id and e.measure = '{{measure}}') as value
from {{units}} u
