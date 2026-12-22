-- combine: "any of" or "all of" other definitions in the study, in three-valued
-- logic: an unknown part leaves the answer unknown (NULL) unless another part
-- settles it.
-- Needs: {{units}} and each part's own table. Produces: unit_id, value (boolean).
select u.unit_id, {{combine_expr}} as value
from {{units}} u
{{combine_joins}}
