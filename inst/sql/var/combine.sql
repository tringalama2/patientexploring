-- combine: "any of" or "all of" other definitions in the study, in three-valued
-- logic: an unknown part leaves the answer unknown (NULL) unless another part
-- settles it. `early`: the parts that were already met before counting started
-- would by themselves meet the combination; value is then NULL.
-- Needs: {{units}} and each part's own table. Produces: unit_id, value (boolean),
-- early (boolean).
select u.unit_id, case when {{combine_early}} then null else {{combine_expr}} end as value,
       {{combine_early}} as early
from {{units}} u
{{combine_joins}}
