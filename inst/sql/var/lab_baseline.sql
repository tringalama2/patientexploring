-- lab_baseline: the rule applied to the latest result of the custom lab set
-- {{codeset}} from {{lookback}} days before T0 through day 0 (the first result
-- of day 0, and not one collected after the first treatment order). Unknown
-- (NULL) when it wasn't measured, or when a result such as "<5" doesn't
-- settle the rule.
-- Needs: {{units}}, std_lab, std_medication_orders (treatment questions),
-- {{codeset}}. Produces: unit_id, value (boolean).
with {{lab_rows}}
select u.unit_id, {{lab_rule}} as value
from {{units}} u
left join base v using (unit_id)
