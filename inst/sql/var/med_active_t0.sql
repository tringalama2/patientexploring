-- med_active_t0: TRUE when an outpatient prescription for the custom set
-- {{codeset}} was running at admission: it started before T0 and stops on or
-- after T0 (the earlier of its scheduled end and discontinued date). One with
-- no stop date counts for {{lookback}} days. When nothing is found the answer is
-- FALSE only if the download covers that history; otherwise unknown (NULL).
-- Needs: {{units}}, std_medication_orders, s_reach, {{codeset}}.
-- Produces: unit_id, value (boolean).
with hit as (
  select distinct u.unit_id
  from {{units}} u
  join std_medication_orders m on m.patient_id = u.patient_id
  where {{active_at_t0}}
    and {{med_match}}
)
select u.unit_id,
       case when h.unit_id is not null then true
            when {{reach_ok}} then false end as value
from {{units}} u
cross join s_reach r
left join hit h using (unit_id)
