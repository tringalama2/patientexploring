-- med_lookback: TRUE when any order for the custom set {{codeset}}, inpatient or
-- outpatient, started in the {{lookback}} days before T0. When nothing is found
-- the answer is FALSE only if the download covers that history; otherwise
-- unknown (NULL).
-- Needs: {{units}}, std_medication_orders, s_reach, {{codeset}}.
-- Produces: unit_id, value (boolean).
with hit as (
  select distinct u.unit_id
  from {{units}} u
  join std_medication_orders m on m.patient_id = u.patient_id
  where m.medication_order_start_date between u.t0 - {{lookback}} and u.t0 - 1
    and {{med_match}}
)
select u.unit_id,
       case when h.unit_id is not null then true
            when {{reach_ok}} then false end as value
from {{units}} u
cross join s_reach r
left join hit h using (unit_id)
