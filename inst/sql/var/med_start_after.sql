-- med_start_after: TRUE when the first order for the custom set {{codeset}}
-- after admission starts on day {{from_day}} or later, up to {{window_end}}. An
-- order that started before day {{from_day}} came before the outcome window, so
-- the outcome is unknown (NULL) for that patient, as it is when the end of the
-- window is not recorded. Patients already taking the drug at admission leave
-- the cohort first (med_on_at_t0).
-- Needs: {{units}}, std_medication_orders, {{codeset}}.
-- Produces: unit_id, value (boolean).
with o as (
  select u.unit_id,
         min(date_diff('day', u.t0, m.medication_order_start_date)) as first_day,
         bool_or(m.medication_order_start_date >= u.t0 + {{from_day}}
           and m.medication_order_start_date <= {{window_end}} and {{mode_rule}}) as in_window
  from {{units}} u
  join std_medication_orders m on m.patient_id = u.patient_id
  where m.medication_order_start_date >= u.t0
    and {{med_match}}
  group by u.unit_id
)
select u.unit_id,
       case when {{window_end}} is null or o.first_day < {{from_day}} then null
            else coalesce(o.in_window, false) end as value
from {{units}} u
left join o using (unit_id)
