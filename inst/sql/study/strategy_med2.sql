-- strategy_med2: the pathway B arm when the comparison group is a second
-- medication (an active comparator) or time zero is the discharge date
-- (plan M7). treated = an order matching the intervention's set in the
-- treatment window (the tx step: within the grace period of admission, or
-- during the stay for time zero at discharge). A unit with orders from both
-- strategies counts as the intervention (call 1); one with neither was
-- dropped before (received step). treated_day is the first order's day from
-- admission. died_in_grace is false at discharge: everyone was alive then.
-- Needs: s_units, std_medication_orders, d_admissions, std_patients.
-- Produces: unit_id, treated, treated_day, died_in_grace.
create or replace temp table s_var_strategy as
with tx as (
{{treat_hits}}
),
p as (
  select patient_id, min(patient_death_date) as death_date
  from std_patients
  group by patient_id
)
select u.unit_id,
       tx.unit_id is not null as treated,
       tx.day as treated_day,
       {{grace_death}} as died_in_grace
from s_units u
join d_admissions a on a.encounter_id = u.encounter_id
left join tx on tx.unit_id = u.unit_id
left join p on p.patient_id = u.patient_id
