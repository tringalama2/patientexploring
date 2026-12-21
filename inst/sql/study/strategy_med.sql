-- strategy_med: the pathway B arm for a medication strategy (plan M5b task 3).
-- treated = an inpatient order on the unit's own admission encounter whose
-- start date is in [T0, T0 + {{grace_days}}] and that matches {{treat_set}}
-- (class or generic name, and route when the set lists routes). A start date
-- before T0 (continued home medication) or missing never counts, nor does an
-- order discontinued before its start date (cancelled). The export holds
-- orders, not administrations: the methods say "ordered". Anyone first
-- ordered after the grace period stays untreated (intention to treat).
-- treated_day and died_in_grace work as in strategy.sql.
-- Needs: s_units, std_medication_orders, d_admissions, std_patients, {{treat_set}}.
-- Produces: unit_id, treated, treated_day, died_in_grace.
create or replace temp table s_var_strategy as
with q as (
  select m.patient_id, m.medication_orders_encounter_id as encounter_id,
         m.medication_order_start_date as start_date
  from std_medication_orders m
  where upper(trim(m.medication_order_mode)) = 'INPATIENT'
    and {{med_match}}
),
tx as (
  select u.unit_id, min(date_diff('day', u.t0, q.start_date)) as treated_day
  from s_units u
  join q on q.encounter_id = u.encounter_id and q.patient_id = u.patient_id
  where q.start_date >= u.t0
  group by u.unit_id
),
p as (
  select patient_id, min(patient_death_date) as death_date
  from std_patients
  group by patient_id
)
select u.unit_id,
       coalesce(tx.treated_day <= {{grace_days}}, false) as treated,
       tx.treated_day,
       (coalesce(a.inhospital_death, false) and a.discharge_date <= u.t0 + {{grace_days}})
         or coalesce(p.death_date >= u.t0 and p.death_date <= u.t0 + {{grace_days}}, false) as died_in_grace
from s_units u
join d_admissions a on a.encounter_id = u.encounter_id
left join tx on tx.unit_id = u.unit_id
left join p on p.patient_id = u.patient_id
