-- strategy: the pathway B arm for each unit (plan M5 task 1, design spec 6
-- screen 4). treated = a {{treat_set}} procedure billed with a service date in
-- [T0, T0 + {{grace_days}}] (any encounter of the patient). Anyone first
-- treated after the grace period stays untreated (intention to treat).
-- treated_day = days from T0 to the first such procedure on or after T0
-- (NULL if none); it checks the arm rule and is never exported.
-- died_in_grace = in-hospital death with discharge, or a recorded death date,
-- in [T0, T0 + {{grace_days}}]; the grace-period sensitivity analysis drops
-- these units (Steve, 2026-12-20).
-- Needs: s_units, std_billing, d_admissions, std_patients, {{treat_set}}.
-- Produces: unit_id, treated, treated_day, died_in_grace.
create or replace temp table s_var_strategy as
with tx as (
  select u.unit_id, min(date_diff('day', u.t0, b.billing_service_date)) as treated_day
  from s_units u
  join std_billing b on b.patient_id = u.patient_id
  join {{treat_set}} c on {{match_b}}
  where b.billing_service_date >= u.t0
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
