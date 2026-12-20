-- death_within: death within {{days}} days after T0: died in hospital before
-- day {{days}}, or a recorded death date in (T0, T0 + {{days}}]. A death date
-- at or before T0 (date-shift noise) does not count. Deaths outside CHS Epic
-- may be missed (design spec 4.1).
-- Needs: {{units}}, d_admissions, std_patients. Produces: unit_id, value.
with p as (
  select patient_id, min(patient_death_date) as death_date
  from std_patients
  group by patient_id
)
select u.unit_id,
       (coalesce(a.inhospital_death, false)
          and (a.discharge_date is null or a.discharge_date <= u.t0 + {{days}}))
       or coalesce(p.death_date > u.t0 and p.death_date <= u.t0 + {{days}}, false) as value
from {{units}} u
join d_admissions a on a.encounter_id = u.encounter_id
left join p on p.patient_id = u.patient_id
