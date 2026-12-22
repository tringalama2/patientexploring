-- death_after_discharge: a recorded death date in (discharge, discharge +
-- {{days}}], for time zero at discharge (plan M7). Unknown (NULL) for a
-- patient who died in hospital (no follow-up after discharge) or with no
-- discharge date. Deaths outside CHS Epic may be missed (design spec 4.1).
-- Needs: {{units}}, d_admissions, std_patients. Produces: unit_id, value.
with p as (
  select patient_id, min(patient_death_date) as death_date
  from std_patients
  group by patient_id
)
select u.unit_id,
       case when coalesce(a.inhospital_death, false) or u.discharge_date is null then null
            else coalesce(p.death_date > u.discharge_date and p.death_date <= u.discharge_date + {{days}}, false) end as value
from {{units}} u
join d_admissions a on a.encounter_id = u.encounter_id
left join p on p.patient_id = u.patient_id
