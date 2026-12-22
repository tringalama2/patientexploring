-- readmit_cause: another inpatient admission starting in
-- (discharge, discharge + {{days}}] whose diagnosis is in {{codeset}}:
-- {{readmit_rule}}. Only CHS admissions are seen. An admission with no
-- principal diagnosis recorded counts as no. Unknown (NULL) when the study
-- admission's discharge date is missing.
-- Needs: {{units}}, d_admissions, d_admission_dx, {{codeset}}.
-- Produces: unit_id, value (boolean).
select u.unit_id,
       case when u.discharge_date is null then null
            else exists (
              select 1
              from d_admissions b
              join d_admission_dx x on x.encounter_id = b.encounter_id
              join {{codeset}} c on {{match_x}}
              where b.patient_id = u.patient_id
                and not b.is_observation
                and b.t0 > u.discharge_date
                and b.t0 <= u.discharge_date + {{days}}
                and {{readmit_rule}}
            ) end as value
from {{units}} u
