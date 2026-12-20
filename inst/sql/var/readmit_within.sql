-- readmit_within: another inpatient admission of the patient starting in
-- (discharge, discharge + {{days}}]. Only CHS admissions are seen. Unknown
-- (NULL) when the index discharge date is missing.
-- Needs: {{units}}, d_admissions. Produces: unit_id, value (boolean).
select u.unit_id,
       case when u.discharge_date is null then null
            else exists (
              select 1 from d_admissions b
              where b.patient_id = u.patient_id
                and not b.is_observation
                and b.t0 > u.discharge_date
                and b.t0 <= u.discharge_date + {{days}}
            ) end as value
from {{units}} u
