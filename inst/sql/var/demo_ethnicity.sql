-- demo_ethnicity: Ethnicity from std_patients; missing or unknown values become 'Unknown'.
-- Needs: {{units}}, std_patients. Produces: unit_id, value (varchar).
with p as (
  select patient_id, any_value(nullif(trim(patient_ethnicity), '')) as v
  from std_patients
  group by patient_id
)
select u.unit_id,
       case when p.v is null or upper(p.v) in ('UNKNOWN', '*UNSPECIFIED', 'UNSPECIFIED', 'UNKNOWN/DECLINED', 'DECLINED')
            then 'Unknown' else p.v end as value
from {{units}} u
left join p using (patient_id)
