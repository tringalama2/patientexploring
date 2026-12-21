-- d_admission_dx: one row per admission and ICD-10 code (design spec 4.1).
-- Needs: d_admissions, std_diagnoses (icd10_norm, poa_code).
-- Produces: d_admission_dx. Slots: {{poa_present}} = POA codes that count as
-- present on admission (Y, W, E); {{poa_not_present}} = N, U;
-- {{poa_elig_no}} = N, the only code that fails the qualifying-diagnosis rule.
-- poa_not_no: the code qualifies as present on admission for eligibility: a
-- row has a POA code other than N, or no row of the code has any POA code.
-- A code is present on admission when any of its rows on the admission has a
-- present code; one N row does not cancel a Y row.
create or replace table d_admission_dx as
select d.diagnoses_encounter_id as encounter_id,
       a.patient_id,
       d.icd10_norm,
       coalesce(bool_or(d.poa_code in {{poa_present}}), false) as poa_present,
       coalesce(bool_or(d.poa_code in {{poa_not_present}}), false) as poa_no,
       coalesce(bool_or(d.poa_code is not null and d.poa_code not in {{poa_elig_no}}), false)
         or bool_and(d.poa_code is null) as poa_not_no,
       coalesce(a.principal_dx = d.icd10_norm, false) as is_principal
from std_diagnoses d
join d_admissions a on a.encounter_id = d.diagnoses_encounter_id
where nullif(d.icd10_norm, '') is not null
group by d.diagnoses_encounter_id, a.patient_id, d.icd10_norm, a.principal_dx
order by a.patient_id, d.diagnoses_encounter_id;
