-- s_cand: every admission carrying an index code, with one flag per
-- eligibility step (design spec 4.1 and 6, screen 2).
-- Needs: d_admissions, d_admission_dx, the registered code set table
-- {{index_set}}, and the exclusion code sets (the excl CTE below);
-- std_departments when the study limits on ICU admission (icu_ok);
-- std_encounters and the admission type mapping for non-elective only (atype_ok).
-- Produces: TEMP TABLE s_cand.
create or replace temp table s_cand as
with coded as (
  select x.encounter_id,
         bool_or(x.poa_not_no) as any_poa,
         bool_or(x.is_principal) as any_principal,
         bool_or(x.is_principal and x.poa_not_no) as any_principal_poa
  from d_admission_dx x
  join {{index_set}} c on {{match_x}}
  group by x.encounter_id
),
excl as (
  {{excl_sql}}
)
select a.patient_id, a.encounter_id, a.t0, a.discharge_date,
       {{rule_expr}} as rule_ok,
       ({{include_obs}} or not a.is_observation) as type_ok,
       (a.t0 between date '{{t0_min}}' and date '{{t0_max}}' and {{followup}}) as t0_ok,
       coalesce(a.age_at_t0 between {{age_min}} and {{age_max}}, false) as age_ok,
       a.encounter_id not in (select encounter_id from excl where encounter_id is not null) as excl_ok,
       {{icu_expr}} as icu_ok{{atype_col}}{{also_col}}{{disch_col}}
from d_admissions a
join coded using (encounter_id)
{{icu_join}}{{atype_join}}
