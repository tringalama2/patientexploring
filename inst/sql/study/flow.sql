-- s_flow: cumulative counts at each eligibility step, for the cohort flow
-- diagram and the live counts (design spec 7.1, dev spec 5.4).
-- Needs: s_cand, s_units. Produces: the steps' rows; compile_study() wraps
-- them into TEMP TABLE s_flow, numbering the steps 1, 2, 3 in order.
select 1 as step_order, 'Admissions with an index code' as step,
       count(*)::double as n_units, count(distinct patient_id)::double as n_patients
from s_cand
union all
select 2, 'Index code meets the cohort rule', count(*), count(distinct patient_id)
from s_cand where rule_ok
union all
select 3, '{{type_label}}', count(*), count(distinct patient_id)
from s_cand where rule_ok and type_ok
union all
select 4, 'Admitted in the study window', count(*), count(distinct patient_id)
from s_cand where rule_ok and type_ok and t0_ok
union all
select 5, 'Age in range', count(*), count(distinct patient_id)
from s_cand where rule_ok and type_ok and t0_ok and age_ok
union all
select 6, 'No exclusion diagnosis', count(*), count(distinct patient_id)
from s_cand where rule_ok and type_ok and t0_ok and age_ok and excl_ok
{{icu_step}}
{{last_step}}
