-- s_units: the study's units of analysis, one row per admission that passes
-- every eligibility step; for "index admission" only the patient's first
-- such admission (first inside the window, not first ever: design 4.1).
-- Needs: s_cand. Produces: TEMP TABLE s_units.
create or replace temp table s_units as
with ok as (
  select * from s_cand
  where rule_ok and type_ok and t0_ok and age_ok and excl_ok and icu_ok{{disch_filter}}
),
ranked as (
  select *, row_number() over (partition by patient_id order by t0, encounter_id) as rn
  from ok
)
select encounter_id as unit_id, patient_id, encounter_id, t0, discharge_date
from ranked
where {{index_filter}}
