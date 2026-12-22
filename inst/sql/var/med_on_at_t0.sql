-- med_on_at_t0: patients with an outpatient prescription for the custom set
-- running at admission. They can't newly start the drug, so a study with that
-- outcome drops them (an at-risk step, shown in the cohort flow).
-- Needs: {{units}}, std_medication_orders. Produces: unit_id.
select distinct u.unit_id
from {{units}} u
join std_medication_orders m on m.patient_id = u.patient_id
where {{active_at_t0}}
  and {{med_match}}
