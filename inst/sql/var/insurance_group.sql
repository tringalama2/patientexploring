-- insurance_group: insurance from coverage_benefit_plan_product_type
-- (financial class is almost always unspecified: Fresno check 18,
-- 2026-12-19). The admission's own coverage row first; else the patient's
-- latest specified row in the {{lookback}} days up to T0. Labels map through
-- the code set {{codeset}}; a specified but unmapped label is Self-pay/Other;
-- nothing at all is Unknown (kept as a category, not dropped).
-- Needs: {{units}}, std_coverage, {{codeset}}.
-- Produces: unit_id, value (varchar), source ('admission'|'lookback'|'none').
with map as (
  select upper(trim(label)) as label, "group" as grp from {{codeset}}
),
cov as (
  select u.unit_id,
         c.coverage_encounter_id = u.encounter_id as on_adm,
         c.coverage_date,
         upper(trim(c.coverage_benefit_plan_product_type)) as label
  from {{units}} u
  join std_coverage c on c.patient_id = u.patient_id
  where nullif(trim(c.coverage_benefit_plan_product_type), '') is not null
    and upper(trim(c.coverage_benefit_plan_product_type))
        not in ('*UNSPECIFIED', 'UNSPECIFIED', '*NOT APPLICABLE', 'NOT APPLICABLE')
    and (c.coverage_encounter_id = u.encounter_id
         or c.coverage_date between u.t0 - {{lookback}} and u.t0)
),
ranked as (
  select cov.unit_id, coalesce(m.grp, 'Self-pay/Other') as grp, cov.on_adm,
         row_number() over (
           partition by cov.unit_id
           order by cov.on_adm desc, cov.coverage_date desc nulls last, cov.label
         ) as rn
  from cov
  left join map m using (label)
)
select u.unit_id,
       coalesce(r.grp, 'Unknown') as value,
       case when r.on_adm then 'admission' when r.unit_id is not null then 'lookback' else 'none' end as source
from {{units}} u
left join ranked r on r.unit_id = u.unit_id and r.rn = 1
