# T5 compiles to the same SQL as last time

    Code
      cat(compile_study(tavr_study(), lib_load()), sep = "\n\n")
    Output
      -- s_cand: every admission carrying an index code, with one flag per
      -- eligibility step (design spec 4.1 and 6, screen 2).
      -- Needs: d_admissions, d_admission_dx, the registered code set table
      -- codeset_aortic_stenosis_v1, and the exclusion query select null::varchar as encounter_id where false.
      -- Produces: TEMP TABLE s_cand.
      create or replace temp table s_cand as
      with coded as (
        select x.encounter_id,
               bool_or(x.poa_not_no) as any_poa,
               bool_or(x.is_principal) as any_principal,
               bool_or(x.is_principal and x.poa_not_no) as any_principal_poa
        from d_admission_dx x
        join codeset_aortic_stenosis_v1 c on ((c.match = 'prefix' and starts_with(x.icd10_norm, c.code)) or (c.match = 'exact' and x.icd10_norm = c.code))
        group by x.encounter_id
      ),
      excl as (
        select null::varchar as encounter_id where false
      )
      select a.patient_id, a.encounter_id, a.t0, a.discharge_date,
             coded.any_poa as rule_ok,
             (false or not a.is_observation) as type_ok,
             (a.t0 between date '2020-06-01' and date '2025-03-02' and true) as t0_ok,
             coalesce(a.age_at_t0 between 18 and 999, false) as age_ok,
             a.encounter_id not in (select encounter_id from excl where encounter_id is not null) as excl_ok
      from d_admissions a
      join coded using (encounter_id)
      
      -- s_units: the study's units of analysis, one row per admission that passes
      -- every eligibility step; for "index admission" only the patient's first
      -- such admission (first inside the window, not first ever: design 4.1).
      -- Needs: s_cand. Produces: TEMP TABLE s_units.
      create or replace temp table s_units as
      with ok as (
        select * from s_cand
        where rule_ok and type_ok and t0_ok and age_ok and excl_ok
      ),
      ranked as (
        select *, row_number() over (partition by patient_id order by t0, encounter_id) as rn
        from ok
      )
      select encounter_id as unit_id, patient_id, encounter_id, t0, discharge_date
      from ranked
      where rn = 1
      
      create or replace temp table s_units_all as select * from s_units
      
      -- new_user: pathway B keeps new users only (dev spec 4.5, Ray 2003): drop a
      -- unit whose patient had a codeset_tavr_cpt_v1 procedure billed in the
      -- 365 days before T0. s_units_all keeps the cohort before this
      -- step for the flow diagram.
      -- Needs: s_units_all (a copy of s_units), std_billing, codeset_tavr_cpt_v1. Produces: s_units.
      create or replace temp table s_units as
      select u.*
      from s_units_all u
      where not exists (
        select 1 from std_billing b
        join codeset_tavr_cpt_v1 c on ((c.match = 'prefix' and starts_with(upper(trim(b.billing_procedure_code)), c.code)) or (c.match = 'exact' and upper(trim(b.billing_procedure_code)) = c.code))
        where b.patient_id = u.patient_id
          and b.billing_service_date >= u.t0 - 365
          and b.billing_service_date < u.t0
      )
      
      -- s_flow: cumulative counts at each eligibility step, for the cohort flow
      -- diagram and the live counts (design spec 7.1, dev spec 5.4).
      -- Needs: s_cand, s_units. Produces: TEMP TABLE s_flow.
      create or replace temp table s_flow as
      select 1 as step_order, 'Admissions with an index code' as step,
             count(*)::double as n_units, count(distinct patient_id)::double as n_patients
      from s_cand
      union all
      select 2, 'Index code meets the cohort rule', count(*), count(distinct patient_id)
      from s_cand where rule_ok
      union all
      select 3, 'Inpatient admission', count(*), count(distinct patient_id)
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
      union all
      select 7, 'First qualifying admission per patient', count(*), count(distinct patient_id)
      from s_units_all
      union all
      select 8, 'New users: no treatment in the 365 days before admission', count(*), count(distinct patient_id)
      from s_units
      
      -- s_dx_base: each unit's baseline diagnosis codes, the input to every
      -- comorbidity score (plan M3, decision 4). Two sources:
      --   own stay: codes on the unit's admission, except its principal diagnosis
      --     (AHRQ counts secondary diagnoses only), with their POA flags;
      --   lookback: codes on the patient's other encounters that started in the
      --     365 days before T0 (design spec 6, screen 6); always count.
      -- Each score applies its own POA rule on top.
      -- Needs: s_units, d_admission_dx, std_diagnoses. Produces: TEMP TABLE s_dx_base.
      create or replace temp table s_dx_base as
      with own_stay as (
        select u.unit_id, x.icd10_norm as code, true as own_stay, x.poa_present, x.poa_no
        from s_units u
        join d_admission_dx x on x.encounter_id = u.encounter_id
        where not x.is_principal
      ),
      lookback as (
        select distinct u.unit_id, d.icd10_norm as code, false as own_stay, true as poa_present, false as poa_no
        from s_units u
        join std_diagnoses d on d.patient_id = u.patient_id
        where d.diagnoses_encounter_id is distinct from u.encounter_id
          and d.diagnosis_start_date between u.t0 - 365 and u.t0 - 1
          and nullif(d.icd10_norm, '') is not null
      )
      select * from own_stay
      union all
      select * from lookback
      
      -- s_elix: AHRQ Elixhauser Comorbidity Software Refined v2025.1 measures per
      -- unit, following the AHRQ mapping program: combined labels count toward
      -- each of their measures; POA-required measures count from the own stay
      -- only when present on admission; CBVD has its own rule; then the AHRQ
      -- hierarchy (e.g. complicated diabetes replaces uncomplicated).
      -- Needs: s_dx_base, codeset_elix_ahrq_v2025, codeset_elix_ahrq_v2025_measures. Produces: TEMP TABLE s_elix.
      create or replace temp table s_elix as
      with hits as (
        select b.unit_id, e.label, b.own_stay, b.poa_present, b.poa_no
        from s_dx_base b
        join codeset_elix_ahrq_v2025 e on b.code = e.code
      ),
      expanded as (
        select h.*, m.measure, m.poa_required::int as poa_required, m.rule
        from hits h
        join codeset_elix_ahrq_v2025_measures m on list_contains(string_split(m.maps_from, ';'), h.label)
      ),
      standard as (
        select distinct unit_id, measure
        from expanded
        where rule = 'standard' and (not own_stay or poa_required = 0 or poa_present)
      ),
      cbvd as (
        -- AHRQ: CBVD on admission, or a CBVD sequela when no CBVD code on the stay
        -- was marked not present on admission.
        select unit_id, 'CBVD' as measure
        from expanded
        where rule = 'cbvd'
        group by unit_id
        having bool_or(label = 'CBVD_POA' and (not own_stay or poa_present))
            or (not bool_or(label = 'CBVD_POA' and own_stay and poa_no)
                and bool_or(label in ('CBVD_SQLA', 'CBVD_SQLAPARALYSIS') and (not own_stay or poa_present)))
      ),
      flags as (
        select * from standard
        union
        select * from cbvd
      )
      select f.unit_id, f.measure
      from flags f
      join codeset_elix_ahrq_v2025_measures m using (measure)
      where coalesce(m.excluded_by, '') = ''
         or not exists (
           select 1 from flags g
           where g.unit_id = f.unit_id
             and list_contains(string_split(m.excluded_by, ';'), g.measure)
         )
      
      -- s_charlson: Charlson conditions per unit (Quan 2005 ICD-10 codes). Codes
      -- on the own stay count only when present on admission (design spec 6);
      -- the Charlson hierarchy keeps only the more severe of a pair.
      -- Needs: s_dx_base, codeset_charlson_quan2005, codeset_charlson_weights. Produces: TEMP TABLE s_charlson.
      create or replace temp table s_charlson as
      with hits as (
        select distinct b.unit_id, c.condition
        from s_dx_base b
        join codeset_charlson_quan2005 c on starts_with(b.code, c.code)
        where not b.own_stay or b.poa_present
      )
      select h.unit_id, h.condition
      from hits h
      join codeset_charlson_weights w using (condition)
      where coalesce(w.excluded_by, '') = ''
         or not exists (select 1 from hits g where g.unit_id = h.unit_id and g.condition = w.excluded_by)
      
      -- s_hfrs: Hospital Frailty Risk Score per unit (Gilbert 2018): the sum of
      -- weights over distinct HFRS code categories. Own-stay codes count only when
      -- present on admission (design spec 6).
      -- Needs: s_dx_base, codeset_hfrs_gilbert2018. Produces: TEMP TABLE s_hfrs.
      create or replace temp table s_hfrs as
      with hits as (
        select distinct b.unit_id, h.code, h.weight::double as weight
        from s_dx_base b
        join codeset_hfrs_gilbert2018 h on starts_with(b.code, h.code)
        where not b.own_stay or b.poa_present
      )
      select unit_id, sum(weight) as score
      from hits
      group by unit_id
      
      create or replace temp table s_var_death_90d as
      -- death_within: death within 90 days after T0: died in hospital before
      -- day 90, or a recorded death date in (T0, T0 + 90]. A death date
      -- at or before T0 (date-shift noise) does not count. Deaths outside CHS Epic
      -- may be missed (design spec 4.1).
      -- Needs: s_units, d_admissions, std_patients. Produces: unit_id, value.
      with p as (
        select patient_id, min(patient_death_date) as death_date
        from std_patients
        group by patient_id
      )
      select u.unit_id,
             (coalesce(a.inhospital_death, false)
                and (a.discharge_date is null or a.discharge_date <= u.t0 + 90))
             or coalesce(p.death_date > u.t0 and p.death_date <= u.t0 + 90, false) as value
      from s_units u
      join d_admissions a on a.encounter_id = u.encounter_id
      left join p on p.patient_id = u.patient_id
      
      create or replace temp table s_var_age as
      -- demo_age: age at T0, capped at 90 (PEDB records older ages as 90).
      -- Needs: s_units, d_admissions. Produces: unit_id, value (double).
      select u.unit_id, least(a.age_at_t0, 90)::double as value
      from s_units u
      join d_admissions a on a.encounter_id = u.encounter_id
      
      create or replace temp table s_var_sex as
      -- demo_sex: Sex from std_patients; missing or unknown values become 'Unknown'.
      -- Needs: s_units, std_patients. Produces: unit_id, value (varchar).
      with p as (
        select patient_id, any_value(nullif(trim(patient_sex), '')) as v
        from std_patients
        group by patient_id
      )
      select u.unit_id,
             case when p.v is null or upper(p.v) in ('UNKNOWN', '*UNSPECIFIED', 'UNSPECIFIED', 'UNKNOWN/DECLINED', 'DECLINED')
                  then 'Unknown' else p.v end as value
      from s_units u
      left join p using (patient_id)
      
      create or replace temp table s_var_race as
      -- demo_race: race group. More than one race (several rows, or a
      -- comma-separated value) is Multiracial (dev spec 4.1 step 4).
      -- Needs: s_units, std_patient_race. Produces: unit_id, value (varchar).
      with race as (
        select patient_id,
               case when count(distinct patient_race_derived) > 1
                      or bool_or(contains(patient_race_derived, ',')) then 'Multiracial'
                    else any_value(patient_race_derived) end as race_raw
        from std_patient_race
        group by patient_id
      )
      select u.unit_id,
             case
               when race_raw = 'Multiracial' then 'Multiracial'
               when race_raw = 'White' then 'White'
               when race_raw = 'Black or African American' then 'Black'
               when race_raw = 'Asian' then 'Asian'
               when race_raw = 'American Indian or Alaska Native' then 'American Indian or Alaska Native'
               when race_raw = 'Native Hawaiian or Other Pacific Islander' then 'Native Hawaiian or Pacific Islander'
               when race_raw is null or race_raw ilike '%unknown%' or race_raw ilike '%declined%'
                 or race_raw ilike '%unspecified%' then 'Unknown'
               else 'Other'
             end as value
      from s_units u
      left join race r using (patient_id)
      
      create or replace temp table s_var_insurance as
      -- insurance_group: insurance from coverage_benefit_plan_product_type
      -- (financial class is almost always unspecified: Fresno check 18,
      -- 2026-12-19). The admission's own coverage row first; else the patient's
      -- latest specified row in the 365 days up to T0. Labels map through
      -- the code set codeset_insurance_benefit_plan_v1; a specified but unmapped label is Self-pay/Other;
      -- nothing at all is Unknown (kept as a category, not dropped).
      -- Needs: s_units, std_coverage, codeset_insurance_benefit_plan_v1.
      -- Produces: unit_id, value (varchar), source ('admission'|'lookback'|'none').
      with map as (
        select upper(trim(label)) as label, "group" as grp from codeset_insurance_benefit_plan_v1
      ),
      cov as (
        select u.unit_id,
               c.coverage_encounter_id = u.encounter_id as on_adm,
               c.coverage_date,
               upper(trim(c.coverage_benefit_plan_product_type)) as label
        from s_units u
        join std_coverage c on c.patient_id = u.patient_id
        where nullif(trim(c.coverage_benefit_plan_product_type), '') is not null
          and upper(trim(c.coverage_benefit_plan_product_type))
              not in ('*UNSPECIFIED', 'UNSPECIFIED', '*NOT APPLICABLE', 'NOT APPLICABLE')
          and (c.coverage_encounter_id = u.encounter_id
               or c.coverage_date between u.t0 - 365 and u.t0)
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
      from s_units u
      left join ranked r on r.unit_id = u.unit_id and r.rn = 1
      
      create or replace temp table s_var_elix_count as
      -- elix_count: number of AHRQ Elixhauser measures the unit has (0 to 38).
      -- Needs: s_units, s_elix. Produces: unit_id, value (integer).
      select u.unit_id, coalesce(n.k, 0)::integer as value
      from s_units u
      left join (select unit_id, count(*) as k from s_elix group by unit_id) n using (unit_id)
      
      -- strategy: the pathway B arm for each unit (plan M5 task 1, design spec 6
      -- screen 4). treated = a codeset_tavr_cpt_v1 procedure billed with a service date in
      -- [T0, T0 + 2] (any encounter of the patient). Anyone first
      -- treated after the grace period stays untreated (intention to treat).
      -- treated_day = days from T0 to the first such procedure on or after T0
      -- (NULL if none); it checks the arm rule and is never exported.
      -- died_in_grace = in-hospital death with discharge, or a recorded death date,
      -- in [T0, T0 + 2]; the grace-period sensitivity analysis drops
      -- these units (Steve, 2026-12-20).
      -- Needs: s_units, std_billing, d_admissions, std_patients, codeset_tavr_cpt_v1.
      -- Produces: unit_id, treated, treated_day, died_in_grace.
      create or replace temp table s_var_strategy as
      with tx as (
        select u.unit_id, min(date_diff('day', u.t0, b.billing_service_date)) as treated_day
        from s_units u
        join std_billing b on b.patient_id = u.patient_id
        join codeset_tavr_cpt_v1 c on ((c.match = 'prefix' and starts_with(upper(trim(b.billing_procedure_code)), c.code)) or (c.match = 'exact' and upper(trim(b.billing_procedure_code)) = c.code))
        where b.billing_service_date >= u.t0
        group by u.unit_id
      ),
      p as (
        select patient_id, min(patient_death_date) as death_date
        from std_patients
        group by patient_id
      )
      select u.unit_id,
             coalesce(tx.treated_day <= 2, false) as treated,
             tx.treated_day,
             (coalesce(a.inhospital_death, false) and a.discharge_date <= u.t0 + 2)
               or coalesce(p.death_date >= u.t0 and p.death_date <= u.t0 + 2, false) as died_in_grace
      from s_units u
      join d_admissions a on a.encounter_id = u.encounter_id
      left join tx on tx.unit_id = u.unit_id
      left join p on p.patient_id = u.patient_id
      
      create or replace temp table s_analytic as
      select u.unit_id, u.patient_id, u.t0,
             v_strategy.treated,
             v_strategy.treated_day,
             v_strategy.died_in_grace,
             v_death_90d.value as "death_90d",
             v_age.value as "age",
             v_sex.value as "sex",
             v_race.value as "race",
             v_insurance.value as "insurance",
             v_elix_count.value as "elix_count"
      from s_units u
      left join s_var_strategy v_strategy using (unit_id)
      left join s_var_death_90d v_death_90d using (unit_id)
      left join s_var_age v_age using (unit_id)
      left join s_var_sex v_sex using (unit_id)
      left join s_var_race v_race using (unit_id)
      left join s_var_insurance v_insurance using (unit_id)
      left join s_var_elix_count v_elix_count using (unit_id)

# the medication T5 compiles to the same SQL as last time

    Code
      cat(compile_study(t5_study(), lib_load()), sep = "\n\n")
    Output
      -- s_cand: every admission carrying an index code, with one flag per
      -- eligibility step (design spec 4.1 and 6, screen 2).
      -- Needs: d_admissions, d_admission_dx, the registered code set table
      -- codeset_cap_v1, and the exclusion query select x.encounter_id from d_admission_dx x join codeset_covid19_v1 c on ((c.match = 'prefix' and starts_with(x.icd10_norm, c.code)) or (c.match = 'exact' and x.icd10_norm = c.code)) where x.poa_not_no.
      -- Produces: TEMP TABLE s_cand.
      create or replace temp table s_cand as
      with coded as (
        select x.encounter_id,
               bool_or(x.poa_not_no) as any_poa,
               bool_or(x.is_principal) as any_principal,
               bool_or(x.is_principal and x.poa_not_no) as any_principal_poa
        from d_admission_dx x
        join codeset_cap_v1 c on ((c.match = 'prefix' and starts_with(x.icd10_norm, c.code)) or (c.match = 'exact' and x.icd10_norm = c.code))
        group by x.encounter_id
      ),
      excl as (
        select x.encounter_id from d_admission_dx x join codeset_covid19_v1 c on ((c.match = 'prefix' and starts_with(x.icd10_norm, c.code)) or (c.match = 'exact' and x.icd10_norm = c.code)) where x.poa_not_no
      )
      select a.patient_id, a.encounter_id, a.t0, a.discharge_date,
             coded.any_poa as rule_ok,
             (false or not a.is_observation) as type_ok,
             (a.t0 between date '2020-06-01' and date '2025-05-01' and true) as t0_ok,
             coalesce(a.age_at_t0 between 18 and 999, false) as age_ok,
             a.encounter_id not in (select encounter_id from excl where encounter_id is not null) as excl_ok
      from d_admissions a
      join coded using (encounter_id)
      
      -- s_units: the study's units of analysis, one row per admission that passes
      -- every eligibility step; for "index admission" only the patient's first
      -- such admission (first inside the window, not first ever: design 4.1).
      -- Needs: s_cand. Produces: TEMP TABLE s_units.
      create or replace temp table s_units as
      with ok as (
        select * from s_cand
        where rule_ok and type_ok and t0_ok and age_ok and excl_ok
      ),
      ranked as (
        select *, row_number() over (partition by patient_id order by t0, encounter_id) as rn
        from ok
      )
      select encounter_id as unit_id, patient_id, encounter_id, t0, discharge_date
      from ranked
      where rn = 1
      
      create or replace temp table s_units_all as select * from s_units
      
      -- new_user_med: pathway B keeps new users only (dev spec 4.5, Ray 2003) for a
      -- medication strategy (plan M5b task 3): drop a unit whose patient had any
      -- codeset_glucocorticoid_systemic_v1 order, inpatient or outpatient, on any encounter, that was
      -- running in the 90 days before T0: it started before T0 and its
      -- stop (discontinued date, else end date, else start date) falls on or after
      -- T0 - 90. A chronic order started long ago and still open
      -- counts (M5b review I1). Cancelled orders (discontinued before their start
      -- date) don't count.
      -- Needs: s_units_all, std_medication_orders, codeset_glucocorticoid_systemic_v1. Produces: s_units.
      create or replace temp table s_units as
      select u.*
      from s_units_all u
      where not exists (
        select 1 from std_medication_orders m
        where m.patient_id = u.patient_id
          and m.medication_order_start_date < u.t0
          and coalesce(m.medication_order_discontinued_date, m.medication_order_end_date, m.medication_order_start_date)
              >= u.t0 - 90
          and m.medication_order_start_date is not null
          and (m.medication_order_discontinued_date is null or m.medication_order_discontinued_date >= m.medication_order_start_date)
          and exists (select 1 from codeset_glucocorticoid_systemic_v1 c where (c.field = 'pharm_class' and c.value = upper(trim(m.medication_pharmaceutical_class)))
            or (c.field = 'generic_name' and c.value = upper(trim(m.medication_generic_name))))
          and (not exists (select 1 from codeset_glucocorticoid_systemic_v1 c where c.field = 'route')
            or exists (select 1 from codeset_glucocorticoid_systemic_v1 c where c.field = 'route' and c.value = upper(trim(m.medication_route))))
      )
      
      -- s_flow: cumulative counts at each eligibility step, for the cohort flow
      -- diagram and the live counts (design spec 7.1, dev spec 5.4).
      -- Needs: s_cand, s_units. Produces: TEMP TABLE s_flow.
      create or replace temp table s_flow as
      select 1 as step_order, 'Admissions with an index code' as step,
             count(*)::double as n_units, count(distinct patient_id)::double as n_patients
      from s_cand
      union all
      select 2, 'Index code meets the cohort rule', count(*), count(distinct patient_id)
      from s_cand where rule_ok
      union all
      select 3, 'Inpatient admission', count(*), count(distinct patient_id)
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
      union all
      select 7, 'First qualifying admission per patient', count(*), count(distinct patient_id)
      from s_units_all
      union all
      select 8, 'New users: no treatment in the 90 days before admission', count(*), count(distinct patient_id)
      from s_units
      
      -- s_dx_base: each unit's baseline diagnosis codes, the input to every
      -- comorbidity score (plan M3, decision 4). Two sources:
      --   own stay: codes on the unit's admission, except its principal diagnosis
      --     (AHRQ counts secondary diagnoses only), with their POA flags;
      --   lookback: codes on the patient's other encounters that started in the
      --     365 days before T0 (design spec 6, screen 6); always count.
      -- Each score applies its own POA rule on top.
      -- Needs: s_units, d_admission_dx, std_diagnoses. Produces: TEMP TABLE s_dx_base.
      create or replace temp table s_dx_base as
      with own_stay as (
        select u.unit_id, x.icd10_norm as code, true as own_stay, x.poa_present, x.poa_no
        from s_units u
        join d_admission_dx x on x.encounter_id = u.encounter_id
        where not x.is_principal
      ),
      lookback as (
        select distinct u.unit_id, d.icd10_norm as code, false as own_stay, true as poa_present, false as poa_no
        from s_units u
        join std_diagnoses d on d.patient_id = u.patient_id
        where d.diagnoses_encounter_id is distinct from u.encounter_id
          and d.diagnosis_start_date between u.t0 - 365 and u.t0 - 1
          and nullif(d.icd10_norm, '') is not null
      )
      select * from own_stay
      union all
      select * from lookback
      
      -- s_elix: AHRQ Elixhauser Comorbidity Software Refined v2025.1 measures per
      -- unit, following the AHRQ mapping program: combined labels count toward
      -- each of their measures; POA-required measures count from the own stay
      -- only when present on admission; CBVD has its own rule; then the AHRQ
      -- hierarchy (e.g. complicated diabetes replaces uncomplicated).
      -- Needs: s_dx_base, codeset_elix_ahrq_v2025, codeset_elix_ahrq_v2025_measures. Produces: TEMP TABLE s_elix.
      create or replace temp table s_elix as
      with hits as (
        select b.unit_id, e.label, b.own_stay, b.poa_present, b.poa_no
        from s_dx_base b
        join codeset_elix_ahrq_v2025 e on b.code = e.code
      ),
      expanded as (
        select h.*, m.measure, m.poa_required::int as poa_required, m.rule
        from hits h
        join codeset_elix_ahrq_v2025_measures m on list_contains(string_split(m.maps_from, ';'), h.label)
      ),
      standard as (
        select distinct unit_id, measure
        from expanded
        where rule = 'standard' and (not own_stay or poa_required = 0 or poa_present)
      ),
      cbvd as (
        -- AHRQ: CBVD on admission, or a CBVD sequela when no CBVD code on the stay
        -- was marked not present on admission.
        select unit_id, 'CBVD' as measure
        from expanded
        where rule = 'cbvd'
        group by unit_id
        having bool_or(label = 'CBVD_POA' and (not own_stay or poa_present))
            or (not bool_or(label = 'CBVD_POA' and own_stay and poa_no)
                and bool_or(label in ('CBVD_SQLA', 'CBVD_SQLAPARALYSIS') and (not own_stay or poa_present)))
      ),
      flags as (
        select * from standard
        union
        select * from cbvd
      )
      select f.unit_id, f.measure
      from flags f
      join codeset_elix_ahrq_v2025_measures m using (measure)
      where coalesce(m.excluded_by, '') = ''
         or not exists (
           select 1 from flags g
           where g.unit_id = f.unit_id
             and list_contains(string_split(m.excluded_by, ';'), g.measure)
         )
      
      -- s_charlson: Charlson conditions per unit (Quan 2005 ICD-10 codes). Codes
      -- on the own stay count only when present on admission (design spec 6);
      -- the Charlson hierarchy keeps only the more severe of a pair.
      -- Needs: s_dx_base, codeset_charlson_quan2005, codeset_charlson_weights. Produces: TEMP TABLE s_charlson.
      create or replace temp table s_charlson as
      with hits as (
        select distinct b.unit_id, c.condition
        from s_dx_base b
        join codeset_charlson_quan2005 c on starts_with(b.code, c.code)
        where not b.own_stay or b.poa_present
      )
      select h.unit_id, h.condition
      from hits h
      join codeset_charlson_weights w using (condition)
      where coalesce(w.excluded_by, '') = ''
         or not exists (select 1 from hits g where g.unit_id = h.unit_id and g.condition = w.excluded_by)
      
      -- s_hfrs: Hospital Frailty Risk Score per unit (Gilbert 2018): the sum of
      -- weights over distinct HFRS code categories. Own-stay codes count only when
      -- present on admission (design spec 6).
      -- Needs: s_dx_base, codeset_hfrs_gilbert2018. Produces: TEMP TABLE s_hfrs.
      create or replace temp table s_hfrs as
      with hits as (
        select distinct b.unit_id, h.code, h.weight::double as weight
        from s_dx_base b
        join codeset_hfrs_gilbert2018 h on starts_with(b.code, h.code)
        where not b.own_stay or b.poa_present
      )
      select unit_id, sum(weight) as score
      from hits
      group by unit_id
      
      create or replace temp table s_var_death_30d as
      -- death_within: death within 30 days after T0: died in hospital before
      -- day 30, or a recorded death date in (T0, T0 + 30]. A death date
      -- at or before T0 (date-shift noise) does not count. Deaths outside CHS Epic
      -- may be missed (design spec 4.1).
      -- Needs: s_units, d_admissions, std_patients. Produces: unit_id, value.
      with p as (
        select patient_id, min(patient_death_date) as death_date
        from std_patients
        group by patient_id
      )
      select u.unit_id,
             (coalesce(a.inhospital_death, false)
                and (a.discharge_date is null or a.discharge_date <= u.t0 + 30))
             or coalesce(p.death_date > u.t0 and p.death_date <= u.t0 + 30, false) as value
      from s_units u
      join d_admissions a on a.encounter_id = u.encounter_id
      left join p on p.patient_id = u.patient_id
      
      create or replace temp table s_var_age as
      -- demo_age: age at T0, capped at 90 (PEDB records older ages as 90).
      -- Needs: s_units, d_admissions. Produces: unit_id, value (double).
      select u.unit_id, least(a.age_at_t0, 90)::double as value
      from s_units u
      join d_admissions a on a.encounter_id = u.encounter_id
      
      create or replace temp table s_var_sex as
      -- demo_sex: Sex from std_patients; missing or unknown values become 'Unknown'.
      -- Needs: s_units, std_patients. Produces: unit_id, value (varchar).
      with p as (
        select patient_id, any_value(nullif(trim(patient_sex), '')) as v
        from std_patients
        group by patient_id
      )
      select u.unit_id,
             case when p.v is null or upper(p.v) in ('UNKNOWN', '*UNSPECIFIED', 'UNSPECIFIED', 'UNKNOWN/DECLINED', 'DECLINED')
                  then 'Unknown' else p.v end as value
      from s_units u
      left join p using (patient_id)
      
      create or replace temp table s_var_race as
      -- demo_race: race group. More than one race (several rows, or a
      -- comma-separated value) is Multiracial (dev spec 4.1 step 4).
      -- Needs: s_units, std_patient_race. Produces: unit_id, value (varchar).
      with race as (
        select patient_id,
               case when count(distinct patient_race_derived) > 1
                      or bool_or(contains(patient_race_derived, ',')) then 'Multiracial'
                    else any_value(patient_race_derived) end as race_raw
        from std_patient_race
        group by patient_id
      )
      select u.unit_id,
             case
               when race_raw = 'Multiracial' then 'Multiracial'
               when race_raw = 'White' then 'White'
               when race_raw = 'Black or African American' then 'Black'
               when race_raw = 'Asian' then 'Asian'
               when race_raw = 'American Indian or Alaska Native' then 'American Indian or Alaska Native'
               when race_raw = 'Native Hawaiian or Other Pacific Islander' then 'Native Hawaiian or Pacific Islander'
               when race_raw is null or race_raw ilike '%unknown%' or race_raw ilike '%declined%'
                 or race_raw ilike '%unspecified%' then 'Unknown'
               else 'Other'
             end as value
      from s_units u
      left join race r using (patient_id)
      
      create or replace temp table s_var_insurance as
      -- insurance_group: insurance from coverage_benefit_plan_product_type
      -- (financial class is almost always unspecified: Fresno check 18,
      -- 2026-12-19). The admission's own coverage row first; else the patient's
      -- latest specified row in the 365 days up to T0. Labels map through
      -- the code set codeset_insurance_benefit_plan_v1; a specified but unmapped label is Self-pay/Other;
      -- nothing at all is Unknown (kept as a category, not dropped).
      -- Needs: s_units, std_coverage, codeset_insurance_benefit_plan_v1.
      -- Produces: unit_id, value (varchar), source ('admission'|'lookback'|'none').
      with map as (
        select upper(trim(label)) as label, "group" as grp from codeset_insurance_benefit_plan_v1
      ),
      cov as (
        select u.unit_id,
               c.coverage_encounter_id = u.encounter_id as on_adm,
               c.coverage_date,
               upper(trim(c.coverage_benefit_plan_product_type)) as label
        from s_units u
        join std_coverage c on c.patient_id = u.patient_id
        where nullif(trim(c.coverage_benefit_plan_product_type), '') is not null
          and upper(trim(c.coverage_benefit_plan_product_type))
              not in ('*UNSPECIFIED', 'UNSPECIFIED', '*NOT APPLICABLE', 'NOT APPLICABLE')
          and (c.coverage_encounter_id = u.encounter_id
               or c.coverage_date between u.t0 - 365 and u.t0)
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
      from s_units u
      left join ranked r on r.unit_id = u.unit_id and r.rn = 1
      
      create or replace temp table s_var_elix_count as
      -- elix_count: number of AHRQ Elixhauser measures the unit has (0 to 38).
      -- Needs: s_units, s_elix. Produces: unit_id, value (integer).
      select u.unit_id, coalesce(n.k, 0)::integer as value
      from s_units u
      left join (select unit_id, count(*) as k from s_elix group by unit_id) n using (unit_id)
      
      -- strategy_med: the pathway B arm for a medication strategy (plan M5b task 3).
      -- treated = an inpatient order on the unit's own admission encounter whose
      -- start date is in [T0, T0 + 1] and that matches codeset_glucocorticoid_systemic_v1
      -- (class or generic name, and route when the set lists routes). A start date
      -- before T0 (continued home medication) or missing never counts, nor does an
      -- order discontinued before its start date (cancelled). The export holds
      -- orders, not administrations: the methods say "ordered". Anyone first
      -- ordered after the grace period stays untreated (intention to treat).
      -- treated_day and died_in_grace work as in strategy.sql.
      -- Needs: s_units, std_medication_orders, d_admissions, std_patients, codeset_glucocorticoid_systemic_v1.
      -- Produces: unit_id, treated, treated_day, died_in_grace.
      create or replace temp table s_var_strategy as
      with q as (
        select m.patient_id, m.medication_orders_encounter_id as encounter_id,
               m.medication_order_start_date as start_date
        from std_medication_orders m
        where upper(trim(m.medication_order_mode)) = 'INPATIENT'
          and m.medication_order_start_date is not null
          and (m.medication_order_discontinued_date is null or m.medication_order_discontinued_date >= m.medication_order_start_date)
          and exists (select 1 from codeset_glucocorticoid_systemic_v1 c where (c.field = 'pharm_class' and c.value = upper(trim(m.medication_pharmaceutical_class)))
            or (c.field = 'generic_name' and c.value = upper(trim(m.medication_generic_name))))
          and (not exists (select 1 from codeset_glucocorticoid_systemic_v1 c where c.field = 'route')
            or exists (select 1 from codeset_glucocorticoid_systemic_v1 c where c.field = 'route' and c.value = upper(trim(m.medication_route))))
      ),
      tx as (
        select u.unit_id, min(date_diff('day', u.t0, q.start_date)) as treated_day
        from s_units u
        join q on q.encounter_id = u.encounter_id and q.patient_id = u.patient_id
        where q.start_date >= u.t0
        group by u.unit_id
      ),
      p as (
        select patient_id, min(patient_death_date) as death_date
        from std_patients
        group by patient_id
      )
      select u.unit_id,
             coalesce(tx.treated_day <= 1, false) as treated,
             tx.treated_day,
             (coalesce(a.inhospital_death, false) and a.discharge_date <= u.t0 + 1)
               or coalesce(p.death_date >= u.t0 and p.death_date <= u.t0 + 1, false) as died_in_grace
      from s_units u
      join d_admissions a on a.encounter_id = u.encounter_id
      left join tx on tx.unit_id = u.unit_id
      left join p on p.patient_id = u.patient_id
      
      create or replace temp table s_analytic as
      select u.unit_id, u.patient_id, u.t0,
             v_strategy.treated,
             v_strategy.treated_day,
             v_strategy.died_in_grace,
             v_death_30d.value as "death_30d",
             v_age.value as "age",
             v_sex.value as "sex",
             v_race.value as "race",
             v_insurance.value as "insurance",
             v_elix_count.value as "elix_count"
      from s_units u
      left join s_var_strategy v_strategy using (unit_id)
      left join s_var_death_30d v_death_30d using (unit_id)
      left join s_var_age v_age using (unit_id)
      left join s_var_sex v_sex using (unit_id)
      left join s_var_race v_race using (unit_id)
      left join s_var_insurance v_insurance using (unit_id)
      left join s_var_elix_count v_elix_count using (unit_id)

