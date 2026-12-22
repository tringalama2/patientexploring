# the cohort SQL is stable

    Code
      cat(sql[["cand"]])
    Output
      -- s_cand: every admission carrying an index code, with one flag per
      -- eligibility step (design spec 4.1 and 6, screen 2).
      -- Needs: d_admissions, d_admission_dx, the registered code set table
      -- codeset_pe_i26_v1, and the exclusion code sets (the excl CTE below);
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
        join codeset_pe_i26_v1 c on ((c.match = 'prefix' and starts_with(x.icd10_norm, c.code)) or (c.match = 'exact' and x.icd10_norm = c.code))
        group by x.encounter_id
      ),
      excl as (
        select null::varchar as encounter_id where false
      )
      select a.patient_id, a.encounter_id, a.t0, a.discharge_date,
             coded.any_poa as rule_ok,
             (false or not a.is_observation) as type_ok,
             (a.t0 between date '2020-06-01' and date '2025-05-31' and true) as t0_ok,
             coalesce(a.age_at_t0 between 18 and 999, false) as age_ok,
             a.encounter_id not in (select encounter_id from excl where encounter_id is not null) as excl_ok,
             true as icu_ok
      from d_admissions a
      join coded using (encounter_id)

