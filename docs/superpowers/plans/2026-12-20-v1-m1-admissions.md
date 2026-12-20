# v1 Milestone 1: Admissions Table Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** After every load, the database holds `d_admissions` (one row per admission) and `d_admission_dx` (one row per admission and ICD-10 code). Together they carry the Fresno rules signed off in the spike: POA Y/W/E, the Hospital Problem principal rule, fractional LOS, and in-hospital death. The study engine (milestone 2) builds every cohort from these two tables.

**Architecture:** A new derive step runs at the end of `pe_build_db()`, inside the same build transaction. It runs SQL templates from `inst/sql/derive/` over the `std_*` tables. The synthetic generator is updated so its values look like the real Fresno export: diagnosis types, POA labels, principal flags that are missing or repeated, and fractional LOS. That lets the tests exercise the real rules. `tools/validate/fresno_checks.R` gets new aggregate-only checks that Steve runs on his export.

**Tech Stack:** R 4.6, DuckDB (duckdb R package >= 2.0), testthat 3, glue.

**Spec:** `docs/superpowers/specs/2026-12-16-patientexploring-design.md` (§4.1 cohort and principal rules, §3 constraints) and `docs/superpowers/specs/2026-12-16-patientexploring-dev-spec.md` (§4.2 tables, §4.3 principal diagnosis, §11 testing). Real-export facts: `docs/spike-results.md` (Task 8).

## Global Constraints

- No real PEDB data in the repo, CI, logs or test output. Synthetic data only. Real-data scripts read `Sys.getenv("PE_REAL_DATA")` and print aggregates only, with counts 1-10 shown as "<11".
- Every fixed value goes in `R/const.R` with its source.
- SQL is lower case, with one CTE per step and a header comment saying what the template needs and produces. Templates are filled with `glue` using `{{ }}` delimiters, as `.pe_sql()` already does.
- The committed `tests/synthetic/tiny/` stays under 5 MB in total, because the data guard enforces that.
- Bump `PE_SCHEMA_VERSION` (5 → 6), so cached databases rebuild with the new tables.
- Cohort rule (design §4.1): a code is "present on admission" when a row on that admission has `poa_code` in Y, W or E. Principal = the admission's row with `diagnosis_type = 'Hospital Problem'` and `principal_problem_diagnosis`. When there are several, take the latest `diagnosis_start_date`, with ties broken by `icd10_norm` ascending. Admissions with no such row have no principal diagnosis.

## Review Focus

1. **An admission with no diagnosis rows at all** should still be in `d_admissions`, with `principal_dx` NULL and `n_principal_rows = 0`. It must not be dropped by an inner join. (Test in Task 2.)
2. **Two flagged Hospital Problem rows with the same start date and different codes**: the pick must be deterministic (smallest `icd10_norm`), so the same export always gives the same cohort. (Test in Task 2.)
3. **The same code on several rows of one admission with mixed POA** (a Billing row with Y and a Hospital Problem row with NULL) counts as present on admission. One N row does not cancel a Y row. (Test in Task 2.)
4. **LOS missing in both columns** gives `los_days` NULL, never 0. A 0.0 fractional LOS stays 0.0. (Test in Task 2.)
5. **Death disposition spelled with different case or padding** (" expired ") still counts as death. A NULL disposition gives `inhospital_death` NULL, not FALSE. (Test in Task 2.)

---

### Task 1: Synthetic values match the real Fresno export

**Files:**
- Modify: `tools/synth/sql/diagnoses.sql`, `tools/synth/sql/encounters.sql`, `tools/synth/sql/_macros.sql`, `tools/synth/generate.R`
- Regenerate: `tests/synthetic/tiny/*` (command below)
- Test: `tests/testthat/test-synth.R`

**Interfaces:**
- Produces, as manifest keys (`manifest.json`, `generator_version = 2`):
  - `n_admissions_fresno`: Fresno encounters with `is_inpatient_admission`, a valid `encounterdate`, any date.
  - `n_admissions_with_principal`: those of the above with at least one flagged Hospital Problem row.
  - `n_pe_index_poa_in_window`: patients whose first admission with an I26 code present on admission (any position) has T0 in [`PE_ENROLL_START`, `PE_DATA_END - 30`] and age >= 18 at T0.
  - `n_pe_index_principal_in_window`: the same, but with I26 as the principal diagnosis.
  - The existing `n_pe_index_admissions_in_window` is renamed to `n_pe_index_poa_in_window`. Update its one reader in Task 4.
  - All counts are computed from the generating macros, never by running the loader (the same pattern as the existing `n_pe`).

Values to plant. Each is a fraction applied with `u(id, salt)`, which keeps the output deterministic:
- Flags on diagnosis rows become `Yes`/`No`. Encounter type flags become `0`/`1`. `*_encounter_is_inpatient` becomes `Inpatient`/`Outpatient`. These are the real spellings (spike-results, first run).
- Diagnosis rows on an inpatient admission: slot 0 is `diagnosis_type = 'Hospital Problem'`, with `principal_problem_diagnosis = 'Yes'` on 70% of admissions (`u(e,'princ') < 0.70`). The other slots are `'Billing Diagnosis'`, with POA drawn from `['Yes','Yes','Yes','No','Unknown','Clinically Undetermined','Exempt from POA reporting','*Not Applicable']`. Hospital Problem rows have no POA value. Outpatient rows are `'Encounter Diagnosis'` or `'Problem List'`, with no POA.
- Light profile `k_dx` changes 2 → 3, so an admission has a Hospital Problem row and two Billing rows. If tiny then goes over 5 MB, lower `k_lab` instead.
- Planted PE admission (`enc_pe(e)`): slot 0 is I26.x (principal flag per the 70% rule), and slot 1 is the same I26.x code as a Billing Diagnosis with POA `Yes`. On 10% of PE admissions (`u(e,'pe_hac') < 0.10`), slot 1's POA is `No` and slot 0 is not flagged principal. These are hospital-acquired PE, which belongs in neither cohort.
- Secondary PE: on 2% of non-PE inpatient admissions, slot 2 is `I26.99` Billing with POA `Yes`. These are in the any-position cohort only.
- Repeated principal: on 10% of flagged admissions, slot 2 becomes a second Hospital Problem flagged principal, with a different code from the `dx` list and `diagnosis_start_date` 1 day later than slot 0. The rule must pick slot 2. This is not applied to PE admissions, so the PE manifest counts stay simple.
- `encounter_los_in_days` is `floor(fract)`. 1.7% of admissions have fractional LOS < 1 (so whole-day LOS is 0). 0.5% have `encounter_los_in_fract_days` empty.

- [ ] **Step 1: Write failing tests** in `test-synth.R`:

```r
test_that("synthetic diagnoses use the real Fresno spellings and types", {
  d <- pe_test_dir()
  dx <- read.csv(file.path(d, "diagnoses1of2.csv"), colClasses = "character")
  expect_true(all(dx$diagnosis_hospital_diagnosis %in% c("Yes", "No")))
  expect_setequal(unique(dx$diagnosis_type[dx$diagnoses_encounter_is_inpatient == "Inpatient"]),
                  c("Hospital Problem", "Billing Diagnosis"))
  expect_true("Exempt from POA reporting" %in% dx$diagnosis_present_on_admission)
  m <- pe_test_manifest()
  expect_equal(m$generator_version, 2L)
  expect_gt(m$n_pe_index_poa_in_window, m$n_pe_index_principal_in_window)
  expect_lt(m$n_admissions_with_principal, m$n_admissions_fresno)
})
```

- [ ] **Step 2: Run, expect FAIL.** `Rscript -e 'testthat::test_local(filter = "synth")'`
- [ ] **Step 3: Implement the values above** in the synth SQL and macros. Add the manifest counts in `generate.R`.
- [ ] **Step 4: Regenerate tiny and run.** `Rscript tools/synth/generate.R --size tiny --out tests/synthetic/tiny`, then `du -sh tests/synthetic/tiny` (under 5 MB), then `Rscript -e 'testthat::test_local(filter = "synth")'`. Expected: PASS. Other test files may fail until Task 4. That is fine.
- [ ] **Step 5: Commit** (`tools/synth`, `tests/synthetic/tiny`, `tests/testthat/test-synth.R`): "Synthetic export: real Fresno diagnosis types, POA labels, principal flags, LOS".

### Task 2: `d_admissions` and `d_admission_dx`

**Files:**
- Create: `inst/sql/derive/admissions.sql`, `inst/sql/derive/admission_dx.sql`, `R/derive_admissions.R`
- Modify: `R/const.R`, `R/load_build.R` (call the derive step, schema version, `pe_db_summary`)
- Test: `tests/testthat/test-derive-admissions.R`

**Interfaces:**
- Consumes: the `std_encounters`, `std_diagnoses` (with `icd10_norm` and `poa_code`) and `std_patients` tables.
- Produces:
  - `derive_admissions(con) -> invisible(NULL)`. It creates or replaces `d_admissions` and `d_admission_dx`. Run it on a connection after the `std_*` tables exist.
  - `d_admissions` columns: `patient_id VARCHAR, encounter_id VARCHAR, hospital_admission_id VARCHAR, t0 DATE, discharge_date DATE, is_observation BOOLEAN, age_at_t0 INTEGER (uncapped), admission_year INTEGER, los_days DOUBLE, los_source VARCHAR ('fractional' | 'whole_days' | NULL), discharge_disposition VARCHAR, inhospital_death BOOLEAN, drg_code VARCHAR, principal_dx VARCHAR (icd10_norm), n_principal_rows INTEGER`.
    - Rows: encounters with `is_inpatient_admission OR is_observation` and a non-NULL `encounterdate`. `is_observation` is TRUE only when the encounter is not an inpatient admission.
    - `age_at_t0` = `floor(date_diff('day', patient_birth_date, t0) / 365.25)`, falling back to `encounter_age` when the birth date is NULL.
    - `los_days` = `coalesce(encounter_los_in_fract_days, encounter_los_in_days)`, with `los_source` recording which one was used.
    - `inhospital_death` = `upper(trim(disposition)) IN PE_DEATH_DISPOSITIONS`, and NULL when the disposition is NULL.
  - `d_admission_dx` columns: `encounter_id VARCHAR, patient_id VARCHAR, icd10_norm VARCHAR, poa_present BOOLEAN, poa_no BOOLEAN, is_principal BOOLEAN`. There is one row per (encounter_id, icd10_norm) for the encounters in `d_admissions`, and rows with NULL `icd10_norm` are skipped.
    - `poa_present` = `bool_or(poa_code IN PE_POA_PRESENT)`.
    - `poa_no` = `bool_or(poa_code IN ('N','U'))`. Milestone 2 uses it for complications.
    - `is_principal` = this code is the admission's `principal_dx`.
  - New constants:
    - `PE_POA_PRESENT <- c("Y", "W", "E")`, citing design §4.1 and ICD-10-CM Official Guidelines Appendix I.
    - `PE_DEATH_DISPOSITIONS <- c("EXPIRED", "DECEASED")`, with a source comment: "synthetic + design §4; real spelling confirmed by fresno_checks check 13 (milestone 1)".
  - `pe_db_summary(con)` gains `admissions_in_window` (t0 in [`PE_ENROLL_START`, `PE_DATA_END`]) and `admissions_with_principal`. `admissions` now counts `d_admissions` rows that are not observation stays.

- [ ] **Step 1: Write failing tests** with hand-built `std_*` tables in an in-memory DuckDB. Add a helper `fixture_std(con, encounters, diagnoses, patients)` in the test file that writes data frames as `std_*` tables, using the column types from `pe_dictionary("v1")` and adding `icd10_norm`/`poa_code`. Tests, one `test_that` each, with exact assertions:
  - `"admission with no diagnoses stays, without a principal"`: one admission, no dx rows → `nrow(d_admissions) == 1`, `is.na(principal_dx)`, `n_principal_rows == 0`.
  - `"principal = latest-start flagged Hospital Problem; ties by code"`: rows (Hospital Problem, flagged, I10, start d) and (Hospital Problem, flagged, J189, start d+1) → `principal_dx == "J189"`, `n_principal_rows == 2`. With equal starts and codes N179 and A419 → `"A419"`.
  - `"flagged Problem List or Billing rows are never principal"`: only a flagged Problem List row → `principal_dx` NA.
  - `"POA Y on any row of the code counts; N does not cancel it"`: code I2699 with a Billing row Y and a Billing row N → `poa_present` TRUE, `poa_no` TRUE. Code K7460 with only W → TRUE. Z7901 with E → TRUE. N179 with only U → `poa_present` FALSE.
  - `"LOS prefers fractional, never invents zero"`: (fract 2.4, int 2) → 2.4 "fractional". (NA, 3) → 3 "whole_days". (NA, NA) → NA with `los_source` NA. (0, 0) → 0 "fractional".
  - `"death matches disposition case-insensitively; missing stays unknown"`: " expired " → TRUE, "Home or Self Care" → FALSE, NA → NA.
  - `"observation stays are kept and flagged; outpatient visits are not"`: encounters (inpatient), (observation only), (neither) → 2 rows, `is_observation` = c(FALSE, TRUE).
  - `"encounter with no date is excluded"`.
- [ ] **Step 2: Run, expect FAIL.** `Rscript -e 'testthat::test_local(filter = "derive")'`
- [ ] **Step 3: Implement.** Write the two SQL templates (`admissions.sql`, then `admission_dx.sql`, which reads `d_admissions`), and write `derive_admissions()`, which fills the constants in with `glue` and `.sql_list()`. In `.build_tables()`'s caller in `pe_build_db()`, call `derive_admissions(con)` after `.build_tables()` and before writing `_meta_info`, with `progress(total, total, "admissions")` around it, and log `phi_log(..., "derive_done", admissions = <n>)`. Bump `PE_SCHEMA_VERSION` to 6. Extend `pe_db_summary()`.
- [ ] **Step 4: Run.** `Rscript -e 'testthat::test_local(filter = "derive")'`. Expected: PASS.
- [ ] **Step 5: Integration test on tiny synthetic** (add to the same file): `"d_admissions on the synthetic export matches the manifest"`. Use `con <- pe_test_con()`. Assert `nrow(d_admissions WHERE NOT is_observation) == m$n_admissions_fresno` and that the count with non-NULL `principal_dx` equals `m$n_admissions_with_principal`. Run it and expect PASS.
- [ ] **Step 6: Update dev spec §4.2/§4.3** to describe the two tables and the signed-off principal rule. The current §4.3 text (hospital dx + principal problem, then visit primary) is replaced, and §4.3 points to design §4.1.
- [ ] **Step 7: Commit:** "Derive d_admissions and d_admission_dx at load (POA Y/W/E, Hospital Problem principal, fractional LOS)".

### Task 3: Real-export checks for milestone 1

**Files:**
- Modify: `tools/validate/fresno_checks.R`, `docs/spike-runbook.md` (one paragraph on what to paste back)
- Test: `tests/testthat/test-fresno-checks.R`

**Interfaces:**
- Consumes: `d_admissions` and `d_admission_dx` from Task 2, plus the existing helpers `.fc_q`, `.fc_small` and `.fc_share`.
- Produces: new elements of the list returned by `fresno_checks(con, data_dir)`:
  - `out$discharge_dispositions`: `label, admissions` for admissions with t0 in the window. Labels with fewer than 11 admissions, or longer than 60 characters, are folded into one row `"(other labels, each under 11)"`. At most 30 rows.
  - `out$financial_classes`: the same shape and rule, for `coverage_financial_class` on coverage rows whose `coverage_encounter_id` is an admission in the window. Milestone 2 maps these labels to insurance groups.
  - `out$rows_per_hospital_admission`: `rows_per_id (1, 2, 3+, no id), admissions`. This shows whether one stay spans several encounter rows.
  - `out$admissions_summary`: `measure, value` with these rows: admissions in window; observation stays in window; share with principal; share whose LOS is fractional; share with LOS missing; share with in-hospital death (by `PE_DEATH_DISPOSITIONS`); share with death disposition NULL.
  - `out$pe_cohort_sizes`: for I26, index admissions in the window (age >= 18) under "coded + POA" and "principal only", plus the number of I26 admissions excluded from principal-only because the admission has no flag. This is the first real look at both cohort rules.
  - Every count goes through `.fc_small()`.

- [ ] **Step 1: Write failing test:** `"milestone 1 checks run on synthetic data and show only aggregates"`. Run `fresno_checks()` on `pe_real_shaped_dir()`. Assert that the five new elements exist; that no element contains any synthetic `patient_id` (grep every cell for `^SYN`); that `"Expired"` appears in `discharge_dispositions$label`; and that `pe_cohort_sizes` has 2 numeric-or-"<11" values that are different.
- [ ] **Step 2: Run, expect FAIL.** `Rscript -e 'testthat::test_local(filter = "fresno")'`
- [ ] **Step 3: Implement the five checks** as checks 13 to 17, each with a comment saying what it decides for milestone 2.
- [ ] **Step 4: Run.** Expected: PASS.
- [ ] **Step 5: Commit:** "Fresno checks 13-17: dispositions, financial classes, admission rows, cohort sizes".

### Task 4: Spike app and bench use the new tables

**Files:**
- Modify: `spike/cohort.R`, `tests/testthat/test-spike-cohort.R`, `tools/bench/` (only if it references the old manifest key)

**Interfaces:**
- Consumes: `d_admissions` and `d_admission_dx`, and the manifest key `n_pe_index_poa_in_window`.
- Produces: `spike_cohort_sql(pe_only = TRUE)` selects first admissions (not observation stays) with I26 `poa_present` and t0 in the window, reading LOS and death from `d_admissions`. `pe_only = FALSE` drops the I26 join, as before.

- [ ] **Step 1: Update the test** to expect `m$n_pe_index_poa_in_window`. Run it and expect FAIL against the old SQL.
- [ ] **Step 2: Rewrite the `spike_cohort_sql()`** CTEs `pe_principal` and `admissions` over `d_admission_dx`/`d_admissions`. Keep the race and age logic as it is.
- [ ] **Step 3: Run the full suite.** `Rscript -e 'testthat::test_local()'`. Expected: all PASS.
- [ ] **Step 4: Commit:** "Spike cohort reads d_admissions (coded + POA)".

### Task 5: PR

- [ ] Push `claude/project-thread-3a1wvu`, then open a PR into `main` titled "v1 milestone 1: admissions table". In the body, tell Steve what to run (`Rscript tools/validate/fresno_checks.R` with `PE_REAL_DATA` set) and which checks (13 to 17) to paste back.
- [ ] CI is green on Linux, macOS and Windows.
