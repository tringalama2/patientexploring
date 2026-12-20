# v1 Milestone 2: Study Engine Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Turn a study (a plain R list that saves as JSON) into a cohort, its flow counts, and one analytic row per unit, with no screens yet. Done when test case T1 (PE admissions: trends in in-hospital death by admission year) runs end to end on synthetic data under both cohort rules.

**Architecture:** Every rule about *when* something may be measured lives in pure functions (`R/timing.R`). The library (`inst/library/variables.yaml`) uses those functions to check each variable, and the study validator uses them to check each choice. The compiler turns a valid study into an ordered list of SQL statements over `d_admissions`, `d_admission_dx` and the `std_*` tables. Each variable has its own SQL template in `inst/sql/var/`. `build_analytic()` runs those statements and returns the data frame plus the cohort flow counts. Nothing here touches Shiny.

**Tech Stack:** R 4.6, DuckDB, glue, yaml (new Import), jsonlite, testthat 3.

**Spec:** `docs/superpowers/specs/2026-12-16-patientexploring-dev-spec.md` §5 (study engine), §6 (library and code sets); design spec §4.1 (cohort rules, enrollment window), §6 (screens 2 to 6 and their rules), §8 (T1). Real-export facts: `docs/spike-results.md`.

## Global Constraints

- PHI rules as in CLAUDE.md. A study file holds codes, choices and versions only, never an ID, date or count.
- Constants live in `R/const.R` with their sources. Timing defaults: `PE_LOOKBACK_DAYS = 365`, `PE_ENROLL_START = 2020-06-01`, `PE_DATA_END = 2025-05-31`, `PE_AGE_CAP = 90`.
- T0 bounds: `PE_ENROLL_START <= t0 <= PE_DATA_END - horizon_days`, where `horizon_days` is the outcome's horizon (0 for "during the index stay").
- Cohort rules (design §4.1): `"poa_any"` means the index code is on the admission with `poa_present`, and `"principal"` means the index code is the admission's `principal_dx`. Observation stays are excluded unless `include_observation`.
- Code sets are passed to DuckDB as registered tables, never pasted as `IN (...)` lists. Values go through `glue` with `{{ }}`, with identifiers checked against `^[a-z][a-z0-9_]*$` before use.
- SQL is lower case, with one CTE per step and a header comment on each template.
- Any code set or mapping without sign-off loads as DRAFT (dev spec §6.2). Every code set in this milestone is DRAFT.

**Ruling recorded in this plan:** dev spec §5.1 names `jsonvalidate` for the study schema. That package needs V8, a large JavaScript engine that would have to ship inside the desktop app. `study_validate()` checks the same rules in plain R instead, and no JSON Schema file ships. Cost if wrong: a second, non-R tool could not validate study files without porting the R checks.

## Review Focus

1. **A study whose index code set matches nothing** gives an empty cohort with a full flow table (every step 0), not an error. (Task 4 test.)
2. **The same patient with two qualifying admissions**: "index admission" keeps the earliest one *inside the window*, not the earliest ever. That makes it a different admission from a lookback-period admission. (Task 4 test.)
3. **Insurance unknown on every row** gives "Unknown", not NA, so complete-case models don't drop the row. (Task 4 test.)
4. **A covariate chosen as both exposure and covariate** fails validation with a plain message, and is not silently de-duplicated. (Task 3 test.)
5. **A death date before T0** (shifted-date noise) counts as no death in the outcome window. It doesn't fail, and it isn't counted as an event. (Task 4 test.)

---

### Task 1: Timing rules

**Files:** Create `R/timing.R`, `tests/testthat/test-timing.R`.

**Interfaces (Produces):**
- `timing_t0_bounds(horizon_days = 0L) -> Date[2]`: `c(PE_ENROLL_START, PE_DATA_END - horizon_days)`. Stops if `horizon_days < 0`.
- `timing_check(var, role, lookback = PE_LOOKBACK_DAYS) -> NULL | character(1)`. `var` is a library entry (list). `role` is one of `"covariate"`, `"exposure_a"` or `"outcome"`. It returns a plain-language reason when the variable's window breaks the role's rule, else `NULL`. Window forms: `list(start = <int>, end = <int>)` in days relative to T0, `"at_t0"` (known at admission: demographics, year, insurance), or `"index_stay"` (from admission through discharge).
  - covariate / exposure_a: allowed when the window is `"at_t0"`, or `end <= 0` and `start >= -lookback`. `"index_stay"` and `end > 0` get the reason `"<label> is measured after admission, so it can't describe patients at admission."`. A start that reaches further back than the lookback gets `"<label> looks back further than the <lookback>-day lookback."`.
  - outcome: allowed when the window is `"index_stay"` or `start > 0`. `"at_t0"` or `start <= 0` gets `"<label> is known at admission, so it can't be an outcome."`.
- `timing_horizon(var) -> integer`: `0L` for `"index_stay"`, else `var$window$end`.

- [ ] **Step 1: Write tests** (one `test_that` per rule): bounds for horizons 0 and 30 (`as.Date("2025-05-01")`); a negative horizon errors; covariate OK for `at_t0` and `list(start=-365,end=0)`; the covariate reason for `index_stay` contains "after admission"; the covariate reason for `start=-730` mentions "365-day"; outcome OK for `index_stay` and `list(start=1,end=30)`; the outcome reason for `at_t0` contains "known at admission"; `timing_horizon` gives 0 and 30.
- [ ] **Step 2: Run, expect FAIL.** `Rscript -e 'testthat::test_local(filter = "timing")'`
- [ ] **Step 3: Implement.** Each function gets a comment citing dev spec §5.2 and design §6.
- [ ] **Step 4: Run, expect PASS.**
- [ ] **Step 5: Commit** "Timing rules as pure functions".

### Task 2: Code sets and the variable library

**Files:** Create `inst/codesets/index.yaml`, `inst/codesets/pe_i26_v1.csv`, `inst/codesets/insurance_benefit_plan_v1.csv`, `inst/library/variables.yaml`, `R/lib.R`, `tests/testthat/test-lib.R`. Modify `DESCRIPTION` (Imports: yaml).

**Interfaces:**
- Consumes `timing_check()`.
- `inst/codesets/index.yaml` has one entry per code set: `id, title, kind (codes | mapping), file, version, source_citation, signed_off_by (null), signed_off_date (null)`.
  - Code CSV columns: `code, code_type, match, description`. `code` is upper case with no dot, `match` is `exact|prefix`.
  - Mapping CSV columns: `label, group`. Labels are compared after trim and upper case.
- `pe_i26_v1.csv`: one row, `I26,icd10,prefix,Pulmonary embolism`. Citation: "ICD-10-CM 2025, category I26".
- `insurance_benefit_plan_v1.csv`: MEDICARE→Medicare, MCR MA→Medicare, MEDI-CAL→Medi-Cal/Medicaid, MEDICAID→Medi-Cal/Medicaid, PPO→Commercial, HMO→HMO (Medi-Cal or commercial), SELF-PAY→Self-pay/Other, FUNDED→Self-pay/Other. Citation: "Fresno export check 18 (2026-12-19); groups from design §6". HMO is its own group because Steve (2026-12-19) expects it to include Medi-Cal managed care (CalViva, Anthem Medi-Cal) as well as commercial HMOs, so it can't be called commercial. Funded is unknown and goes to Self-pay/Other. DRAFT.
- `lib_codesets() -> tibble(id, title, kind, version, source_citation, draft)`, plus `lib_codeset(id) -> data.frame`. Both read with `system.file()`.
- `lib_load() -> pe_library`, a named list of entries keyed by `id`. Each entry has `id, label, kind (binary|continuous|categorical), roles, window, template, params (list), caveat (optional), version`. Validation stops with every problem listed together: the template file `inst/sql/var/<template>.sql` must exist; any `params$codeset` must exist in the index; `timing_check()` must be NULL for every role listed; ids must match `^[a-z][a-z0-9_]*$` and be unique.
- `lib_choices(lib, role) -> tibble(id, label, allowed, reason, draft)`. Every variable that lists the role gets a row. `allowed = is.null(reason)`. This is what screen 6 will grey out later.
- Library entries for this milestone (templates come in Task 4):

| id | label | kind | roles | window | template | params |
|---|---|---|---|---|---|---|
| age | Age (years) | continuous | covariate, exposure_a | at_t0 | demo_age | |
| sex | Sex | categorical | covariate, exposure_a | at_t0 | demo_sex | |
| race | Race | categorical | covariate, exposure_a | at_t0 | demo_race | |
| ethnicity | Ethnicity | categorical | covariate, exposure_a | at_t0 | demo_ethnicity | |
| insurance | Insurance | categorical | covariate, exposure_a | at_t0 | insurance_group | codeset: insurance_benefit_plan_v1 |
| admission_year | Admission year | categorical | covariate, exposure_a | at_t0 | admission_year | |
| inhospital_death | In-hospital death | binary | outcome | index_stay | inhospital_death | |
| los | Length of stay (days) | continuous | outcome | index_stay | los | |
| death_30d | Death within 30 days | binary | outcome | {start: 1, end: 30} | death_within | days: 30 |
| death_90d | Death within 90 days | binary | outcome | {start: 1, end: 90} | death_within | days: 90 |
| readmit_30d | Readmission within 30 days of discharge | binary | outcome | {start: 1, end: 30} | readmit_within | days: 30 |

  Each entry carries a `caveat` where design §4.1 gives one: deaths are those recorded in CHS Epic, and readmissions are counted only within CHS. A comment in `variables.yaml` notes that comorbidity flags (`dx_flag_baseline`, Elixhauser, Charlson, HFRS) come in milestone 3.
- `dx_flag_baseline` is shipped as a template in Task 4 and tested through a test-only library entry. The test adds it with `lib$test_flag <- list(...)`, so the shipped library gets no comorbidity without a signed code set.

- [ ] **Step 1: Write tests.** `lib_load()` succeeds on the shipped files and has the 11 ids. Every code set has `draft == TRUE`. A bad entry (window `index_stay` with role covariate) makes `.lib_validate()` stop with a message naming the id. A missing template stops. An unknown code set stops. `lib_choices(lib, "outcome")` lists the 5 outcomes, all allowed. `lib_codeset("pe_i26_v1")$code == "I26"`.
- [ ] **Step 2: Run, expect FAIL.** `Rscript -e 'testthat::test_local(filter = "lib")'`
- [ ] **Step 3: Implement** `R/lib.R`, plus empty template files `inst/sql/var/<template>.sql`, each holding only its header comment, so validation passes. Task 4 fills them.
- [ ] **Step 4: Run, expect PASS.**
- [ ] **Step 5: Commit** "Variable library and code sets (all DRAFT)".

### Task 3: The study file

**Files:** Create `R/study.R`, `tests/testthat/test-study.R`.

**Interfaces:**
- `study_new(pathway = "association") -> pe_study` (S3 list) with defaults:

```r
list(schema_version = 1L, app_version = <pkg version>, title = "", pathway = "association",
  unit = "index_admission",
  eligibility = list(index_codeset = NULL, dx_position = "poa_any", include_observation = FALSE,
                     age_min = 18L, age_max = NULL, exclusions = list()),
  time_zero = list(anchor = "admission_date"),
  exposure = list(variable = NULL), outcome = list(variable = NULL),
  covariates = list(), export = list(suppress_small_cells = TRUE))
```

- `study_validate(study, lib) -> pe_validation`, a list of `ok` (logical), `errors` (chr) and `warnings` (chr). Every message is plain language. Errors:
  - The pathway isn't "association". The message says the treatment-decision pathway arrives in milestone 5.
  - `unit` isn't one of `index_admission` / `all_admissions`.
  - No index code set, or it is unknown.
  - `dx_position` isn't `poa_any` / `principal`.
  - Ages aren't integers between 0 and 90, or min is greater than max.
  - An exposure, outcome or covariate is missing or unknown, or not allowed for its role. The `timing_check` reason is used as the message.
  - The exposure is also listed as a covariate.
  - The same covariate appears twice.
  - An exclusion code set is unknown.

  Warnings: a draft code set or mapping is in use ("uses an unreviewed code set: <title>").
- `study_write(study, path)` writes JSON with `auto_unbox = TRUE, null = "null", pretty = TRUE`. `study_read(path) -> pe_study` restores lists, so `identical(study_read(p), s)` holds after a round trip. `study_read()` stops on a newer `schema_version`.

- [ ] **Step 1: Write tests:** defaults; a valid T1 study passes (`ok`); one test per error above, each asserting `grepl()` on a distinctive phrase; the draft warning appears; the JSON round trip is identical; the written JSON contains no `"patient_id"`.
- [ ] **Step 2: Run, expect FAIL.** `Rscript -e 'testthat::test_local(filter = "study")'`
- [ ] **Step 3: Implement.**
- [ ] **Step 4: Run, expect PASS.**
- [ ] **Step 5: Commit** "Study file: new, validate, read, write".

### Task 4: Compiler, templates and `build_analytic()`

**Files:** Create `R/compile.R`, `R/build.R`, `inst/sql/var/*.sql` (bodies), `inst/sql/study/units.sql`, `inst/sql/study/flow.sql`, `tests/testthat/test-compile.R`, `tests/testthat/test-build.R`. Modify `tools/synth/sql/coverage.sql` (add `coverage_benefit_plan_product_type` drawn from `['Medicare','Medicare','Medi-Cal','PPO','MCR MA','HMO','*Unspecified','*Unspecified']`), then regenerate tiny.

**Interfaces:**
- `compile_study(study, lib) -> pe_sql`, an ordered named character vector. Names are `units`, `flow`, `var_<id>` for each exposure/outcome/covariate, and `analytic`. It stops if `study_validate()` fails. It runs nothing.
  - `units` creates `TEMP TABLE s_units(unit_id, patient_id, encounter_id, t0, discharge_date)` from `units.sql`. Candidates are `d_admissions` joined to `d_admission_dx`, matched to the registered table `codeset_<index>` (prefix: `starts_with(icd10_norm, code)`; exact: equality). The flags computed per admission are `has_code`, `rule_ok` (poa_any: `bool_or(poa_present)`; principal: `bool_or(is_principal)`), `type_ok` (not observation, unless included), `t0_ok` (bounds from the outcome's horizon), `age_ok`, and `excl_ok` (no exclusion code with `poa_present` on the admission). `index_ok` is the first admission per patient by `(t0, encounter_id)` among the rows passing every earlier flag. It is always TRUE for `all_admissions`. `unit_id = encounter_id`.
  - `flow` creates `TEMP TABLE s_flow(step_order, step, n_units, n_patients)` with the cumulative counts in this order: "Admissions with an index code", "Index code meets the cohort rule", "Inpatient admission" (or "Admission or observation stay"), "Admitted in the study window", "Age in range", "No exclusion diagnosis", "First qualifying admission per patient" (index unit only). Each step's text is the screen label later.
  - `var_<id>` is `glue` of the template with slots `{{units}}` (always `s_units`), `{{codeset}}` (registered table name), `{{days}}`, `{{lookback}}` and `{{age_cap}}`. It yields `CREATE TEMP TABLE s_var_<id> AS SELECT unit_id, value`.
  - `analytic`: `s_units` LEFT JOIN each `s_var_<id>`, with columns named by variable id plus `unit_id`, `patient_id`, `t0`.
- Templates (each with a header comment saying what it needs and produces):
  - `demo_age`: `least(age_at_t0, {{age_cap}})`.
  - `demo_sex`, `demo_ethnicity`: from `std_patients` (`patient_sex`, `patient_ethnicity`). NULL or "Unknown" or "*Unspecified" become 'Unknown'.
  - `demo_race`: the race-group CASE from `spike/cohort.R`, moved here unchanged.
  - `admission_year`: `year(t0)::varchar`.
  - `insurance_group`: take `coverage_benefit_plan_product_type` on a coverage row of the unit's encounter, mapped through `codeset_insurance_benefit_plan_v1`. When there is no mapped row, use the patient's latest mapped row with `coverage_date` in `[t0 - {{lookback}}, t0]`. Unmapped specified labels give 'Self-pay/Other'. Nothing at all gives 'Unknown'. Also add `source` ('admission' | 'lookback' | 'none') as a second column `source`, which `build_analytic` moves into `attr(data, "insurance_source")` counts and drops from the data.
  - `dx_flag_baseline`: TRUE when the code set matches (a) the unit's own encounter in `d_admission_dx` with `poa_present`, or (b) any `std_diagnoses` row of the patient on another encounter with `diagnosis_start_date` in `[t0 - {{lookback}}, t0 - 1]`. Else FALSE, never NULL.
  - `inhospital_death`: `d_admissions.inhospital_death` (NULL stays NULL). `los`: `d_admissions.los_days`.
  - `death_within`: TRUE if `inhospital_death`, or `patient_death_date` is in `(t0, t0 + {{days}}]`. FALSE otherwise, including a death date at or before T0. When `days` is longer than the stay, a NULL disposition with no death date is FALSE.
  - `readmit_within`: TRUE if another `d_admissions` row (not observation) for the patient has `t0` in `(discharge_date, discharge_date + {{days}}]`. NULL when the unit's discharge date is NULL.
- `build_analytic(con, study, lib = lib_load()) -> list(data = tibble, flow = tibble, sql = pe_sql)`. It registers the needed code sets (`duckdb::duckdb_register`, unregistered on exit), runs the statements in order, collects `s_analytic` with dates as `Date`, and drops the TEMP tables on exit. Logging is `phi_log`-free here: no file is involved, and nothing is printed.
- `count_units(con, study, lib = lib_load()) -> c(units = <dbl>, patients = <dbl>)`. It runs only `units` and returns the counts for the final step.

- [ ] **Step 1: Write compile tests** (`test-compile.R`, no database). `compile_study()` on the T1 study has names `c("units","flow","var_admission_year","var_inhospital_death","var_age","var_sex","var_race","var_insurance","analytic")`. Order: units, flow, exposure, outcome, covariates, analytic. The SQL has no leftover `{{`. An invalid study stops with the validation errors. A snapshot (`expect_snapshot(cat(sql[["units"]]))`) pins the units SQL.
- [ ] **Step 2: Write fixture tests** (`test-build.R`), using the `fixture_std()` helper. Move it from `test-derive-admissions.R` to `tests/testthat/helper-fixture.R`, and extend it to accept `coverage`. One `test_that` each:
  - "an index code set that matches nothing gives an empty cohort and a full flow" (every step 0).
  - "index admission is the first in the window, not the first ever": the patient's I26 admissions on 2019-05-01 and 2021-03-01 give a single unit with t0 2021-03-01.
  - "principal rule keeps only admissions whose principal is the index code".
  - "observation stays are left out unless asked for".
  - "age bounds and the T0 upper bound by outcome horizon": t0 2025-05-20 is in for `inhospital_death` but out for `death_30d`.
  - "insurance: admission row, then lookback row, then Unknown". Three units give c("Medicare", "Medi-Cal/Medicaid", "Unknown"), with source counts 1/1/1.
  - "death_within ignores a death date before T0".
  - "readmit_within counts admissions after discharge only".
  - "dx_flag_baseline counts POA on the index stay and prior encounters only": a non-POA code on the index stay is FALSE, the same code POA is TRUE, and a code on an encounter 400 days before is FALSE.
- [ ] **Step 3: Run, expect FAIL.** `Rscript -e 'testthat::test_local(filter = "compile|build")'`
- [ ] **Step 4: Implement**, then regenerate tiny (`Rscript tools/synth/generate.R --size tiny --out tests/synthetic/tiny`, total still under 5 MB).
- [ ] **Step 5: Run, expect PASS.**
- [ ] **Step 6: Commit** "Compiler, variable templates, build_analytic and count_units".

### Task 5: T1 end to end, and retire the spike cohort SQL

**Files:** Create `tests/testthat/test-t1.R`, `inst/studies/t1_pe_trends.json` (the T1 study as a shipped example). Modify `spike/cohort.R` so `spike_cohort()` calls `build_analytic()` with a T1-like study (`death_30d` outcome, which matches the manifest horizon) and renames columns for `spike_table1()`. Delete `spike_cohort_sql()` and point `tools/bench/` at `count_units()`/`build_analytic()`. Update dev spec §5 where this plan's rulings change it (no jsonvalidate; `inst/sql/var/`; insurance from benefit plan type).

**Interfaces:**
- T1 study: PE (`pe_i26_v1`), `poa_any`, age 18+, exposure `admission_year`, outcome `inhospital_death`, covariates `age, sex, race, insurance`.

- [ ] **Step 1: Write tests:**
  - "T1 on synthetic data: one row per patient, flow ends at the manifest count". Use the T1 study with outcome `death_30d`. Assert `nrow(data) == m$n_pe_index_poa_in_window`, that the last `flow$n_units` is the same, and that `patient_id` is unique. Switching to `dx_position = "principal"` gives `m$n_pe_index_principal_in_window`.
  - "T1 analytic columns are typed for modelling": `admission_year` is character, `age` numeric ≤ 90, `inhospital_death` logical, `insurance` has no NA.
  - "T1 study file round-trips and validates": `study_read(system.file("studies/t1_pe_trends.json", ...))` passes `study_validate`.
  - "all_admissions unit gives at least as many rows as index_admission".
- [ ] **Step 2: Run, expect FAIL.**
- [ ] **Step 3: Implement** the spike rewire and the bench change. Write the example study file.
- [ ] **Step 4: Run the full suite.** `Rscript -e 'testthat::test_local()'`. Expected: all pass.
- [ ] **Step 5: Commit** "T1 end to end at the engine level; spike reads build_analytic".

### Task 6: PR

- [ ] Push, then open a PR "v1 milestone 2: study engine". Note in the body that HMO is its own group and Funded is in Other, per Steve's answer, and that the mapping is DRAFT until he signs it off. Watch CI until it is green on Mac, Windows and Linux.
