# PatientExploring: development spec

**Status:** Draft for Steve's review
**Date:** 2026-12-16
**Builds on:** [design spec](2026-12-16-patientexploring-design.md) (the "what" and "why"). This document is the "how": architecture, module boundaries, data model, coding rules, and testing. The companion [development environment plan](../../dev-environment.md) covers machines, tools, CI, and packaging. The first build step is in [the platform spike plan](../plans/2026-12-16-platform-spike.md).

Section references like "design §4.1" point to the design spec.

---

## 1. Principles that drive every choice below

1. **The UI holds no logic.** Every rule (time zero, POA, enrollment window, feasibility, suppression) lives in plain functions that can be tested without starting the app. The Shiny screens only collect choices and display results. *Why:* the rules are the product. If they live inside UI callbacks they can't be unit-tested, and a future maintainer can't find them.
2. **The study is data.** Everything a resident chooses is stored in one JSON "study spec" (design §7.6 project file). The engine turns a study spec into SQL and results. The same spec always gives the same results. *Why:* reproducibility, re-running for reviewers, and testing (each acceptance test T1 to T5 is just a study spec plus expected numbers).
3. **Heavy lifting in DuckDB, statistics in R.** Joins, windows, and code-set matching run as SQL inside DuckDB over millions of rows. Only the final analytic table (one row per patient or admission, tens of thousands of rows) is pulled into R. *Why:* DuckDB is out-of-core and multi-threaded, while R data frames are in-memory and single-threaded. This is the same split the cocci-cohort pipeline already uses.
4. **Language-neutral assets.** SQL templates, code sets, the variable library, the study-spec schema, and the test fixtures are plain files (`.sql`, `.csv`, `.yaml`, `.json`). *Why:* if the platform spike sends us to the Python fallback (design §5), about half the project moves over unchanged, and only the R glue is rewritten.
5. **PHI can't leave by construction.** No network code, no patient rows in logs or exports, and tests that prove it (section 9).

## 2. Architecture

```
┌──────────────────────────────────────────────────────────────────┐
│ UI layer (Shiny modules, one per wizard screen)                  │
│   holds: the study spec as it is edited; shows counts and results│
└───────────────┬──────────────────────────────────────────────────┘
                │ calls plain R functions only
┌───────────────▼──────────────┐  ┌────────────────────────────────┐
│ Study engine                 │  │ Variable library + code sets   │
│  validate_study()            │◄─┤  inst/library/variables.yaml   │
│  compile_study() → SQL       │  │  inst/codesets/*.csv           │
│  build_analytic() → df, flow │  └────────────────────────────────┘
└───────────────┬──────────────┘
                │ SQL over std_* tables
┌───────────────▼──────────────┐
│ Data store (DuckDB file next │   built once by the loader from the
│ to the CSVs)                 │   PEDB CSV folder
└───────────────┬──────────────┘
                │ analytic data frame (aggregate-sized)
┌───────────────▼──────────────┐  ┌────────────────────────────────┐
│ Analysis                     │─►│ Outputs                        │
│  table1, models, IPTW,       │  │  suppression, methods text,    │
│  feasibility checks          │  │  protocol table, flow diagram, │
└──────────────────────────────┘  │  Word / CSV / study JSON       │
                                  └────────────────────────────────┘
```

Each box is a set of files in `R/` with a fixed prefix (section 3), and each one only calls the boxes below it.

## 3. Repository layout

The app is an **R package** named `patientexploring`. *Why a package and not a folder of scripts:* a package gives us a dependency list (`DESCRIPTION`), a test runner (`testthat`), `R CMD check`, and a standard shape any R analyst recognizes. That speaks to the "not only Steve can maintain it" anti-goal. We don't use a Shiny framework such as `golem` or `rhino`. They add conventions a future chief resident would also have to learn, and plain Shiny modules are enough here.

```
patientexploring/
  DESCRIPTION  NAMESPACE  LICENSE  renv.lock  .Rprofile
  CLAUDE.md                       rules for AI coding agents (PHI, layout, commands)
  R/
    const.R                       every fixed value in one place (section 4.4)
    db_*.R                        connection, DuckDB settings
    load_*.R                      folder scan, header detection, std_* build
    study_*.R                     study spec: new, validate, read/write JSON
    timing_*.R                    window and time-zero rules (pure functions)
    lib_*.R                       variable library and code-set loading
    compile_*.R                   study spec → SQL text
    build_*.R                     run compiled SQL, return analytic df + flow counts
    feas_*.R                      feasibility checks (design §6 screen 7)
    an_*.R                        Table 1, regression, IPTW, diagnostics
    out_*.R                       suppression, methods text, protocol table, flow, Word, CSV
    phi_*.R                       logging, error redaction
    mod_*.R                       one Shiny module per screen (mod_load, mod_question, ...)
    app.R                         pe_run_app(), UI shell, server shell
  inst/
    sql/load/                     CTAS templates per PEDB table
    sql/derive/                   templated derivations (index admission, comorbidity flags, ...)
    library/variables.yaml        variable library (section 6)
    codesets/                     code-set CSVs + index.yaml (section 6.2)
    schema/study.schema.json      JSON Schema for the study spec
    text/methods/                 methods-paragraph templates (pathway A and B)
    dictionary/pedb_v1_columns.csv  column names of the 10 v1 tables (see open item O1)
  tests/
    testthat/                     unit and integration tests
    synthetic/tiny/               small generated PEDB-shaped CSVs (committed, no PHI)
    golden/                       expected outputs for T1 to T3, T5 on synthetic data
  tools/
    synth/                        synthetic PEDB generator (DuckDB SQL + R wrapper)
    bench/                        load and Table 1 timing scripts
    validate/                     T4 cocci comparison (reads real data path from env var)
    package/                      desktop packaging scripts
    hooks/pre-commit              blocks data files from being committed
  spike/                          throwaway spike code (deleted after step 2)
  docs/
  .github/workflows/
```

## 4. Data store

### 4.1 Loader: from a CSV folder to DuckDB

`pe_build_db(data_dir)` writes `data_dir/.patientexploring/pedb.duckdb`. Steps:

1. **Scan** every `*.csv` under `data_dir` (recursively, skipping `.patientexploring/`). Read only the header line.
2. **Detect the table** by matching header columns (lower-cased) against `inst/dictionary/pedb_v1_columns.csv`. A file belongs to the table with the highest share of matched columns, and it must reach at least 80%. File names are ignored, because real exports use names like `subset01labs.csv` and `diagnoses1of2.csv` (seen in cocci-cohort `00_setup.sql`). Files that match no v1 table are listed as "not used" and skipped. Files that match an excluded UCSF-only table (design §4.1) are listed as "not used in v1."
3. **Build one `std_<table>` per table** in a single pass per table:
   ```sql
   CREATE TABLE std_encounters AS
   SELECT <typed, renamed columns>
   FROM read_csv([...files...], header = true, all_varchar = true,
                 union_by_name = true, filename = true)
   WHERE data_source = $fresno_source
   ORDER BY patient_id;
   ```
   - `all_varchar = true`, then explicit `TRY_CAST` per column. *Why:* cocci-cohort used `ignore_errors = true`, which silently drops any row DuckDB can't parse. Reading as text and casting explicitly never drops a row. A failed cast becomes `NULL`, and the loader counts the failures per column and stores them in `_load_issues`.
   - `union_by_name = true` handles split files whose column order differs.
   - Rows repeated across a table's files (a patient in two split exports) are kept once (`inst/sql/load/dedup_raw.sql`); copies inside one file are kept. A file with exactly `PE_EXPORT_ROW_CAP` (1 million) rows is flagged as probably cut off at the export limit.
   - `ORDER BY patient_id` makes DuckDB's min/max zone maps skip most of the table for single-patient lookups.
   - Column names are lower-cased. Real exports came out lower-case (cocci `00_setup.sql`) while the dictionary is mixed case.
4. **Normalize known quirks** in the same CTAS:
   - Dates before 1900-01-01 become `NULL` (PEDB's "1899" sentinel for unknown dates, cocci `00_setup.sql`).
   - Yes/No flags (`is_inpatient_admission`, `diagnosis_present_on_admission`, `diagnosis_hospital_diagnosis`, ...) become `BOOLEAN`. The accepted spellings are set in `const.R` once the spike sees a real Fresno export (open item O3).
   - ICD-10 codes are stored twice: as exported, and as `icd10_norm` (upper case, dot removed) for code-set matching.
   - `patient_race_derived` can be comma-separated (e.g. "Asian,White", cocci `data_explore.md`). It stays as is in `std_patient_race`, and the race variable in the library (section 6) maps it to categories, with "Multiracial" for any value containing a comma.
5. **Record metadata** in `_meta_load`: app version, dictionary version, file list with row counts and byte sizes, rows dropped by the Fresno filter per table, distinct `data_source` values seen, and load time. No hashes of patient data.
6. **Reopen fast.** If `_meta_load` matches the current file list (same names, sizes, and modified times) and app schema version, the loader skips the rebuild. That's how "reopen in under 30 seconds" (design §10) is met.

DuckDB session settings at connect (`db_connect()`): `memory_limit` = 60% of physical RAM, `threads` = cores − 1, `temp_directory` = `.patientexploring/tmp` so large joins spill to disk next to the data instead of the system temp folder, and `enable_external_access = false` after the load step. *Why the last one:* once the CSVs are loaded, DuckDB has no reason to read or write files outside its database, and turning that off closes a whole class of mistakes. The spike confirms that spilling to `temp_directory` still works with it off ([DuckDB securing docs](https://duckdb.org/docs/current/operations_manual/securing_duckdb/overview)).

### 4.2 Tables

| Table | Grain | Built by |
|---|---|---|
| `std_patients`, `std_patient_race`, `std_encounters`, `std_diagnoses`, `std_billing`, `std_procedure_orders`, `std_coverage`, `std_medication_orders`, `std_lab`, `std_vitals` | as exported, Fresno rows only | loader, once |
| `_meta_load`, `_load_issues` | one row per file / per column issue | loader |
| `d_admissions` | one row per inpatient admission (`is_inpatient_admission`) or observation stay (`is_observation`, flagged), with `t0 = encounterdate`, discharge date, age at T0, admission year, LOS (fractional days where present), discharge disposition, in-hospital death, DRG, and the principal diagnosis (section 4.3) | loader, once (derived but study-independent): `inst/sql/derive/admissions.sql` |
| `d_admission_dx` | one row per admission and ICD-10 code, with `poa_present` (any row of the code has POA Y, W or E), `poa_no` (any row has N or U) and `is_principal` | loader, once: `inst/sql/derive/admission_dx.sql` |
| `s_*` (temporary) | per study: `s_units`, `s_flow`, `s_exposure`, `s_outcome`, `s_cov_<id>`, `s_analytic` | study engine, each run |

`s_*` tables are `TEMP` tables, so they vanish when the connection closes. Nothing study-specific persists in the database file.

### 4.3 Principal diagnosis (design §4.1)

The rule signed off by Steve on 2026-12-19 after spike Task 8 (design §4.1): `d_admissions.principal_dx` is the admission's `std_diagnoses` row with `diagnosis_type = 'Hospital Problem'` and `principal_problem_diagnosis`; if there are several, the one with the latest `diagnosis_start_date`, ties broken by the smallest code. `n_principal_rows` counts the flagged Hospital Problem rows. Admissions with no such row (about 30% on the real export) have no principal diagnosis and are left out of "principal only" cohorts, which report how many were left out. The original rule (hospital diagnosis + principal problem, fallback visit primary) failed on the real export and is retired. The rule lives in one SQL file, `inst/sql/derive/admissions.sql`.

The default cohort rule ("coded and present on admission in any position") reads `d_admission_dx.poa_present`, where POA codes Y, W and E count (`PE_POA_PRESENT`).

### 4.4 Constants (`R/const.R`)

All fixed values live here with a comment citing their source. Nothing else in the code may hard-code them.

| Constant | Value | Source |
|---|---|---|
| `PE_ENROLL_START` | `2020-06-01` | design §4.1 |
| `PE_DATA_END` | `2025-05-31` | design §3 |
| `PE_FRESNO_SOURCE` | set after spike (open item O2) | real export |
| `PE_AGE_CAP` | 90 | design §3 |
| `PE_LOOKBACK_DAYS` | 365 | design §12; rationale §4.5 |
| `PE_GRACE_DAYS` | 2 (range 0 to 30) | design §12; rationale §4.5 |
| `PE_NEW_USER_DAYS` | 365 | design §12; rationale §4.5 |
| `PE_MIN_EVENTS` | 10 | Fourati, design §6 |
| `PE_MIN_EXPOSED` | 50 | Fourati, design §6 |
| `PE_MIN_EPV` | 10 | Fourati, design §6 |
| `PE_MAX_SMD` | 0.10 | Fourati, design §6 |
| `PE_MAX_STAB_WEIGHT` | 10 (warning) | Claude default, Steve to confirm |
| `PE_SMALL_CELL_MAX` | 10 (shown as "<11") | design §7 |

### 4.5 Why these timing defaults (accepted by Steve, 2026-12-17)

All three are defaults a resident can change per study. The methods paragraph states whichever value was used.

- **`PE_LOOKBACK_DAYS` = 365 (covariate lookback).** A covariate such as a comorbidity or a prior medication can come from the year before time zero, plus diagnoses marked present on admission on the index stay. One year is the usual window for EHR and claims comorbidity scores like Elixhauser and Charlson. Preen et al. compared lookback periods of 1, 2, 3, and 5 years in more than 600,000 admissions and found that about 1 year gave the best model fit for post-hospitalization mortality, while longer lookbacks did better for readmission. A longer window catches more history, but it also favors patients who get more of their care inside CHS, because a missing record looks the same as "no condition." *Practical note:* for a 30-day readmission outcome, a resident may reasonably choose a longer lookback, and the outcome screen's help text says so.
  - Preen DB, Holman CDJ, Spilsbury K, Semmens JB, Brameld KJ. Length of comorbidity lookback period affected regression model performance of administrative health data. *J Clin Epidemiol.* 2006;59(9):940-946. [doi:10.1016/j.jclinepi.2005.12.013](https://doi.org/10.1016/j.jclinepi.2005.12.013) (PMID 16895817)
  - Quan H, Sundararajan V, Halfon P, et al. Coding algorithms for defining comorbidities in ICD-9-CM and ICD-10 administrative data. *Med Care.* 2005;43(11):1130-1139. [doi:10.1097/01.mlr.0000182534.19832.83](https://doi.org/10.1097/01.mlr.0000182534.19832.83) (PMID 16224307). This is the source of the ICD-10 Charlson code set the library uses. Elixhauser uses the AHRQ Elixhauser Comorbidity Software Refined for ICD-10-CM v2025.1 instead (milestone 3 plan, decision 1): it is what HCUP/NIS papers use and is built for ICD-10-CM.
- **`PE_NEW_USER_DAYS` = 365 (pathway B new-user washout).** For a treatment comparison, a patient counts only if they had no order for the treatment in the year before time zero. This is the new-user design. Prevalent users have already "survived" the early period of treatment, when risks are often highest, and their baseline covariates may already be changed by the drug. Both effects bias the comparison, usually toward making the drug look safer. One year is a common default, not a fixed rule.
  - Ray WA. Evaluating medication effects outside of clinical trials: new-user designs. *Am J Epidemiol.* 2003;158(9):915-920. [doi:10.1093/aje/kwg231](https://doi.org/10.1093/aje/kwg231) (PMID 14585769)
- **`PE_GRACE_DAYS` = 2 (pathway B grace period).** In a real trial, eligibility, treatment assignment, and the start of follow-up all happen at the same moment. In EHR data, a treatment decided at admission may be ordered a day or two later. The grace period lets a strategy start within 2 days of time zero and still count as "treated." Without one, you either misclassify early treaters or start their follow-up at the treatment date, which creates immortal time bias. Under intention-to-treat, anyone treated after the grace period stays in the "no treatment" arm.
  - Hernán MA, Robins JM. Using big data to emulate a target trial when a randomized trial is not available. *Am J Epidemiol.* 2016;183(8):758-764. [doi:10.1093/aje/kwv254](https://doi.org/10.1093/aje/kwv254) (PMID 26994063)
  - Hernán MA, Sauer BC, Hernández-Díaz S, Platt R, Shrier I. Specifying a target trial prevents immortal time bias and other self-inflicted injuries in observational analyses. *J Clin Epidemiol.* 2016;79:70-75. [doi:10.1016/j.jclinepi.2016.04.014](https://doi.org/10.1016/j.jclinepi.2016.04.014) (PMID 27237061)
  - Fourati et al. *Eur J Prev Cardiol* 2026 ([doi:10.1093/eurjpc/zwag267](https://doi.org/10.1093/eurjpc/zwag267)), the project's TTE guide, for how these components map to the protocol table.

All citations were checked against PubMed on 2026-12-17.

## 5. Study engine

### 5.1 The study spec

One JSON file per study. `study_validate()` checks it in plain R. *Why not a JSON Schema with `jsonvalidate`:* that package needs the V8 JavaScript engine, which would have to ship inside the desktop app (milestone 2 ruling). The shipped example is `inst/studies/t1_pe_trends.json`. Example for test case T3:

```json
{
  "schema_version": 1,
  "app_version": "0.1.0",
  "title": "Cirrhosis and in-hospital mortality in sepsis",
  "pathway": "association",
  "unit": "index_admission",
  "eligibility": {
    "index_codeset": "sepsis_v1",
    "dx_position": "principal",
    "include_observation": false,
    "age_min": 18, "age_max": null,
    "exclusions": []
  },
  "time_zero": { "anchor": "admission_date" },
  "exposure": { "variable": "cirrhosis_poa" },
  "outcome": { "variable": "inhospital_death" },
  "covariates": ["age", "sex", "race", "insurance_group", "elixhauser_score"],
  "analysis": { "model": "logistic" },
  "export": { "suppress_small_cells": true }
}
```

Pathway B swaps `exposure` for `strategies` (`{ "treat": "glucocorticoid_systemic_v1", "control": "none", "grace_days": 1, "new_user_days": 90 }`) and adds `"analysis": { "estimand": "ATE", "method": "iptw_stabilized" }`. A study spec holds codes, choices, and version numbers only. It never holds a patient ID, date, or count.

Functions (`R/study_*.R`):
- `study_new(pathway) -> pe_study` (an S3 list with defaults filled in)
- `study_validate(study, library) -> pe_validation` (`$ok`, `$errors`, `$warnings`, each a character vector of plain-language messages the UI shows as-is)
- `study_read(path)`, `study_write(study, path)`

### 5.2 Timing rules: the core of "design rigor by construction"

Every variable in the library declares a **window relative to time zero (T0)**, in days, and a **POA rule**. `R/timing_*.R` holds the rules as pure functions, and both the UI (to grey out choices) and the compiler (to refuse invalid studies) call them. That way they can't drift apart.

| Role | Allowed window | POA rule on the index admission | Enforced by |
|---|---|---|---|
| Eligibility criterion | ends at or before day 0 | index diagnosis must be on the index admission | `timing_check_eligibility()` |
| Covariate | `[-lookback, 0]` | a diagnosis on the index admission counts only if POA = Yes; other day-0 records count only if their encounter started before T0 | `timing_check_covariate()` |
| Exposure, pathway A | same as covariate | same | `timing_check_exposure()` |
| Exposure, pathway B | `[0, grace_days]` for the strategy event, plus "none in `[-new_user_days, -1]`" | n/a | `timing_check_strategy()` |
| Outcome | `(0, horizon]`, or "during index stay" | complications must be POA = No | `timing_check_outcome()` |
| Time zero (both) | `PE_ENROLL_START <= T0 <= PE_DATA_END - horizon` | n/a | `timing_t0_bounds(horizon_days)` |

Each check returns `NULL` (fine) or a plain-language reason string, e.g. "Length of stay is measured after admission, so it can't be used to adjust for differences at admission." The UI shows that string as the greyed-out tooltip, so the explanation and the rule are the same code.

If POA turns out sparse in Fresno data (design §4.1, open item O3), `PE_POA_MODE` switches the covariate rule to "recorded before the admission date" in one place.

### 5.3 Compiling a study to SQL

`compile_study(study, library) -> pe_sql` returns an ordered list of named SQL statements (`units`, `flow`, `exposure`, `outcome`, `cov_<id>`, `analytic`). It doesn't run them. *Why compile and run separately:* the SQL can be snapshot-tested as text, shown in a "show me the SQL" panel for Steve or reviewers, and saved with the export so a statistician can audit exactly what ran.

Cohort templates are in `inst/sql/study/` (`cand`, `units`, `flow`), and one template per variable is in `inst/sql/var/`. Slots are `{{placeholder}}`, filled by `glue`. Only validated values go in: code set ids must match `^[a-z][a-z0-9_]*$`, dates come from `timing_t0_bounds()`, and numbers are cast to integers. Code sets are passed as DuckDB tables (`codeset_<id>`, registered with `duckdb::duckdb_register()`), never pasted into the SQL as long `IN (...)` lists. Prefix matching uses `starts_with(icd10_norm, code)` joins.

`build_analytic(con, sql) -> list(data = <tibble>, flow = <tibble step, n_units, n_patients>)` runs the statements in order and collects `s_analytic`. The flow table feeds the cohort flow diagram and the live counts on the eligibility screen.

For "all qualifying admissions" (design §5), `s_units` has one row per admission, with `patient_id` kept for clustering, and every covariate window is computed from that row's own T0.

### 5.4 Live counts

The eligibility screen shows a count after each change (design §6 screen 2). `count_units(con, study)` compiles only the `units` step and runs `SELECT count(*), count(DISTINCT patient_id)`. The UI debounces input by 500 ms. Target: under 2 seconds on the full-size synthetic set, measured in the spike.

## 6. Variable library and code sets

### 6.1 `inst/library/variables.yaml`

Each entry is data, not code. Adding a variable means adding YAML (and maybe a code set), not editing R. Example:

```yaml
- id: cirrhosis_poa
  label: Cirrhosis
  kind: binary
  roles: [covariate, exposure_a]
  source: diagnoses
  template: dx_flag_baseline        # inst/sql/derive/dx_flag_baseline.sql
  params: { codeset: cirrhosis_quan2005 }
  window: { start: -365, end: 0 }
  poa: required_on_index
  citation: "Quan H et al. Med Care 2005;43:1130-9"
  version: 1
- id: inhospital_death
  label: In-hospital death
  kind: binary
  roles: [outcome]
  source: encounters
  template: inhospital_death
  window: index_stay
  caveat: "Deaths are those recorded in CHS Epic."
```

`lib_load()` validates every entry: the window must be legal for every role listed (section 5.2), the template must exist, and the code set must exist. A bad entry stops the app at startup in development and fails CI. It never fails silently at a resident's desk.

### 6.2 Code sets and Steve's sign-off

`inst/codesets/<id>.csv` columns: `code, code_type (icd10 | cpt | hcpcs | loinc | generic_name | pharm_class), match (exact | prefix), description`. `inst/codesets/index.yaml` lists each code set with `id, title, version, source_citation, signed_off_by, signed_off_date`.

A code set with no sign-off still loads, but the UI labels it **DRAFT** and every export that uses it says "uses unreviewed code set: …". A CI check lists draft code sets on every pull request so Steve sees what's waiting for him. *Why not just block unsigned sets:* developers need to build and test with them before review.

Tier 1 variables (design §6) are the v1 library. Tier 2 and 3 are not started.

## 7. Analysis layer

Milestone 3 decisions (plan `docs/superpowers/plans/2026-12-20-v1-m3-pathway-a-results.md`): comorbidities come from the index stay (Elixhauser: AHRQ's POA rules; Charlson and HFRS: POA only) plus the 365-day lookback, never from the admission's own principal diagnosis. Exposure reference groups: "No" for binary, the earliest year, otherwise the largest group; more than two groups report the largest SMD against the reference; admission year adds a p-for-trend. Missing outcomes are complete-case and counted. CIs are Wald, with patient-clustered SEs for the all-admissions unit. `pe_run_study()` returns every output plus the other cohort rule as a sensitivity analysis. Export suppression also hides a lone suppressed cell's row partner across exposure groups, and merges flow boxes that exclude 1 to 10.

All functions take the analytic tibble plus the study spec and return plain R objects. Package choices, with the reason for each:

| Job | Function | Package | Why |
|---|---|---|---|
| Table 1 (unweighted) | `an_table1(df, study)` | `gtsummary::tbl_summary()` + `add_difference(test = ~ "smd")` | Steve already uses `gtsummary` (cocci `00_setup.R`), it exports cleanly to Word via `flextable`, and it reports missingness. |
| Table 1 (weighted, pathway B) | `an_table1_weighted(df, weights, study)` | `survey::svydesign()` + `gtsummary::tbl_svysummary()` | Same look as the unweighted table, side by side. |
| Binary outcome | `an_logistic(df, study)` | `stats::glm(family = binomial)`, `broom` | Unadjusted and adjusted OR with 95% CI. |
| LOS | `an_los(df, study)` | `stats::lm(log(los))`, exponentiated | Ratio of geometric means (design §7). Stays with LOS 0 or missing are left out and counted (O5). |
| Clustered SEs (all-admissions unit) | inside the two above | `sandwich::vcovCL(cluster = ~patient_id)` + `lmtest::coeftest()` | The standard cluster-robust estimator. |
| Propensity weights | `an_iptw(df, study)` | `WeightIt::weightit(method = "glm", estimand = "ATE", stabilize = TRUE)` | Well documented and maintained (v2.2.0), and it pairs with `cobalt`. |
| Balance | `an_balance(w)` | `cobalt::bal.tab()`, `cobalt::love.plot()` | SMD before and after weighting, love plot. |
| Weighted outcome, RD and RR | `an_iptw_effect(df, w)` | `WeightIt::glm_weightit()` + `marginaleffects::avg_predictions()` / `avg_comparisons()` | `glm_weightit` (added in WeightIt 1.0.0) computes SEs that account for the weights having been estimated, via M-estimation ([WeightIt news](https://cran.r-project.org/web/packages/WeightIt/news/news.html)). `marginaleffects` gives the absolute risk in each arm, then RD and RR, absolute risks first as Fourati recommends. |
| Feasibility | `feas_check(df, study, w = NULL) -> pe_feasibility` | base R | Returns a tibble of `check, value, threshold, status (pass / soft_fail / hard_fail), message`. Hard fails (fewer than `PE_MIN_EVENTS` events, fewer than `PE_MIN_EXPOSED` exposed, no overlap) block the run. Soft fails (EPV under 10, SMD over 0.10 after weighting, max weight over 10) go into the output as flags. |

`renv.lock` pins every package version, so a re-run months later gives the same numbers.

## 8. Outputs

- `out_suppress(tbl, max = PE_SMALL_CELL_MAX) -> tbl`: replaces counts 1 to 10 with "<11" and blanks the matching percentage. **Secondary suppression:** if exactly one cell in a variable's column is suppressed, the next-smallest cell in that column is suppressed too, so the hidden value can't be recovered by subtracting from the column total. Zero stays "0". It runs only in the export path, never on screen. When the toggle is off, the export's first line reads "Contains exact counts under 11. Check your IRB's small-cell rules before sharing."
- `out_methods(study, results) -> character`: fills `inst/text/methods/{association,tte}.md` templates. Pathway A templates may only use association verbs. A test (section 9) scans the rendered pathway A text for a banned-word list ("effect", "caused", "causes", "impact", "led to", "reduced", "increased the risk") so a template edit can't reintroduce causal wording.
- `out_protocol_table(study) -> tibble`: Fourati Table 4 layout, target trial vs. emulation, one row per protocol component (pathway B).
- `out_flow(flow) -> ggplot`: boxes and arrows drawn with `ggplot2`, with no extra diagram package.
- `out_word(results, path)`: one `.docx` built with `officer` + `flextable`.
- `out_bundle(results, dir)`: the `.docx`, one CSV per table, the study JSON, the compiled SQL, and a `versions.json` (app version, code-set versions, R and package versions).

Every exported object is aggregate. `out_bundle()` refuses any table that has a `patient_id`, `encounter_id`, or date-typed column, and that refusal is tested.

## 9. PHI safety (design anti-goals)

| Risk | Control | Test |
|---|---|---|
| Data committed to git | `.gitignore` (design §9) + `tools/hooks/pre-commit` that rejects `*.csv/*.duckdb/*.parquet/*.docx/*.xlsx` outside `inst/codesets/`, `inst/dictionary/`, and `tests/`, and any file over 5 MB | CI job that runs the hook over the whole tree |
| Patient values in logs | `phi_log(event, ...)` accepts only event names, counts, durations, and file names. The app never calls `print()` or `message()` on data. | Run T1 on synthetic data, then grep the log for every synthetic `patient_id`: zero hits |
| Patient values in error messages | `options(shiny.sanitize.errors = TRUE)`. The app catches errors with `phi_handle_error()`, which shows a plain message and an error reference, and logs only the condition class and the calling function, never `conditionMessage()` (cast errors can quote a cell value). | Force a cast error with a planted value and check the log |
| Network traffic | No HTTP packages in `DESCRIPTION` Imports. Shiny binds to `127.0.0.1` only. No update checks or telemetry. Packages are never installed at run time. | Static test: `R/` contains no `httr`, `curl`, `download.file`, `url(`, or `install.packages` |
| Patient rows in exports | section 8 | `out_bundle()` refusal test, and grep the bundle for synthetic `patient_id`s |
| Files written outside the data folder | All writes go through `pe_paths(data_dir)`. App settings (recent folders only) go to `tools::R_user_dir("patientexploring", "config")`. | Run the app on synthetic data in a temp dir and list new files outside it |

## 10. UI layer

- One Shiny module per screen in design §6: `mod_load`, `mod_question`, `mod_eligibility`, `mod_timezero`, `mod_exposure`, `mod_outcome`, `mod_covariates`, `mod_analysis`, `mod_results`. Each module receives the study spec as a `reactiveVal` and returns its updated piece. A module never touches DuckDB directly. It calls engine functions.
- **Choosing the data folder:** `shinyFiles::shinyDirButton()`, which browses the local disk from the R side. *Why not `fileInput()`:* that uploads files through the browser, which would copy 4 GB through the web socket.
- **Long jobs** (the first load, the IPTW fit) run with `shiny::ExtendedTask` backed by `mirai`, so the app stays responsive and shows a progress bar. The loader reports progress per file.
- **Plain language:** every input has a one-line help text stored in `inst/text/help.yaml`, so wording can be edited without touching R and reviewed by Steve.
- Layout uses `bslib` (Bootstrap 5). No custom JavaScript in v1.

## 11. Testing

| Level | What | Data | When it runs |
|---|---|---|---|
| Unit | timing rules, suppression, spec validation, library validation, methods-text wording | none or tiny in-memory frames | every push (CI, all three OSs) |
| SQL snapshot | `compile_study()` output for T1 to T3, T5 specs | none | every push (`testthat::expect_snapshot`) |
| Integration | loader + engine + analysis on `tests/synthetic/tiny/` | tiny synthetic (committed, ~2,000 patients) | every push |
| Planted-effect | the generator plants known associations (e.g. cirrhosis OR = 2.0 for in-hospital death in sepsis, a steroid risk difference of 0 in CAP). Tests assert the estimate's 95% CI covers the planted value. | medium synthetic (~50,000 patients, generated in CI) | every pull request, Linux only |
| UI | `shinytest2` happy path through pathway A for T1 | tiny synthetic | every pull request, Linux only |
| Acceptance | T1 to T3 and T5 (design §8) on medium synthetic, compared with `tests/golden/` | medium synthetic | before each release |
| Performance | `tools/bench/` load and Table 1 timings vs. design §10 targets | full synthetic (~4 GB) | spike, then before each release, on Steve's Mac and a Windows laptop |
| Real data (T4) | `tools/validate/t4_cocci.R` reads the real export path from `PE_REAL_DATA` and prints only a side-by-side table of aggregate counts vs. cocci `master_cohort.csv` | real data, Steve's machine only | before release |

Rules: every bug fix starts with a failing test. Golden files change only in a commit whose message explains the change.

## 12. Coding conventions

- R style follows the [tidyverse style guide](https://style.tidyverse.org/), enforced by `lintr` and formatted by `styler`, matching the `|>` and `dplyr` style in cocci-cohort.
- SQL style matches cocci-cohort: DuckDB-specific syntax is welcome (`EXCLUDE`, `TRY_CAST`, `read_csv`), lower-case identifiers, one CTE per logical step, and a header comment on each template saying what it needs and what it produces.
- Function names start with their layer prefix (`load_`, `study_`, `timing_`, `compile_`, `an_`, `out_`, `mod_`). Exported user-facing functions start with `pe_`.
- Every function in `timing_`, `feas_`, and `out_suppress` cites its source (design section or paper) in a comment.
- Commits are small and each one passes the tests. Feature branches merge into `main` by pull request. `main` stays releasable.

## 13. Build order after the spike

This is the order for the v1 implementation plan (written after the spike decides the platform):

1. Loader hardening (all 10 tables, quirks from the real-data check) and `d_admissions`.
2. Study spec, timing rules, library and code-set loading, compiler, with the T1 spec end to end at the engine level (no UI).
3. Analysis and outputs for pathway A, then T2 to T4 at the engine level.
4. UI screens 0 to 8 for pathway A, with `shinytest2`.
5. Pathway B: strategies, IPTW, diagnostics, protocol table, T5.
6. Packaging, install guide, then the pilot (design §10 step 4).

## 14. Open items

| # | Item | Who / when |
|---|---|---|
| O1 | **Decided 2026-12-17:** the repo stays **public** (Steve). Only the column names of the 10 v1 tables go into `inst/dictionary/` (no definitions or CDW source paths), committed in spike Task 2. | done |
| O2 | Exact `Data_Source` value(s) for Fresno rows | spike Task 8, on a real export |
| O3 | Yes/No spellings for flag fields; how well `Diagnosis_Present_On_Admission` is populated | spike Task 8 |
| O4 | Principal-diagnosis rule pass rate; CPT presence in BILLING (design §4.1) | spike Task 8 |
| O5 | **Closed in milestone 3:** fractional LOS is populated on 99.5% of Fresno admissions (spike Task 8), so the LOS model uses it and leaves out stays with LOS 0 or missing, reporting how many (methods text says so). | done |
| O6 | Warning threshold for extreme stabilized weights (proposed 10) | Steve |
