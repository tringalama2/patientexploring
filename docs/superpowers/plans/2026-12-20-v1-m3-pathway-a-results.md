# v1 Milestone 3: Pathway A Results Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** From a valid pathway A study, produce everything a resident needs for an abstract: comorbidity scores, a flow diagram, Table 1, the regression table, feasibility flags, a methods paragraph, and a Word file plus a bundle, with "<11" suppression in exports. It also runs the other cohort rule as a sensitivity analysis. There are no screens yet. Done when T1, T2 and T3 run end to end on synthetic data and a planted cirrhosis effect is recovered.

**Architecture:** Comorbidity code sets are data files in `inst/codesets/`. When a study uses any comorbidity variable, the compiler emits one shared step (`s_dx_base`: each unit's baseline diagnoses, POA rule applied once), and every comorbidity variable reads from it. The analysis layer (`R/an_*.R`) takes the analytic tibble plus the study and returns plain R objects. The output layer (`R/out_*.R`) turns those into tables, text and files. `pe_run_study()` ties the steps together and is what the screens will call in milestone 4.

**Tech Stack:** R 4.6, DuckDB, gtsummary + cardx + smd (already locked), new Imports `sandwich`, `lmtest`, `broom`, `ggplot2`, `officer`, `flextable`.

**Spec:** dev spec §6 (library, code sets), §7 (analysis), §8 (outputs), §9 (PHI), §11 (testing); design spec §4.1, §6 (Tier 1 table, screens 5 to 7), §7 (outputs), §8 (T1 to T4).

## Global Constraints

- PHI rules as in CLAUDE.md. Exports hold aggregates only. `out_bundle()` refuses any table with a `patient_id`, `encounter_id`, `unit_id` or Date column.
- Small cells: `PE_SMALL_CELL_MAX = 10L`. Exports show counts 1 to 10 as "<11" and blank their percentages, with secondary suppression (dev spec §8). The screen shows exact numbers.
- Feasibility: `PE_MIN_EVENTS = 10L` and `PE_MIN_EXPOSED = 50L` are hard fails. EPV under `PE_MIN_EPV = 10` is a soft fail (Fourati 2026, p.11; Peduzzi 1996).
- Baseline comorbidity window: the unit's own admission (POA rule) plus other encounters in the 365 days before T0 (design §6 screen 6).
- Every new code set is DRAFT with a citation in `inst/codesets/index.yaml`.
- Pathway A text uses association wording only. The banned list is "effect", "caused", "causes", "impact", "led to", "reduced", "increased the risk".

## Decisions made in this plan (Claude's calls; Steve can override)

1. **Elixhauser source: AHRQ Elixhauser Comorbidity Software Refined for ICD-10-CM, v2025.1, instead of Quan 2005.** The design spec said Quan 2005. The AHRQ Refined software is what HCUP/NIS papers use, and it is built for ICD-10-CM (Quan 2005 was built for Canadian ICD-10). It also carries AHRQ's own POA rules and its in-hospital mortality and 30-day readmission indexes. It covers ICD-10-CM codes from October 2015 through September 2025, which spans the Fresno window. Sources were cross-checked:
   - The code list comes from AHRQ's own published SAS format program `PSI_HOSP_Comorb_Format_v2025.sas` (github.com/AHRQ/AHRQ-Quality-Indicators, which is labelled "CMR v2025-1"). It has 4,542 codes in 48 labels and matches CRAN `medicalcoder` 0.10.0's `elixhauser_ahrq2025` code for code.
   - The index weights (76 values) come from AHRQ `CMR_Index_Program_v2023-1.sas` and equal `medicalcoder`'s 2025 weights.
   - The cost if this is wrong: a reviewer expecting Quan Elixhauser would see different flag definitions. Quan 2005 Charlson stays, so Charlson results remain comparable with older papers.
2. **Charlson: Quan 2005 ICD-10 codes, original Charlson 1987 weights, with Quan 2011 weights available as an option.** The list has 289 prefixes in 17 conditions (CRAN `comorbidity` 1.1.0). All 4,211 ICD-10-CM codes that `medicalcoder` assigns under `charlson_quan2005` fall under a prefix of the same condition, and every prefix is used. Hierarchy: complicated diabetes over uncomplicated, severe liver disease over mild, and metastatic over non-metastatic cancer.
3. **HFRS: Gilbert 2018, with 109 three-character codes summing to 173.2.** These are from `comorbidipy` 0.8.0 and agree on 104 codes with an independent published table. The other five are Y95, Z50, Z60, R79 and U80; I keep Gilbert's original weights for them. F00 and U80 are WHO-only codes that never appear in ICD-10-CM, so they simply never match. Categories follow Gilbert: low under 5, intermediate 5 to 15, high over 15. One caveat goes in the output: HFRS was developed on UK ICD-10 data in patients 75 and older.
4. **Index-stay POA rule for comorbidities.** For Elixhauser the app follows AHRQ's published rule, so that "AHRQ Elixhauser" means what NIS readers expect. Of the 38 measures, 19 need the code to be present on admission (CMS Y or W, or a code on the CMS POA-exempt list, which Fresno reports as E). The other 19 are chronic conditions that count whatever their POA value, such as hypertension, diabetes and cancer. Charlson and HFRS have no POA rule of their own. For them, the app's general rule (design §6) applies: a code on the index stay counts only when `poa_present` (Y, W or E). Two rules hold for all three scores. The admission's own `principal_dx` is left out of its comorbidities, since AHRQ counts secondary diagnoses only. Codes from earlier encounters in the 365-day lookback always count.
5. **LOS of zero or missing:** these are left out of the LOS model, and the output says how many. Fresno LOS is fractional (99.5% of admissions), so true zeros should be rare. This closes open item O5 for v1.
6. **Exposures with more than two groups:** Table 1 shows the largest SMD of any group against the reference group. The regression gives one OR per group against the reference group, which is the first level (lowest year, or the largest group for categories). For admission year it also gives a p-for-trend from a second model with year as a linear term.
7. **Continuous exposure** (for example age): Table 1 is overall only, and the regression gives the OR per unit (per 10 years for age).
8. **Missing outcome** (for example disposition `*Unspecified`): the analysis uses complete cases, and the count left out is reported in the flow table as its own step.
9. **The readmission follow-up fix:** library entries get `anchor: t0 | discharge`, with `t0` as the default. For `anchor: discharge`, a unit is eligible only if `discharge_date + horizon <= PE_DATA_END`. This fixes the M2 known limit.

**Question for Steve (T4):** the cocci cohort is defined by the first B38 diagnosis date, which is often an outpatient visit. The app's v1 always starts at an admission, so T4 can't reproduce cocci one-to-one. My proposal: T4 compares the cocci patients who have a B38-coded, POA admission inside the window, on demographics, comorbidity counts and in-hospital death. An outpatient time zero would be a v1.1 idea. This only affects Task 10, so the other tasks don't wait on the answer.

## Review Focus

1. **A cohort with zero events** gives a hard-fail feasibility result and no model, not an R error. (Task 5 test.)
2. **One suppressed cell in a column** triggers secondary suppression of the next-smallest cell. A column whose only small cell is 0 stays unsuppressed. (Task 6 test.)
3. **An exposure level with no outcome events** (complete separation) gives a soft-fail flag "estimates for <group> are unstable", not a huge OR printed as fact. (Task 5 test.)
4. **A patient with two admissions under "all admissions"** gets cluster-robust SEs. The SE differs from the naive SE, and the test plants a correlated pair. (Task 5 test.)
5. **A bundle built from synthetic data** contains no synthetic `patient_id` anywhere in any file. The test greps every file. (Task 8 test.)

---

### Task 1: Comorbidity code sets

**Files:**
- Create `inst/codesets/elix_ahrq_v2025.csv`: code, code_type, match=exact, label (the AHRQ label, such as `HFHTN_CX`).
- Create `inst/codesets/elix_ahrq_v2025_measures.csv`: measure (`HF`, ...), title, poa_required (0/1), w_mortality, w_readmission, and maps_from, a `;` list of labels.
- Create `inst/codesets/charlson_quan2005.csv`: code, code_type, match=prefix, condition.
- Create `inst/codesets/charlson_weights.csv`: condition, title, w_charlson, w_quan2011, and `excluded_by`, the hierarchy.
- Create `inst/codesets/hfrs_gilbert2018.csv`: code, code_type, match=prefix, weight.
- Create `tools/codesets/build_comorbidity.R`, which regenerates the CSVs from the source files and records the source URLs and versions in its header.
- Modify `inst/codesets/index.yaml` with five entries, each DRAFT and with a citation.

**Interfaces (Produces):**
- `lib_codeset(id)` reads all of these.
- The measures CSV is the single place that says how combined AHRQ labels expand: for example `HFHTN_CXRENLFL_SEV` counts toward `HF`, `HTN_CX` and `RENLFL_SEV`. That mirrors the AHRQ mapping program.

- [ ] **Step 1: Test** (`test-codesets.R`). `elix_ahrq_v2025` has 4,542 unique codes and 48 labels. The measures file has 38 rows; CBVD is derived. The weights include HF mortality 14 and readmission 7, CANCER_METS 22 and 11, and OBESE −7 and −2. Charlson has 289 rows and 17 conditions, and `I21` maps to `mi`. HFRS has 109 rows, weights summing to 173.2, F00 = 7.1, and G81 = 4.4. Every code is upper case with no dot. Every entry is DRAFT.
- [ ] **Step 2: Run, expect FAIL.**
- [ ] **Step 3: Write the CSVs** with `build_comorbidity.R`. Commit only the CSVs and the script, never the downloaded sources.
- [ ] **Step 4: Run, expect PASS.** **Commit** "AHRQ Elixhauser Refined, Charlson and HFRS code sets (DRAFT)".

### Task 2: Comorbidity variables and the readmission anchor

**Files:**
- Create `inst/sql/study/dx_base.sql`, which produces `s_dx_base(unit_id, code, own_stay, poa_present)`. Each score template applies its own Decision 4 rule on top.
- Create `inst/sql/var/elix_flag.sql`, `elix_index.sql`, `charlson_score.sql`, `hfrs_score.sql` and `hfrs_group.sql`.
- Modify `R/compile.R`: emit `dx_base` before the variables when any chosen variable has `needs: dx_base`.
- Modify `inst/sql/study/cand.sql` (add `followup_ok`), `inst/sql/study/flow.sql`, `R/lib.R` (validate `anchor`, `needs`) and `inst/library/variables.yaml`.

**Library entries:**
- `elix_<measure>` for the 38 measures, all binary, with roles `[covariate, exposure_a]` and window `{start: -365, end: 0}`. CBVD follows the AHRQ rule: CBVD_POA, or a sequela without a non-POA CBVD.
- `elix_count`, `elix_mortality_index` and `elix_readmission_index`.
- `charlson_score` and `charlson_score_quan2011`.
- `hfrs_score`, and `hfrs_group` with levels Low, Intermediate and High.
- `readmit_30d` gets `anchor: discharge`.
- The variable list on the screens is long, so `lib_choices()` gains a `group` field ("Comorbidities (Elixhauser)", ...).

- [ ] **Step 1: Tests** (`test-comorbidity.R`, with fixtures from `helper-fixture.R`):
  - Patient A's index admission has I110 (`HFHTN_CX`) POA=Y, so `elix_HF` and `elix_HTN_CX` are both TRUE.
  - The same code with POA=N gives `elix_HF` FALSE (POA required) and `elix_HTN_CX` TRUE (POA-neutral, Decision 4). A Charlson code with POA=N on the index stay doesn't count.
  - E1122 plus E119 gives `elix_DIAB_CX` only.
  - The admission's own principal_dx does not count.
  - A code in the lookback on day −200 counts, and one on day −400 doesn't.
  - Charlson: C787 plus C189 scores 6 (metastatic only).
  - HFRS: G81 plus F05 gives 4.4 + 3.2. A score of 4.9 is Low and 5.0 is Intermediate.
  - Readmission: a unit discharged on PE_DATA_END − 10 is out of the cohort when the outcome is `readmit_30d` and in it when the outcome is `inhospital_death`.
- [ ] **Step 2: Run, expect FAIL.**
- [ ] **Step 3: Implement.** Update the compile snapshot.
- [ ] **Step 4: Run all tests, expect PASS.** **Commit**.

### Task 3: Table 1

**Files:** Create `R/an_table1.R` and `tests/testthat/test-an-table1.R`. Move `gtsummary`, `cardx` and `smd` to Imports.

**Interfaces (Produces):** `an_table1(df, study, lib) -> pe_table1`, a list containing:
- `gt`, a gtsummary object;
- `data`, a long tibble with variable, level, group, n, pct, median, q1, q3, missing and smd;
- `smd_max`.

How it works:
- Categorical variables give n (%). Continuous variables give median [IQR]. Missing values are shown as their own row ("Unknown").
- The split is by exposure, per Decisions 6 and 7.
- Labels come from the library.

- [ ] **Step 1: Tests.** On a 4-row fixture, the counts and percentages are exact. A binary exposure gives one SMD per variable that matches `smd::smd`. A 3-level exposure gives the largest SMD against the reference. A continuous exposure gives an overall-only table. `data` has no ID or Date columns.
- [ ] **Steps 2 to 4: FAIL, implement, PASS. Commit.**

### Task 4: Regression

**Files:** Create `R/an_models.R` and `tests/testthat/test-an-models.R`. Add Imports `sandwich`, `lmtest` and `broom`, then run `renv::snapshot()`.

**Interfaces (Produces):**
- `an_logistic(df, study) -> pe_model`
- `an_los(df, study) -> pe_model`

Each `pe_model` holds:
- `table`, a tibble with term, label, estimate, conf_low, conf_high and p for both the unadjusted and the adjusted model;
- `n_used` and `n_dropped`;
- `p_trend`, which is NA unless the exposure is `admission_year`;
- `se_type`, either "model" or "cluster (patient)".

Rules:
- Estimates are exponentiated: OR for logistic models, and the ratio of geometric means for LOS.
- For the `all_admissions` unit, `sandwich::vcovCL(cluster = ~patient_id)` is used.

- [ ] **Step 1: Tests.**
  - A known 2×2 fixture gives an OR equal to (a·d)/(b·c) within 1e-8.
  - Doubling every LOS in the exposed group gives a ratio of about 2.
  - LOS 0 rows are left out and counted.
  - Year trend: a monotone fixture gives p_trend < 0.05.
  - The cluster SE differs from the model SE on the correlated-pair fixture (Review Focus 4).
  - An all-zero outcome returns `NULL` with a reason and doesn't error (Review Focus 1).
- [ ] **Steps 2 to 4. Commit.**

### Task 5: Feasibility

**Files:** Create `R/feas.R` and `tests/testthat/test-feas.R`. Add `PE_MIN_EVENTS`, `PE_MIN_EXPOSED` and `PE_MIN_EPV` to `R/const.R`, each with its source.

**Interfaces (Produces):** `feas_check(df, study, model = NULL) -> tibble(check, value, threshold, status, message)`.

The checks:
- `events` is a hard fail under 10.
- `exposed` is a hard fail when the smallest non-reference exposure group has fewer than 50 units.
- `epv` is a soft fail under 10, counting the adjusted model's degrees of freedom.
- `separation` is a soft fail when any exposure level has 0 events or 0 non-events (Review Focus 3).
- `outcome_missing` is a soft fail when more than 5% of outcomes are missing.

`pe_feasible(f)` is TRUE when there is no hard fail. The messages are written in plain language, for example "Only 7 patients had the outcome. At least 10 are needed for a reliable estimate."

- [ ] **Steps 1 to 4.** Write one test per check at its threshold edge (9 vs 10, 49 vs 50, EPV 9.9 vs 10). **Commit.**

### Task 6: Small-cell suppression

**Files:** Create `R/out_suppress.R` and `tests/testthat/test-out-suppress.R`. Add `PE_SMALL_CELL_MAX` to const.

**Interfaces:** `out_suppress(data, max = PE_SMALL_CELL_MAX, by = c("variable", "group")) -> data`. It works on `pe_table1$data`-shaped and flow-shaped tibbles. `n` becomes character, values 1 to 10 become "<11", and the matching `pct` becomes NA. Secondary suppression: within each `by` group, if exactly one cell is suppressed, the next-smallest nonzero cell is suppressed too. Flow tables are suppressed per step. Row totals stay unsuppressed only when no cell under them was suppressed.

- [ ] **Steps 1 to 4.** Tests: 0 stays "0". 10 becomes "<11" and 11 stays "11". The single-suppression column triggers secondary suppression. A column whose only small cell is 0 is unchanged. **Commit.**

### Task 7: Methods text and flow diagram

**Files:**
- Create `inst/text/methods/association.md` (a glue template), `R/out_methods.R`, `R/out_flow.R` and `tests/testthat/test-out-methods.R`.
- Add Import `ggplot2`.

**Interfaces:**
- `out_methods(study, lib, results) -> character(1)` names the data source, the enrollment window, the cohort rule and its sensitivity analysis, the unit, the code sets with their versions and DRAFT status, the comorbidity sources with citations, the model, the SE type and the covariates.
- `out_flow(flow) -> ggplot` draws one box per step, with the exclusion count on each arrow. Counts pass through `out_suppress` when `export = TRUE`.

- [ ] **Steps 1 to 4.** Tests: render T1, T2 and T3. No banned word appears, matched case-insensitively on whole words. The text contains "was associated with" and every code set id it uses. `out_flow` returns a ggplot whose layer data has `nrow(flow)` boxes. **Commit.**

### Task 8: Word export and bundle

**Files:** Create `R/out_word.R`, `R/out_bundle.R` and `tests/testthat/test-out-bundle.R`. Add Imports `officer` and `flextable`.

**Interfaces:**
- `out_word(results, path, exact_counts = FALSE)` writes a .docx with the title, the methods text, the flow figure, Table 1, the regression table, the sensitivity table and the feasibility notes. When `exact_counts` is set, its first line is the warning from dev spec §8.
- `out_bundle(results, dir, exact_counts = FALSE)` writes `results.docx`, `table1.csv`, `regression.csv`, `flow.csv`, `sensitivity.csv`, `study.json`, `study.sql` and `versions.json`. It errors on any forbidden column (Global Constraints).
- `out_bundle()` writes into `dir` only. The tests check that no files appear elsewhere.

- [ ] **Steps 1 to 4.** Tests:
  - Run the bundle on tiny synthetic data, then grep every file for every synthetic patient_id; expect 0 hits (Review Focus 5).
  - A table with a Date column is refused.
  - `versions.json` lists every code set with its DRAFT status.
  - The docx opens with `officer::read_docx`, and its text contains "<11" when the cohort is tiny.
- **Commit.**

### Task 9: pe_run_study and the sensitivity analysis

**Files:** Create `R/run.R` and `tests/testthat/test-run.R`.

**Interfaces (Produces, used by M4):** `pe_run_study(con, study, lib = lib_load()) -> pe_results`, a list containing:
- study, flow, table1, model, feasibility, methods;
- sensitivity: the same model under the other `dx_position`, as one tibble row each for main and sensitivity, with n, events and the estimate with its CI;
- codeset_versions, draft_codesets, warnings.

If feasibility has a hard fail, the model is NULL and the results still carry the flow and Table 1.

- [ ] **Steps 1 to 4.** Test: T1 on tiny synthetic data returns both rows of the sensitivity table, and the principal-rule n is no larger than the POA-any n. **Commit.**

### Task 10: T2, T3, a planted effect, and T4

**Files:**
- Synthetic data: modify `tools/synth/sql/*` to add aortic stenosis (I350, I352), TAVR CPT 33361 to 33366, a sepsis code set, and cirrhosis (K703x, K717, K74x). Plant cirrhosis OR = 2.0 for in-hospital death among sepsis admissions.
- Regenerate `tests/synthetic/tiny` and keep it under 5 MB.
- Create `inst/codesets/aortic_stenosis_v1.csv`, `tavr_cpt_v1.csv`, `sepsis_v1.csv` (Angus/Martin explicit-code style: A40, A41, R652x) and `cirrhosis_v1.csv`, all DRAFT and with citations.
- Add `inst/studies/t2_tavr_disparities.json` and `t3_sepsis_frailty.json`.
- Add tests `test-t2.R` and `test-t3.R`.
- Add `tools/validate/t4_cocci.R`.
- Add a procedure-as-outcome template, `proc_during_stay.sql`, which reads `std_billing` CPT during the stay.

- [ ] **Step 1: Tests.** T2 and T3 run end to end on tiny synthetic data and produce every output. The planted-effect test generates a medium set, which takes about 20k sepsis admissions and runs on Linux CI only (`skip_on_os(c("mac","windows"))`); the adjusted cirrhosis OR's 95% CI covers 2.0.
- [ ] **Step 2: T4 script.** It reads `PE_REAL_DATA` and the cocci `master_cohort.csv` path from env, builds the app's cohort per the T4 answer, and prints a side-by-side table of aggregate counts only ("<11" rule) for Steve to paste back.
- [ ] **Steps 3 to 4. Commit.**

## Closing checks

- `Rscript -e 'testthat::test_local()'`: all pass. Then confirm that `Rscript tools/check_data_guard.R` passes.
- CI is green on Mac, Windows and Linux.
- Update the dev spec: §6 (Elixhauser source), §7 (Decisions 4 to 8) and §14 (close O5).
- Update design §6 Tier 1 (Elixhauser source), and update §8 T4 per Steve's answer.
