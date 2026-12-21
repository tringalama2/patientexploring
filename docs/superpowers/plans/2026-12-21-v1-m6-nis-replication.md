# v1 Milestone 6: Recreate NIS-style association studies, Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** Draft for Steve's review. Starts after M5 and M5b (PR 21) merge, since it touches screens 4 to 6, the study schema and the library loader that M5 also changes.

**Goal:** An investigator can rebuild the design of a typical National Inpatient Sample (NIS) association study from a PatientExploreR export: an exposure, covariates, Table 1 variables and complication outcomes made from their own ICD-10-CM code sets, a non-elective admission filter, NIS-style age, Charlson and race/ethnicity groupings, and screens that show plainly how the download, P, I and C fit together.

**Why (2026-12-21):** Steve asked whether the app could recreate two NIS cohort studies:

- Ismail et al., *Curr Probl Cardiol* 2024;49:102665, [doi 10.1016/j.cpcardiol.2024.102665](https://doi.org/10.1016/j.cpcardiol.2024.102665): heart failure and in-hospital death in hypertrophic cardiomyopathy admissions.
- Chen et al., *Thyroid* 2024;34(4):419-28, [doi 10.1089/thy.2023.0559](https://doi.org/10.1089/thy.2023.0559): myxedema coma (E03.5) vs. other hypothyroidism admissions, in-hospital death and LOS.

The gap review is in the [project report](https://claude.ai/artifact/U2FzEMwBt6EJgbz9EkWGfP). Its main finding: an exposure must be a library variable today, and a custom code set can be used only for eligibility and exclusions, so neither study's exposure can be built. Steve's direction (2026-12-21): the exposure screen needs an ICD-10 code set builder like screen 2's, and the screens should explain how the PEDB download maps onto PICO.

**Architecture:** A *custom variable* is a library entry that lives in the study file and is made from one of the study's custom code sets plus a rule (when the code counts). `lib_for_study(study)` returns the shipped library plus the study's custom variables, and every place that now calls `lib_load()` for a study calls it instead. Custom variables reuse existing SQL templates where they can (`dx_flag_baseline`), and add two (`dx_flag_principal`, `dx_complication`). They go through the same `timing_check()` as shipped variables, so the time-zero rules hold by construction. Nothing downstream (compile, Table 1, models, feasibility, outputs) needs to know a variable is custom, except the methods text, which labels it as the investigator's own.

**Spec:** design spec §6 (screens 2, 4, 5, 6 and the library), §7, §8; CONTEXT.md (PR 20) for every user-facing word.

## How the PEDB download maps onto PICO (Steve, 2026-12-21)

| PICO | Where it comes from | Chen example |
| --- | --- | --- |
| Pool | The PatientExploreR download: patients who ever had the code or event, with their full history | Everyone with any E03 or E89.0 code |
| **P** | Screen 2 narrows the pool to qualifying admissions | Adults, non-elective, principal hypothyroidism, time zero in the enrollment window |
| **I** | Screen 4: the exposure, a subset of P | Admissions whose principal diagnosis is E03.5 |
| **C** | Automatic: the rest of P, never picked | The other hypothyroidism admissions |
| **O** | Screen 5 | In-hospital death |

The download must contain both I and C. A download of only exposed patients leaves no comparison group, and the app can't recover one.

## Calls made in this plan (Steve can override)

1. **Three rules for when a custom code counts.**
   - *Baseline* (default): on the study admission and present on admission, or recorded in the 365-day lookback. This is the existing `dx_flag_baseline` template. Roles: exposure, covariate, Table 1 variable.
   - *Principal diagnosis of the study admission*: the admission's principal diagnosis (the Hospital Problem rule in design spec §4.1) is in the set. For an association question POA is ignored, as for the qualifying diagnosis. Roles: exposure, Table 1 variable. Not offered as a covariate, since about 30% of admissions have no principal flag and they would all read as "no".
   - *Complication*: coded on the study admission with POA = No. Role: outcome only, binary, window = the index stay.
2. **A POA = No code is never baseline.** The baseline and principal rules never count a code whose only appearance on the admission is POA = No (principal with POA = No is the one exception, under the association rule above, as for qualifying diagnoses).
3. **The comparison group is the rest of P.** A binary custom exposure has two groups, "with" and "without". The comparison group is "without". The investigator cannot pick a separate comparison code set in M6 (that would be a third group or a different P; it can come later).
4. **Overlap with the qualifying code set is allowed.** Chen's exposure (E03.5) is inside the qualifying list. The app shows the live P / I / C split and warns when I is empty, when I is all of P (no comparison group left), or when I is under `PE_MIN_EXPOSED` (50).
5. **The automatic sensitivity analysis and a principal-rule exposure.** When the exposure uses the principal rule and its code set overlaps the qualifying set, swapping the diagnosis rule changes who P is (every hypothyroid patient admitted for any reason), not just how strictly it is defined. In that case the app skips the diagnosis-rule sensitivity analysis and the methods text says why.
6. **Non-elective filter.** A new eligibility choice: all admissions (default) or non-elective only. It reads `encounter_admission_type` through a mapping code set (`admission_type_v1`, DRAFT until signed off). Check 24 lists the real labels first. Admissions with a blank or unmapped type stay in and are counted in the flow step.
7. **NIS-style groupings as library variables**, not as a per-study band editor:
   - `age_group`: 18 to 44, 45 to 64, 65 to 79, 80 and over (a common choice in NIS papers; Steve may prefer other bands. Chen's 18 to 40, 41 to 65, over 65 would need a band editor, left for later).
   - `charlson_group`: 0, 1, 2, 3 or more.
   - `race_ethnicity`: Hispanic (any race), then non-Hispanic White, Black, Asian, Other or Multiracial, Unknown, as in the NIS `RACE` variable.
8. **New DRAFT code sets for comorbidities NIS papers use that AHRQ Refined Elixhauser lacks:** arrhythmia (Quan 2005 Elixhauser arrhythmia codes), prior MI (I25.2), hyperlipidemia (E78.0 to E78.5), tobacco use (F17, Z72.0, Z87.891) and medication nonadherence (Z91.1x). Each becomes a baseline library variable. All stay DRAFT until Steve signs off.
9. **Reporting extras are opt-in and last.** Table 1 p-values (off by default; SMDs stay the default), an LOS mean-difference line beside the ratio of geometric means, and a p for trend on Table 1 rows when the exposure is admission year. Task 8 can be dropped without touching the rest.

## Global Constraints

- PHI rules in CLAUDE.md hold. Check 24 prints aggregates only, with labels folded through `.fc_labels` and counts 1 to 10 shown as "<11".
- Custom code sets and custom variables stay the investigator's own (CONTEXT.md). The study file holds codes and choices only.
- Season, month and weekday are still never variables. A custom code set cannot change that.
- Old study files open unchanged: bump the study schema version, and a study without custom variables reads as before.
- Every user-facing word follows CONTEXT.md. Proposed new term: **custom variable** (a variable an investigator builds from a custom code set and a rule). Add it to CONTEXT.md in Task 9.

## Review Focus

1. A code that appears on the study admission only with POA = No must never make a baseline custom variable TRUE, and must make the complication variable TRUE.
2. A code recorded on the study admission's own encounter must not count again through the lookback branch (existing `dx_flag_baseline` behaviour; keep its test).
3. `lib_for_study()` must be used everywhere a study's variables are looked up (compile, validate, Table 1, models, feasibility, methods, screens). A stray `lib_load()` would make a custom variable "unknown" at run time.
4. A custom variable's id can't collide with a shipped id and can't be pasted into SQL unchecked (`custom_var_[0-9]+`, through `.param_ok`).
5. Deleting a custom code set that a custom variable uses must either be blocked or remove the variable and clear it from the exposure, outcome, covariates and Table 1 lists.
6. The live P / I / C counts must come from the same SQL as the analysis (no second definition of P).

---

### Task 1: Check 24 on real data (admission type, principal flags, feasibility)

**Files:** `tools/validate/fresno_checks.R`, `tests/testthat/test-fresno-checks.R`

Aggregates only:

- [ ] `encounter_admission_type` and `encounter_admission_source` labels on inpatient admissions in the enrollment window, with shares.
- [ ] HCM: admissions with I42.1 or I42.2 present on admission, unique patients, in-hospital deaths; the same under the principal rule.
- [ ] Hypothyroidism: admissions with a principal diagnosis in E03.0 to E03.3, E03.5, E03.8, E03.9, E89.0; how many are E03.5; in-hospital deaths in each group; how many E03.x admissions have no principal flag; E03.5 present on admission in any position.
- [ ] Steve runs it before Task 5 fixes the admission-type mapping. Its counts go in `docs/validation-results.md`.

### Task 2: Custom variables in the engine

**Files:** `R/study.R`, `R/study_custom.R`, `R/lib.R`, `R/compile.R`, `R/timing.R`, `inst/sql/var/dx_flag_principal.sql`, `inst/sql/var/dx_complication.sql`, `tests/testthat/test-custom-variables.R`

- [ ] Study schema: `custom_variables`, a list of `{id, title, codeset, rule}` with `rule` in `baseline | principal | complication`. Bump `PE_STUDY_SCHEMA`; older files read with an empty list.
- [ ] `study_add_custom_variable()` and validation (`.custom_problems()` grows: unknown code set, bad rule, rule not allowed for the role it is used in).
- [ ] `lib_for_study(study)`: the shipped library plus one entry per custom variable (kind binary; roles and window from the rule; template from the rule; `params$codeset` = the custom code set id; `custom: true`). It runs `.lib_validate()` on the merged list.
- [ ] `dx_flag_principal.sql`: TRUE when the study admission's principal diagnosis is in the set. Never NULL (no principal flag = FALSE; Table 1 reports how many admissions had no flag).
- [ ] `dx_complication.sql`: TRUE when a code from the set is on the study admission with POA = No and no row of that code on the admission counts as present (CONTEXT.md, complication; use the POA columns `d_admission_dx` has after PR 21, which changed the POA rule). Never NULL.
- [ ] Replace `lib_load()` with `lib_for_study()` at every study lookup (Review Focus 3); grep for `lib_load(` and justify each one left.
- [ ] Tests: Review Focus 1, 2, 4, 5 on hand-built rows; a custom exposure, covariate, Table 1 variable and outcome each run through `build_analytic()` and `an_model()`.

### Task 3: The code picker on screens 4, 5 and 6

**Files:** `R/mod_codepicker.R`, `R/mod_exposure.R`, `R/mod_outcome.R`, `R/mod_covariates.R`, `inst/text/help.yaml`, `tests/testthat/test-app-*.R`

- [ ] `mod_codepicker_server(target = "variable")`: after a code set is made (or an existing custom one chosen), the investigator names the variable and picks its rule from those the screen allows.
- [ ] Screen 4 (association only): "Use a library variable" or "Build an exposure from ICD-10-CM codes". Rules offered: baseline, principal.
- [ ] Screen 5: "Complication during the stay (codes you choose)". Rule fixed to complication; the help text says POA = No only and that blank or unknown POA counts as present on admission, so counts are conservative.
- [ ] Screen 6: custom baseline variables as covariates or Table 1 variables.
- [ ] Pathway B is unchanged: its screen 4 still offers treatment strategies only.

### Task 4: Show the PICO mapping on screens 0, 2 and 4

**Files:** `R/mod_load.R`, `R/mod_eligibility.R`, `R/mod_exposure.R`, `R/app_reconcile.R` (live counts), `R/out_methods.R`, `inst/text/help.yaml`, tests

- [ ] Screen 0: after loading, a short note: the download should hold the whole population you want to study (both the exposed and the comparison patients), not just the exposed group.
- [ ] Screen 2: label the cohort as P and explain why it is smaller than the download (the download counts patients who ever had the code; P counts qualifying admissions in the enrollment window).
- [ ] Screen 4: a live line "P: n admissions. I (label): n. C (everyone else in P): n." from the same compiled SQL as the analysis (Review Focus 6), with the three warnings in call 4.
- [ ] Methods paragraph: one PICO sentence naming P, I and C.
- [ ] Call 5 (skip the diagnosis-rule sensitivity analysis when a principal-rule exposure overlaps the qualifying set), with its methods sentence.

### Task 5: Non-elective admissions filter

**Files:** `inst/codesets/admission_type_v1.csv`, `inst/codesets/index.yaml`, `inst/sql/study/cand.sql`, `R/compile.R`, `R/study.R`, `R/mod_eligibility.R`, `R/out_flow.R`, tests

- [ ] Mapping from Check 24's labels to `elective | nonelective | unknown` (DRAFT).
- [ ] `eligibility$admission_types`: `all` (default) or `nonelective`. Unknown stays in; the flow step says how many were unknown.
- [ ] A flow step "Non-elective admissions only" when chosen.

### Task 6: NIS-style groupings

**Files:** `inst/library/variables.yaml`, `inst/sql/var/age_group.sql`, `inst/sql/var/charlson_group.sql`, `inst/sql/var/race_ethnicity.sql`, tests

- [ ] `age_group`, `charlson_group` and `race_ethnicity` as in call 7, each with roles covariate and exposure, comparison level stated in the help text.
- [ ] Check that the model picks a sensible comparison level for each (largest group today); for `age_group` the youngest band is the clearer comparison, so allow a `reference` key in the library entry.

### Task 7: New comorbidity code sets (DRAFT)

**Files:** `inst/codesets/arrhythmia_quan2005_v1.csv`, `prior_mi_v1.csv`, `hyperlipidemia_v1.csv`, `tobacco_use_v1.csv`, `med_nonadherence_v1.csv`, `inst/codesets/index.yaml`, `inst/library/variables.yaml`, `docs/codesets.md`

- [ ] Each set with its source citation and version, cross-checked against an independent source as in `docs/codesets.md` (arrhythmia against the CRAN `comorbidity` package's Quan 2005 Elixhauser map).
- [ ] One baseline library variable each, under the "Conditions" group.
- [ ] All DRAFT; Steve signs off in the same way as M3.

### Task 8 (optional): Reporting extras

**Files:** `R/an_table1.R`, `R/an_models.R`, `R/out_tables.R`, `R/mod_results.R`, tests

- [ ] Table 1 p-values (chi-square or Fisher for categorical, Wilcoxon for continuous), off by default, with a note that SMDs are the measure of balance.
- [ ] LOS: a mean difference in days (linear model on raw LOS) as a second line under the ratio of geometric means.
- [ ] When the exposure is admission year, a p for trend on each binary Table 1 row (Cochran-Armitage), so a prevalence trend like Ismail's Figure 1 can be reported.

### Task 9: Acceptance tests, synthetic data and docs

**Files:** `tools/synth/generate.R`, `tests/synthetic/tiny/` (regenerated), `tests/testthat/test-t6.R`, `tests/testthat/test-t7.R`, `tests/testthat/test-app-e2e.R`, design spec §6 and §8, `CONTEXT.md`, `CLAUDE.md`

- [ ] Synthetic generator: hypothyroidism admissions with a share of principal E03.5 and higher death and LOS in that group; HCM admissions with heart failure present on admission in about 40% and some heart failure with POA = No; admission types including elective.
- [ ] **T6 (Chen-style):** P = adults, non-elective, principal hypothyroidism code set; I = custom exposure "myxedema coma" (E03.5, principal rule); outcomes in-hospital death and LOS; covariates age group, sex, race/ethnicity, insurance, Charlson group. Checks: I and C counts, the skipped sensitivity analysis and its sentence, the PICO sentence.
- [ ] **T7 (Ismail-style):** P = adult admissions with I42.1 or I42.2 present on admission, every qualifying admission (clustered SEs); I = Elixhauser heart failure; covariates including the Task 7 flags; outcome in-hospital death. Checks: heart failure with POA = No is not counted as exposed.
- [ ] End-to-end app test builds T6 through the screens, including the code picker on screen 4.
- [ ] Docs: design spec §6 (screens 4 to 6 and the library tiers), §8 (T6, T7); CONTEXT.md (custom variable); CLAUDE.md current-plan pointer.

## Not in M6 (and why)

- Cost, hospital traits (region, teaching status, bed size), household income, ICD-10-PCS procedures, survey weights and population incidence: not in PEDB.
- Season, month and weekday variables: dates are shifted per patient (CONTEXT.md, shifted date).
- A "predictors" table with every covariate's odds ratio, and univariable p < 0.1 screening: kept out on purpose (Table 2 fallacy; pre-specified covariates).
- A separate comparison code set (I vs. a chosen C instead of the rest of P): possible later.
- Medication-order or procedure-order custom variables (e.g., vasopressor orders as a severity marker): after M5b's medication code sets settle.
