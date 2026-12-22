# v1 Milestone 8: Investigator-built treatments, outcomes and covariates, Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** Draft for Steve's review. Do not start until he approves the spec and PR 27 (M7) has merged.

**Goal:** An investigator can define treatments, outcomes, covariates and eligibility rules from the diagnoses, medications and labs in their own download, and compare drug vs. none, drug A vs. B, or a shorter vs. longer course.

**Architecture:** A custom variable is a library entry stored in the study file. `lib_for_study(study)` merges the shipped library with the study's custom variables, so compile, Table 1, models and outputs treat them alike. A custom medication set is stored like a shipped strategy set and compiled by the same matching SQL. Duration is a separate analysis path (clone, censor, weight) fed by the same cohort SQL.

**Tech stack:** R, DuckDB, Shiny, WeightIt (unchanged). Duration uses `stats::glm` and base R resampling. No new packages.

**Spec:** `docs/superpowers/specs/2026-12-22-investigator-builder-design.md`. Glossary: `CONTEXT.md`.

> **Changed after this plan was written (Steve, 2026-12-22):** M8 goes to main by itself, without the iron study. T9 now compares built and signed-off steroids, iron deficiency by labs is part of T10, and no ready-made kidney injury outcome or creatinine set ships (Task 11). The design spec has the current wording.

## Order of work

Each part is its own branch and PR, and is useful without the next.

| Part | Contents | Needs |
|---|---|---|
| 0 | Check 27 on real data | Right heart failure (RHF) download, about 300 patients |
| 1 | Custom variables, diagnosis and medication builders, built treatments, T9 (iron sets) | PR 27 merged, Part 0 output |
| 2 | Labs, readmission, combining, eligibility, T9 (lab eligibility), T10 | Part 1 |
| 3 | Duration, T11 | Part 1. Check 27h supports it, with a check on each study's own drug (spec section 7) |

M6 (PR 22) Tasks 2 and 3 are absorbed by Tasks 1, 2 and 5 here. The rest of M6 can run after Part 1.

## Global constraints

- CLAUDE.md PHI rules hold. Real data is used only on Steve's machine, through scripts that print aggregates only (1 to 10 shown as "<11").
- Study files hold definitions only: no counts, IDs or dates.
- User text and labels from the data never reach SQL as pasted text. They go through registered tables, as code sets do today. Ids match `^custom(_var)?_[0-9]+$`.
- Old study files open unchanged, and existing studies compile to identical SQL (snapshot tests).
- Constants go in `R/const.R` with their source. Screen text goes in `inst/text/help.yaml` and follows CONTEXT.md.
- Text says "ordered", never "received" or "given".
- No season, month, week or weekday in any definition.

## Shared interfaces

```r
# Study file (bump PE_STUDY_SCHEMA)
custom_codesets: list(id, title, kind = "icd10" | "medication" | "lab", rows)
#   existing ICD-10 sets have no kind and `codes`; read them as kind "icd10"
#   medication rows: field, value, match, include (TRUE/FALSE)
#     field: therapeutic_class | pharm_class | pharm_subclass | drug | route
#   lab rows: field (loinc | name | unit), value
custom_variables: list(id, title, what, set, when, rule, parts)
#   what: dx | med | lab | readmit | combine
#   when: a named window (below), with `days` or `from_day` where needed
#   rule: list(type = "any" | "cutoff" | "change", stat, op, value, value2, unit)
#   parts: ids of other custom variables, for what = "combine"

lib_for_study(study)                 # -> pe_library (shipped + custom)
study_add_custom_variable(study, v)  # -> study, attr "new_id"
cv_windows(what, role, study)        # -> the `when` choices allowed, with labels
cv_sentence(study, id)               # -> the one sentence shown and exported
cv_preview(con, study, id)           # -> yes / no / not measured counts, no outcomes
med_catalog(con)                     # -> tree rows: classes, drug, route, n_patients
lab_catalog(con)                     # -> name, loinc, unit, n_patients
```

| `when` | Window relative to time zero | Roles |
|---|---|---|
| `baseline` | -365 to 0 (diagnosis: POA rule on the study admission) | covariate, exposure, eligibility |
| `principal` | the study admission's principal diagnosis | exposure, Table 1 |
| `active_t0` | outpatient order started before 0 and not stopped | covariate, exposure, eligibility |
| `stay_after` | `from_day` to discharge | outcome |
| `within` | `from_day` to `days` | outcome |
| `after_discharge` | 1 to `days` from discharge | outcome |
| `complication` | study admission, POA = No | outcome |

`baseline` means "as of admission" when time zero is discharge or treatment start (M7's `adm_date`).

## Review focus

1. No baseline definition may read a row dated after time zero, including one typed into a study file by hand.
2. An order with a blank generic name must be findable, countable and matched by its order name.
3. Combination drugs must not merge with their first ingredient ("hydrocodone 5 mg-acetaminophen 325 mg" is not "hydrocodone").
4. "Not measured" must never become FALSE, including through "any of" and "all of".
5. No screen before the results shows an outcome count by treatment group.
6. A patient's two copies in a duration study must always be resampled together.
7. History missing because the download was limited must be unknown, never "no" and never "new user confirmed".
8. A stray `lib_load()` where a study is in hand makes a custom variable unknown at run time.

---

## Part 0: Check the real data

### Task 0: Check 27

**Files:** `tools/validate/builder_checks.R`, `tests/testthat/test-builder-checks.R` (both written with this plan, tested on synthetic data)

- [x] Aggregate tables: blank medication fields, class labels, stop dates and course length by order type (all drugs, antibiotics), lab completeness, baseline creatinine, hemoglobin and ferritin, vitals per stay.
- [x] Table reach: where each table's data starts, and the share of admissions with a full year before them. Baseline shares use only those admissions.
- [x] Vitals source: rows and patients by kind of encounter (inpatient, ED, other outpatient), rows with no encounter link, the share of encounters with a reading, and rows by year.
- [x] Steve ran it on the RHF download (2026-12-22). Shares are in `docs/validation-results.md`. Settled: collection times are usable, LOINC finds labs, the blank-generic-name rule is needed (3% of inpatient orders).
- [x] 27h: inpatient stop dates against the discharge day, for all drugs, antibiotics and IV loop diuretics. 27i: the kinds of encounters that diagnoses, orders and labs come from.
- [x] Steve reran it with full encounters, diagnoses and medications (2026-12-22). The scheduled end is usable and the discontinued date is not. Part 3 goes ahead with a check on each study's own drug.

---

## Part 1: Custom variables, medications and built treatments

### Task 1: Custom variables in the engine (from M6 Task 2)

**Files:** `R/study.R`, `R/study_custom.R`, `R/lib.R`, `R/compile.R`, `R/timing.R`, `inst/sql/var/dx_flag_principal.sql`, `inst/sql/var/dx_complication.sql`, `tests/testthat/test-custom-variables.R`

- [ ] Write failing tests: a POA = No code is never baseline and is a complication; a custom exposure, covariate, Table 1 variable and outcome each run through `build_analytic()` and `an_model()`; an old study file opens; a bad id, rule or role is refused in plain words.
- [ ] Add the schema fields, `study_add_custom_variable()`, validation, and `lib_for_study()`, which runs `.lib_validate()` on the merged list.
- [ ] Extend `timing_check()` so a custom variable is checked by its `when`, not by what the file claims.
- [ ] Add the two diagnosis templates with M6's rules. An exposure using `principal` that overlaps the qualifying set skips the diagnosis-rule sensitivity analysis, with the reason in the methods text (M6 call 5).
- [ ] Replace `lib_load()` with `lib_for_study()` at every study lookup. Justify each one left in a comment.
- [ ] Deleting a set that a variable uses is blocked, with the variable named.
- [ ] Snapshot tests: existing studies compile to identical SQL.

### Task 2: The drug catalog

**Files:** `R/catalog.R`, `inst/sql/derive/drug_name.sql`, `tests/testthat/test-catalog.R`

- [ ] Write failing tests for `drug`: "metformin 500 mg tablet" becomes "METFORMIN"; a blank generic name uses the order name; "hydrocodone 5 mg-acetaminophen 325 mg tablet" keeps both ingredients; a name that starts with a number is kept; upper and lower case merge.
- [ ] Build `d_drug`, one row per distinct source name with its `drug`, once per loaded database. Existing databases gain it on next open, without a reload.
- [ ] `med_catalog()`: class, subclass, drug, route, and patients. Missing classes read "No class recorded". Drugs under 11 patients fold into one "rare drugs" row per class.

### Task 3: Custom medication sets

**Files:** `R/study_custom.R`, `R/compile.R` (`.med_match`), `R/lib.R`, `tests/testthat/test-strategy.R`

- [ ] Write failing tests: class with one drug excluded; route filter; an excluded drug wins over an included class; a shipped set compiles to the same SQL as before.
- [ ] Extend `.med_match()` with therapeutic class, subclass, `drug` and `include = FALSE` rows. Cancelled and undated orders still never count.
- [ ] `study_validate()` accepts custom medication sets as `strategies$treat` and `strategies$control`.
- [ ] Refuse two treatments whose matched drugs and routes are identical. Warn when they overlap, naming the drugs. Patients with both follow M7 call 1.
- [ ] Refuse a treatment that shares matched drugs with the outcome or a covariate.

### Task 4: Medication variables

**Files:** `inst/sql/var/med_active_t0.sql`, `inst/sql/var/med_lookback.sql`, `inst/sql/var/med_start_after.sql`, `R/lib.R`, `tests/testthat/test-med-variables.R`

- [ ] Write failing tests on hand-built orders: stopped the day before admission is not active; no stop date and started 400 days ago is not active; an inpatient order on day 0 is not baseline; an outcome order on the last grace day doesn't count.
- [ ] Baseline templates: active at admission, and any order in the lookback.
- [ ] Outcome template: first order from `from_day`. Use the library's `at_risk` field to drop patients already on the drug at time zero, with a flow step.
- [ ] In a treatment-decision study, `from_day` can't be earlier than grace period + 1.

### Task 4b: Table reach

**Files:** `R/reach.R`, `R/feas.R`, `R/out_flow.R`, `inst/sql/study/new_user_med.sql`, `tests/testthat/test-reach.R`

- [ ] Write failing tests: a medication table that starts 100 days before admission gives "not known" for an order that isn't found, and "yes" for one that is; a full-history table changes nothing, so existing results stay the same.
- [ ] `table_reach(con)`: the start of each table's data (1st percentile of its dates, so stray early rows don't count), stored with the database.
- [ ] Also test whether each table's history includes outpatient encounters. A download with hospital encounters only can't confirm "new user" or "not on the drug".
- [ ] Inpatient orders in the washout and "active" rules end at the earlier of their two stop dates, and no later than their own discharge. The discontinued date alone is often months after discharge, so an old hospital order would look like current use.
- [ ] Baseline definitions return unknown when nothing is found and the table doesn't cover the lookback.
- [ ] Washout: count patients whose washout isn't fully covered at the new-user flow step, and add a sensitivity analysis without them. Above 20%, warn on screen and name the table.

### Task 5: The builder screens (includes M6 Task 3)

**Files:** `R/mod_builder.R`, `R/mod_medpicker.R`, `R/mod_codepicker.R`, `R/mod_exposure.R`, `R/mod_outcome.R`, `R/mod_covariates.R`, `inst/text/help.yaml`, `tests/testthat/test-app-builder.R`

- [ ] `mod_builder`: what, when, rule, name, live preview and sentence. `cv_windows()` decides which choices appear for the role.
- [ ] `mod_medpicker`: tree with search, include and exclude, routes ticked separately, "starts with" entry for unlisted drugs.
- [ ] Reuse `mod_codepicker` for diagnoses.
- [ ] Screen 4 (treatment decision): "Drug vs. no drug" or "Drug A vs. drug B", each from the signed-off list or built. The preview shows group sizes and matched drugs only.
- [ ] Screens 4 (association), 5 and 6: "Build your own" beside the library list.
- [ ] Edit and delete for saved definitions. An edit clears the results.
- [ ] Test at the app level that no preview contains an outcome count by group.

### Task 6: Methods text and exports

**Files:** `R/out_methods.R`, `R/out_items.R`, `R/out_tte.R`, `R/out_word.R`, `inst/text/methods/*`, tests

- [ ] `cv_sentence()` is the only source of a definition's wording, on screen and in exports.
- [ ] A supplementary table lists each built definition, with matched drugs and counts. The small-cell rule applies.
- [ ] Every built definition carries the "not signed off by the Build Team" label.

### Task 7: Part 1 acceptance

**Files:** `tools/synth/*`, `tests/synthetic/tiny/` (regenerated), `tests/testthat/test-t9.R`, `tests/testthat/test-app-e2e.R`, `tools/validate/t9_built_iron.R`, `docs/user-guide.md`, `CONTEXT.md`, `CLAUDE.md`

- [ ] Synthetic orders gain class, subclass and order name; some IV orders have a blank generic name; some names carry strength; some are combinations.
- [ ] T9a in CI: T6 rebuilt with investigator-made iron sets gives the same groups as the shipped sets.
- [ ] End-to-end test builds T9a through the screens.
- [ ] `t9_built_iron.R` runs the same comparison on real data and prints group sizes and the number of patients classified differently.
- [ ] Glossary terms for Steve's approval: custom variable, built treatment, active at admission.
- [ ] Steve builds T9a in the Mac app from the RHF download. Group sizes below the app's limits are expected; the check is that the right patients are found.

---

## Part 2: Labs, readmission and combining

### Task 8: Lab values

**Files:** `R/catalog.R`, `inst/sql/derive/lab_num.sql`, `inst/sql/var/lab_baseline.sql`, `inst/sql/var/lab_outcome.sql`, `tests/testthat/test-lab-variables.R`

- [ ] Write failing tests: "<5" settles "below 100"; ">1500" doesn't settle "above 2000"; "DEIDENTIFIED" and other text are not measured; another unit is left out and counted; the first of two day-0 values is used; no baseline gives an unknown change; a baseline of 0 gives an unknown ratio.
- [ ] `lab_catalog()`: names, LOINC and units with patient counts. The same LOINC under several names groups together, and names without LOINC stay visible.
- [ ] Baseline and outcome templates with first, last, highest and lowest value; cut-off (below, above, between) and change (amount, percent, ratio; rise or fall).
- [ ] A day-0 value collected after the first treatment order is not baseline (check 27: collection times are filled).

### Task 9: Vitals (removed)

Left out of this phase by Steve, 2026-12-22 (spec section 12). The number is kept so later task numbers don't change.

### Task 10: Readmission for a cause, and combining

**Files:** `inst/sql/var/readmit_cause.sql`, `inst/sql/var/combine.sql`, `R/study_custom.R`, tests

- [ ] Readmission: the existing `readmit_within` window plus a principal diagnosis in the set. The sensitivity analysis uses any position that is present on admission.
- [ ] Combine with "any of" or "all of", using SQL three-valued logic, so unknown stays unknown unless another part settles it. Parts must share a role. Refuse a definition that refers to itself, directly or through another.

### Task 11: Missing values, eligibility and AKI

**Files:** `R/compile.R`, `inst/sql/study/cand.sql`, `R/run.R`, `R/feas.R`, `R/mod_eligibility.R`, `inst/library/variables.yaml`, `inst/sql/var/aki_kdigo.sql`, tests

- [ ] Covariates: "Not measured" as a category. Outcomes: left out of the main analysis with a count, plus a sensitivity analysis counting them as no event.
- [ ] A feasibility warning when more than 20% of either group has no outcome value, or when the shares differ by more than 10 points.
- [ ] Screen 2: require or exclude a baseline definition. Separate flow steps for "not measured" and "did not meet".
- [ ] `aki_kdigo` as a DRAFT library outcome. If collection times are not usable, 48 hours is applied as 2 calendar days, and the label says so.

### Task 12: Part 2 acceptance

- [ ] T9b: iron deficiency by ferritin and TSAT as eligibility, in CI and on real data. Report the overlap with E61.1.
- [ ] T10: creatinine 1.5 times baseline and heart failure readmission, in CI with planted answers. The real-data script prints counts of patients found, missed and not measured. The effect estimate is tested on synthetic data only, unless the RHF cohort meets the app's limits.
- [ ] User guide and design spec updated.

---

## Part 3: Duration

Before starting, rerun check 27h. It now counts stays with an order that has no stop date separately from stays whose last order runs past discharge.

### Task 13: Courses

**Files:** `inst/sql/study/course.sql`, `R/compile.R`, `R/timing.R`, `tests/testthat/test-course.R`

- [ ] Write failing tests: overlapping orders count once; an IV to oral switch is one course; a 1-day gap continues and a 2-day gap ends it; the earlier of the discontinued date and the scheduled end is used; an inpatient order planned past discharge ends that day and counts as still on treatment; an order with no stop date makes the course unknown unless a later order continues it; discharge to another facility without a prescription is unknown; a discharge prescription over the length limit is unknown; a discharge prescription extends the course; one without an end date marks it unknown from discharge; an order that stops before it starts counts as cancelled; an order's first day is day 1.
- [ ] Produce per unit: start day, last known treated day, reason it ended (stopped, died, unknown at discharge).
- [ ] New time zero `treatment_start`, limited to the grace period, with covariates still as of admission.
- [ ] Refuse the study when fewer than `PE_MIN_KNOWN_COURSE` (0.80) of patients have a known last day of treatment in hospital, and say which orders caused it.
- [ ] Fallback: compute the share of matching discharge prescriptions with a usable stop. Below `PE_MIN_RX_STOP_SHARE` (0.80), use hospital days. Refuse when more than `PE_MAX_HOME_ON_DRUG` (0.50) go home on the drug under the fallback.

### Task 14: Clone, censor, weight

**Files:** `R/an_ccw.R`, `R/run.R`, `R/feas.R`, `tests/testthat/test-ccw.R`

- [ ] Write failing tests first, using simulated data with a known answer: with no true effect, the naive comparison is biased and the weighted one is close to zero; with a planted effect, it is recovered; deaths during treatment stay in both groups until the point where the groups' plans differ.
- [ ] `ccw_expand(course, strategies, horizon)`: one row per copy per day, with the censoring day.
  - The shorter group is censored on the first treated day past its upper limit.
  - Either group is censored when treatment stops before its lower limit.
  - Unknown at discharge is censored in both, unless the known days already settle the plan.
- [ ] `ccw_weights()`: pooled logistic model of staying uncensored, by group, on baseline covariates and day. Days on which a group can't be censored get probability 1. Stabilized, and truncated at the 1st and 99th percentiles.
- [ ] `ccw_effect()`: weighted risk by the horizon in each group, risk difference and ratio, percentile intervals from 500 resamples of patients (weights refitted each time) with a fixed seed and a progress bar.
- [ ] Feasibility: at least 50 uncensored copies per group at the end of the decision period, at least 10 events, a weight summary, and the share censored by reason.
- [ ] Sensitivity analyses: gap of 0 and 2 days; hospital days only when the main analysis used discharge prescriptions.
- [ ] Refuse discharge-anchored outcomes and any outcome without a date.

### Task 15: Duration screens and outputs

**Files:** `R/mod_exposure.R`, `R/mod_timezero.R`, `R/out_tte.R`, `R/out_methods.R`, `R/out_flow.R`, `inst/text/*`, tests

- [ ] Screen 4: "Shorter vs. longer course" with two day ranges. Refuse overlapping ranges.
- [ ] Preview: the spread of course lengths, and the share unknown at discharge. No outcomes.
- [ ] Results: risk curves by group, effect table, censoring table, protocol table naming the clone, censor and weight method with both citations, and the limitation from spec section 7.
- [ ] Under the fallback, titles and text all say "in hospital".

### Task 16: Part 3 acceptance

- [ ] T11 in CI on synthetic loop diuretic courses with a known null effect.
- [ ] T11 on the RHF download: course lengths, the share unknown at discharge, whether the fallback was used, group sizes. Steve runs it.
- [ ] User guide chapter on duration, including when not to use it.

## After each part

- Full suite with `NOT_CRAN=true`, and the data guard.
- A review of the whole branch, one fix pass, then a PR.
- Steve tries the part on the RHF download before the next one starts.
