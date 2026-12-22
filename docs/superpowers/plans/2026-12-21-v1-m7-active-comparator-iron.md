# v1 Milestone 7: Active comparator at discharge, and T6 (IV vs oral iron in heart failure), Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Pathway B can compare two treatments (an active comparator) instead of a treatment against none, with time zero at discharge. Test T6 runs end to end: in heart failure admissions (anemia included and adjusted for, see "Change after real data"), IV iron during the stay vs oral iron, with readmission within 30 days of discharge as the outcome.

**Why (Steve, 2026-12-21):** Steve asked for this as the next pathway B test once the CAP steroid test (M5b) is done. On the decision card he chose time zero at discharge. Oral iron is usually prescribed at discharge, and readmission is counted from discharge, so time zero at admission would put most oral iron in neither group.

**Architecture:** The M5b medication engine stays. Four things are added:
- A study's comparison strategy may be a second medication code set (`strategies$control`) instead of `"none"`.
- Time zero may be the discharge date (`time_zero$anchor = "discharge_date"`).
- The treatment window for a discharge time zero is the stay itself, from admission through the discharge date, including discharge prescriptions.
- Patients who received neither treatment leave the cohort as a flow step.

Covariates stay measured as of admission. Outcomes are measured from time zero (discharge), which `readmit_30d` already does.

**Tech stack:** R 4.6, DuckDB, WeightIt/cobalt/marginaleffects (unchanged), Shiny.

**Spec:** the design spec `docs/superpowers/specs/2026-12-16-patientexploring-design.md` (§6 screen 4, §8 test cases, §12 calls), plus the M5 and M5b plans beside this one. Glossary: CONTEXT.md (PR 20).

## Change after real data (Steve, 2026-12-22)

Check 25 and check 28 on a right heart failure export (about 330 patients) showed the planned cohort can't be studied at Fresno: E61.1 was coded for fewer than 11 patients, and none of the 209 patients without anemia got IV iron during the stay (IV iron went mostly to patients with anemia). Steve chose to **include patients with anemia and adjust for it**. T6 now:

- has no anemia exclusion and, pending Steve's answer, no iron deficiency code requirement (the iron order marks the clinician's diagnosis; `also_required` stays in the engine and is tested);
- adds the library covariate `anemia` (D50-D64, not D57.3, present on admission or in the 365 days before), measured before any treatment in the stay;
- uses the washout stop rule "earlier of scheduled end and discontinued date" (discontinued dates on hospital orders are often stamped months after discharge);
- runs identically on an export without labs or billing, so a smaller download (heart failure patients with any iron order, full history, no labs or billing) gives the same analysed group.

The original question (iron deficiency without anemia, as in IRONOUT-HF's population) stays answerable on synthetic data and in exports where E61.1 is coded.

## Target trials (verified on PubMed, 2026-12-21)

- **AFFIRM-AHF:** Ponikowski et al., Lancet 2020;396:1895-904, [doi 10.1016/S0140-6736(20)32339-4](https://doi.org/10.1016/S0140-6736(20)32339-4).
  - Population: hospitalised for acute heart failure, iron deficiency (ferritin <100, or 100-299 with TSAT <20%), LVEF <50%.
  - Randomised before discharge to IV ferric carboxymaltose or placebo.
  - Result: fewer heart failure hospitalisations (RR 0.74), no difference in cardiovascular death.
  - It is the closest design to time zero at discharge.
- **IRONMAN:** Kalra et al., Lancet 2022;400:2199-209, [doi 10.1016/S0140-6736(22)02083-9](https://doi.org/10.1016/S0140-6736(22)02083-9). IV ferric derisomaltose vs usual care in heart failure with LVEF ≤45%; primary outcome RR 0.82 (0.66 to 1.02).
- **IRONOUT-HF:** Lewis et al., JAMA 2017;317:1958-66, [doi 10.1001/jama.2017.5427](https://doi.org/10.1001/jama.2017.5427). Oral iron did not improve peak VO2 in HFrEF with iron deficiency. This is why oral iron is a meaningful comparator.
- **No trial compares IV with oral iron head to head on readmission** in this population. T6 emulates "IV iron before discharge vs oral iron at discharge" and states that in the protocol table.
- **T6 is a software test, not a study.** The ejection fraction is not in the export, so T6 can't restrict to reduced EF the way the trials did. The protocol table says so.

## Calls made in this plan (Steve can override)

1. **Active comparator.** The intervention is IV iron and the comparison group is oral iron.
   - IV iron: any IV iron order for the stay.
   - Oral iron: an oral iron order for the stay or a discharge prescription, with no IV iron.
   - A patient with both counts as IV iron. IV is the decision being emulated; oral iron at discharge after an IV dose is common follow-on care.
   - A patient with neither leaves the cohort at a new flow step: "Received one of the two strategies".
2. **Time zero = discharge date** (Steve's card, 2026-12-21).
   - The treatment window is [admission date, discharge date]. An order counts if its start date falls in that window, or if it was ordered in that window as a discharge prescription.
   - A discharge prescription is an outpatient-mode order on the admission's encounter, or ordered on the discharge date; check 25 decides which spelling is real.
   - Cancelled orders and orders without a start date never count (as in M5b).
   - No grace period after discharge in v1. Grace days after discharge are a later option, for IV infusions given in clinic after discharge.
3. **Who is eligible at discharge.**
   - Patients who die in hospital or are discharged to hospice are left out. You can't be readmitted from either, and in a trial they would not be randomised at discharge.
   - The enrollment window uses the discharge date plus the outcome's follow-up.
   - The flow shows the step: "Alive at discharge, not to hospice".
4. **Covariates are measured as of admission**, with the same windows as today, so nothing caused by the treatment during the stay is adjusted for. Outcomes are measured from time zero (discharge). In-hospital death and LOS are not offered as outcomes when time zero is discharge.
5. **Washout.** No IV or oral iron order running in the 90 days before admission (M5b rule: started before admission and stopped on or after admission − 90).
   - This drops people already on iron, so T6 compares starting IV vs starting oral iron.
   - The app default washout stays at 365. T6 uses 90.
6. **Cohort (all DRAFT until signed off):**
   - **Heart failure** (`hf_v1`): I50.x, I11.0, I13.0, I13.2, coded and POA not N (Steve's rule).
   - **Iron deficiency** (`iron_deficiency_v1`): E61.1 (iron deficiency without anemia), POA not N. It is a second required diagnosis on the same admission: a new eligibility field, `also_required` (a list of condition sets, all needed).
   - **Anemia exclusion** (`anemia_v1`): D50 to D64 present on admission (POA not N). This also removes iron deficiency anemia, D50.x, which matches Steve's "iron deficiency but not anemia".
   - Lab-defined iron deficiency (ferritin, TSAT) and hemoglobin-defined anemia come later (see "Later"). Check 25 counts how often those labs exist, so we know whether that is feasible.
7. **Iron code sets (DRAFT; values from check 25):**
   - `iron_iv_v1`: generic names iron sucrose, ferric carboxymaltose, ferumoxytol, ferric derisomaltose, sodium ferric gluconate, iron dextran; IV/injection routes.
   - `iron_oral_v1`: ferrous sulfate, ferrous gluconate, ferrous fumarate, polysaccharide iron complex, iron bisglycinate/carbonyl iron; oral route.
   - Ferric citrate is left out: it is prescribed as a phosphate binder in kidney disease, not for iron repletion.
   - Matching is on generic name, because a pharmaceutical class of "iron" may lump IV and oral together. Check 25 shows the real labels.
8. **Outcome:** `readmit_30d` (all-cause readmission within 30 days of discharge, CHS hospitals only).
   - Heart-failure-specific readmission (the trials' outcome) needs a custom outcome. It waits for M6's custom variables (PR 22) and is listed under "Later".
   - Death within 30 days of discharge is offered as a second outcome.
9. **Same check numbering as M6.** M6 (PR 22) uses check 24, so this plan's check is 25.

## Global Constraints

- Everything in M5 and M5b's Global Constraints still holds: PHI rules in CLAUDE.md, aggregates only from real data with 1-10 shown as "<11", no free text, constants in `R/const.R`, words from CONTEXT.md.
- Check 25 prints drug, route and lab names only through `.fc_labels`, which folds anything rare or long. No lab values are printed, only counts and shares of admissions with the test.
- `strategies$control = "none"` keeps working exactly as in M5/M5b: every existing study file and test still passes unchanged.
- A study with time zero at admission compiles to the same SQL as before (snapshots unchanged).

## Review Focus

1. A patient with an IV iron order on day 2 and an oral iron discharge prescription must be in the IV group, once.
2. A patient who died in hospital must not appear in the cohort when time zero is discharge, even if iron was ordered.
3. An oral iron order on a *later* admission or a clinic visit after discharge must not count for this stay.
4. With time zero at discharge, covariates (age, Elixhauser) must still be measured as of admission, and readmission counted from discharge (day 1 to 30). A same-day transfer must not count as a readmission; that is the existing `readmit_within` rule, and it must still hold.
5. A study file with `control = "none"` and time zero at admission must give byte-identical SQL to M5b.

---

### Task 1: Check 25 on real data (heart failure, iron, labs)

**Files:** `tools/validate/fresno_checks.R`, `tests/testthat/test-fresno-checks.R`.

Five new aggregate tables. Each covers first HF admissions (POA not N) in the enrollment window, with a discharge alive and not to hospice.

- [ ] `hf_iron_cohort`: HF admissions; with E61.1; with any D50-D64; with E61.1 and no D50-D64 (the T6 cohort); readmitted within 30 days (share).
- [ ] `hf_dispositions`: discharge disposition labels on HF admissions (folded), so the hospice spelling for call 3 comes from real data. The app has no hospice rule yet.
- [ ] `hf_iron_orders`: iron orders on T6-cohort admissions and on all HF admissions, by generic name (folded), route, mode, and pharm class. This shows the real labels for the two code sets.
- [ ] `hf_iron_timing`: iron orders on those admissions by start date relative to admission and discharge: before admission, during the stay, discharge day, after discharge, no start date. Also, discharge prescriptions: outpatient-mode orders on the admission encounter, and orders placed on the discharge date.
- [ ] `hf_iron_groups`: T6 cohort split into IV, oral only, neither, and both. Plus the same split in all HF admissions without anemia that had any iron order, as a fallback cohort in case E61.1 is rarely coded.
- [ ] `hf_iron_labs`: share of HF admissions with ferritin, TSAT (or iron + TIBC), and hemoglobin measured during the stay, and in the 365 days before. Matched by LOINC code (ferritin 2276-4, TSAT 2502-3, iron 2498-4, TIBC 2500-7, hemoglobin 718-7) and by folded lab common name.
- [ ] Synthetic run returns all five tables with no counts of 1 to 10 shown raw; the test checks names and suppression only.
- [ ] Steve runs it on an HF export and pastes the output.

### Task 2: Code sets (DRAFT)

**Files:** `inst/codesets/{hf_v1,iron_deficiency_v1,anemia_v1,iron_iv_v1,iron_oral_v1}.csv`, `index.yaml`, `docs/codesets.md`, tests.

- [ ] Condition sets as in call 6; medication sets as in call 7, with route and generic-name values taken from check 25's output.
- [ ] Tests: E61.1 is not matched by `anemia_v1`, and D50.9 is. Ferric citrate is in neither iron set. Each medication set passes `.codeset_check_medication`.

### Task 3: Time zero at discharge

**Files:** `R/study.R`, `R/compile.R`, `inst/sql/study/cand.sql`, `units.sql`, `R/timing.R`, `R/mod_timezero.R` (screen 3), `inst/text/help.yaml`, tests.

- [ ] `time_zero$anchor` takes `"admission_date"` (default) or `"discharge_date"`. Discharge is pathway B only; pathway A refuses it with a plain message.
- [ ] `s_units` gains `adm_date` and keeps `t0`. Covariate templates read `adm_date` for their windows. Outcome templates read `t0`.
  - Review Focus 4: a test where an Elixhauser code coded only on a later admission is not counted, and a readmission on discharge day + 1 is.
- [ ] A discharge time zero drops in-hospital deaths and hospice discharges (flow step), and the enrollment window bounds the discharge date. The hospice labels become `PE_HOSPICE_DISPOSITIONS` in `R/const.R`, sourced to check 25.
- [ ] Outcome choices with a discharge time zero leave out in-hospital death and LOS.
- [ ] Snapshot tests: every existing study compiles byte-identically (Review Focus 5).

### Task 4: Active comparator

**Files:** `R/study.R`, `R/compile.R`, `inst/sql/study/strategy_med.sql` (or a sibling `strategy_med2.sql`), `new_user_med.sql`, `R/an_prep.R` (group labels), `R/out_methods.R`, `inst/text/methods/tte.md`, `R/out_tte.R`, `R/mod_exposure.R` (screen 4), tests.

- [ ] `strategies$control` is `"none"` or a medication set id with role `strategy`, different from `treat`. Validation refuses the same set twice, or a CPT set as an active comparator.
- [ ] The arm SQL computes `treat_hit` and `control_hit` over the treatment window (call 2), then `treated = treat_hit`. A unit with neither is dropped at a flow step. A unit with both is treated (call 1, Review Focus 1).
- [ ] The washout covers both sets.
- [ ] Group labels: the comparison group is the control set's label, not "No treatment".
- [ ] Methods and protocol wording: "IV iron during the stay vs oral iron, identified at discharge", "patients who received neither were not eligible", and "time zero was the discharge date".
- [ ] Screen 4: a "Compare with" choice, either "No treatment" or a second strategy list. Help text explains active comparators.
- [ ] Tests on hand-built rows: Review Focus 1-3, and neither → dropped.

### Task 5: Synthetic data v6 and T6

**Files:** `tools/synth/sql/*`, `tools/synth/generate.R`, `tests/testthat/helper-*.R`, `tests/testthat/test-t6.R`, `tests/testthat/test-app-e2e.R`, `tests/synthetic/tiny/` (regenerated).

- [ ] Plant HF admissions, about 20% with E61.1, some with D50-D64.
  - Iron orders: IV during the stay, oral at discharge (outpatient mode on the admission encounter, per check 25's real spelling), and some with neither.
  - Confounding: IV iron given more to older patients with more comorbidity. Readmission depends on age smoothly, with no treatment effect (true RD 0).
- [ ] T6 runs end to end. IPTW moves the crude risk difference toward 0, and the CI covers 0. The flow shows "Received one of the two strategies" and "Alive at discharge".
- [ ] The e2e click-through runs T6 instead of (or beside) the CAP test, if time allows within CI's limit.

### Task 6: Docs, spec, review

- [ ] Design spec §8 gets a T6 row and §12 the M7 calls. CONTEXT.md gets the terms "active comparator" and "time zero at discharge" (proposed; Steve approves wording).
- [ ] Full suite with `NOT_CRAN=true`, data guard, an opus whole-branch review, one fix pass, then a PR.

## Later (not in M7)

- **Lab-defined eligibility and groups.** For example: iron deficiency = ferritin <100, or 100-299 with TSAT <20%; anemia = hemoglobin <13 g/dL (men) or <12 (women), WHO.
  - This needs a lab variable kind (latest value in a window, with units checked).
  - The screens need a lab picker. It should reuse M6's custom-variable design (PR 22), so a lab rule is a custom variable like a code-set rule.
  - Check 25's lab counts tell us whether it's worth it.
- **Heart-failure readmission** as a custom outcome (needs M6).
- **Grace days after discharge**, for clinic IV iron.
- **Restriction by ejection fraction**, which is not in the export.
