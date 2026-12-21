# v1 Milestone 5b: Medication treatment strategies and a Fresno T5, Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Pathway B (treatment-decision questions) works on Fresno data. A treatment strategy is a medication ordered during the stay within the grace period, and the new T5 runs end to end: systemic corticosteroids within the grace period vs none in community-acquired pneumonia (CAP) admissions, with death at 30 days as the outcome.

**Why (2026-12-21):** On the real exports, every CPT billed on an inpatient admission carries the admission date (check 20: 357,243 lines, 100% on day 0). Billing therefore can't place a treatment in the grace period. Fresno data also has no surgical procedures. Medication orders do carry real dates and times (check 22: 333,382 orders on 5,229 admissions, with start dates spread over the stay: day 0 30%, day 1 22%, day 2 8%, days 3 to 7 20%, day 8 or later 20%). The pharmaceutical class field is filled and includes GLUCOCORTICOIDS. Steve chose medication strategies on the decision card (2026-12-21).

**Architecture:** Same engine as M5. A strategy code set gains a second kind, `medication`, matched on medication order fields instead of CPT codes. `strategy.sql` and `new_user.sql` each get a medication variant, and the compiler picks the variant by the code set's kind. CPT strategies stay for exports whose billing dates are real (UCSF), and the TAVR test stays as the CPT-path engine test. Everything downstream (IPTW, outputs, screens) is unchanged.

**Spec:** the M5 plan `docs/superpowers/plans/2026-12-21-v1-m5-pathway-b.md` and the design spec §6 screen 4, §8 T5, §12.

## Target trial for the new T5 (verified on PubMed, 2026-12-21)

- **STEP:** Blum et al., Lancet 2015;385:1511-8, [doi 10.1016/S0140-6736(14)62447-8](https://doi.org/10.1016/S0140-6736(14)62447-8). Adults admitted to hospital with CAP were randomised within 24 h of presentation to prednisone 50 mg daily for 7 days or placebo (n = 785). Prednisone shortened time to clinical stability. Mortality was not the primary endpoint. This is the closest trial to a ward CAP population, which is what the Fresno data can identify.
- **Severe CAP trials:** CAPE COD (Dequin et al., NEJM 2023;388:1931-41, [doi 10.1056/NEJMoa2215145](https://doi.org/10.1056/NEJMoa2215145), hydrocortisone in ICU patients) and ESCAPe (Meduri et al., Intensive Care Med 2022, [doi 10.1007/s00134-022-06684-3](https://doi.org/10.1007/s00134-022-06684-3), methylprednisolone in ICU patients) disagree on mortality. Both enrolled ICU patients. The export has no ICU flag, so T5 doesn't emulate them.
- **T5 is a software test, not a study.** Its job is to show that the pathway runs correctly, balances covariates and reports conditional effects. Its result is not a finding.

## Calls made in this plan (Steve can override)

1. **The order is the treatment.** The export has medication orders, not administrations, so a patient counts as treated when a qualifying order for the stay has a start date in [T0, T0 + grace]. The methods text says "ordered", not "received".
2. **Inpatient orders only for the arm.** The order must have mode "Inpatient" and be linked to the admission's encounter. Check 22 shows nearly every admission has inpatient orders.
3. **The washout counts any order.** New users have no qualifying order, inpatient or outpatient, with a start date in the washout window before admission. This drops people on chronic steroids.
4. **Medication code sets match on pharmaceutical class plus route.** Each row is a field and a value: pharmaceutical class, generic name, or route. The first set is `glucocorticoid_systemic_v1`: class GLUCOCORTICOIDS, with oral, intravenous or intramuscular route only, so inhaled, topical, ophthalmic and joint injections don't count. It is DRAFT until Steve signs it off, and check 23 lists the real route labels first.
5. **CAP code set `cap_v1` (DRAFT).** ICD-10-CM J13, J14, J15, J16, J18, and J12 except J12.82 (COVID-19 pneumonia), present on admission. COVID-19 (U07.1) is an exclusion, because dexamethasone has been standard care for hypoxic COVID-19 since RECOVERY. Aspiration pneumonia (J69.0) is left out.
6. **T5 settings.** The grace period is 1 day, matching STEP's 24-hour window; the app default stays at 2. The washout is 90 days rather than 365, because a 365-day steroid washout drops anyone with a past short course. The outcome is death at 30 days, adjusted for the default covariates.
7. **Synthetic data, generator version 5.** It adds CAP admissions and steroid orders whose timing mimics check 22, with confounding by age and comorbidity so that weighting has work to do.

## Global Constraints

- Everything in M5's Global Constraints still holds.
- No free-text medication names are printed from real data. Check 23 reports labels only through `.fc_labels`, which folds anything rare or long.
- A medication code set stores field/value rows only: no doses, no free text from the export.

## Review Focus

1. An order whose start date is missing or before T0 (continued home medications) must not count as treatment in the grace period.
2. An order discontinued before its start date (cancelled) must not count. Use the discontinued date when present.
3. A patient with orders on two overlapping admissions must count only for the study admission's encounter.
4. Route labels that vary in spelling or case ("Oral", "ORAL", "PO") must match through the code set's normalisation (trim + upper case).
5. A CPT strategy run on an export with day-0-stamped billing must warn. The app checks whether every billed date on the cohort's admissions equals the admission date, and if so it shows a soft fail saying that billing dates can't time the treatment.

---

### Task 1: Check 23 on real data (CAP and steroids)

**Files:** `tools/validate/fresno_checks.R`, `tests/testthat/test-fresno-checks.R`

Check 23 reports aggregates only: CAP cohort sizes (POA rule and principal rule, with and without COVID); glucocorticoid order route labels and pharmaceutical subclasses on CAP admissions; days from admission to the first systemic glucocorticoid order (bins 0, 1, 2, 3-7, 8+); the share of CAP admissions with an outpatient or inpatient glucocorticoid order in the 90 and 365 days before admission; and the share of orders discontinued on or before their start date. Steve runs it before Task 2 fixes the route list.

### Task 2: Medication code sets

**Files:** `inst/codesets/index.yaml`, `inst/codesets/glucocorticoid_systemic_v1.csv`, `inst/codesets/cap_v1.csv`, `R/lib.R` (validate the `medication` kind), `docs/codesets.md`, tests.

Medication CSV columns: `field` (pharm_class | generic_name | route), `value`, and `match` (exact). In the index, the set has `kind: medication` and `role: strategy`. Both new sets are DRAFT.

### Task 3: Engine

**Files:** `inst/sql/study/strategy_med.sql`, `inst/sql/study/new_user_med.sql`, `R/compile.R`, `tests/testthat/test-strategy.R`.

- `strategy_med.sql`: treated = an inpatient order on the unit's encounter whose start date falls in [T0, T0 + grace], whose pharmaceutical class or generic name matches the set and whose route is in the set's routes, and which was not discontinued before its start date. `treated_day` and `died_in_grace` work as in M5.
- `new_user_med.sql`: any matching order, inpatient or outpatient, with a start date in [T0 − N, T0 − 1].
- The compiler picks the variant by the code set's kind.
- Tests cover each Review Focus line 1 to 4 on hand-built `std_medication_orders` rows.

### Task 4: Billing-date guard for CPT strategies

**Files:** `R/feas.R`, `R/run.R`, tests.

Review Focus 5: a soft fail named `billing_dates`, raised when every billed CPT service date on the cohort's admissions equals the admission date.

### Task 5: Synthetic data v5 and the new T5

**Files:** `tools/synth/generate.R`, `tests/synthetic/tiny/` (regenerated), `tests/testthat/helper-*.R`, `tests/testthat/test-t5.R`, `tests/testthat/test-app-e2e.R`.

T5 becomes CAP with steroids within 1 day vs none, death at 30 days, 90-day washout. The TAVR test moves to `test-strategy.R` as the CPT-path test. The T5 end-to-end test switches to the new study.

### Task 6: Screens, methods text and docs

**Files:** `R/out_methods.R`, `inst/text/methods/tte.md`, `R/out_tte.R` (protocol), `inst/text/help.yaml`, the design spec §12, `CLAUDE.md`.

The methods say "identified from inpatient medication orders (orders, not administrations)". The strategy list on screen 4 shows medication sets first.

## After the last task

- The full suite (`NOT_CRAN=true`) and the data guard pass.
- A fresh reviewer checks the whole branch, followed by one fix pass.
- Open a PR. Steve signs off the two code sets and runs the new T5 on real data in the Mac build.
