# Validation results

Results of the design spec's real-data test cases. Run on Steve's machine; only
shares and summary statistics are recorded here, never patient-level data or counts.

## T4: app cohort vs the cocci study (2026-12-20)

Compared: the app's first B38-coded, present-on-admission inpatient admission (adults,
admitted 2020-06-01 to 2024-05-31) against the cocci-cohort patients whose index encounter
was an inpatient admission (Steve's choice, 2026-12-20). Script: `tools/validate/t4_cocci.R`.

| Measure | Result |
|---|---|
| Cohort overlap | 87% of the app's cohort and 88% of cocci's admitted subset were in both |
| Same index admission, among patients in both | 97.6% |
| Median age, female share, in-hospital deaths (patients in both) | identical |
| Charlson (Quan 2011 weights) within 1 point (patients in both) | 90.1% |
| Mean Charlson, app vs cocci | 1.91 vs 1.57 |

**Interpretation.** The two pipelines agree on who is in the cohort, which admission is the
index admission, and the outcome. The higher app Charlson is expected: the app looks back
365 days plus present-on-admission diagnoses on the index stay, while cocci looks back 90 days
(`data/sql/03a_comorbidities_diagnoses.sql`: index date - 90 to + 1 day). Patients in only one
cohort come from the different cohort rules (the app's POA requirement and first B38 admission
vs cocci's first B38 diagnosis followed by an inpatient index encounter).

**Verdict:** pass.

## Check 27: can investigators build their own definitions? (2026-12-22)

Script: `tools/validate/builder_checks.R`, run on a right heart failure export limited to recent
encounters, except vitals, which were exported without that limit.

| Measure | Result |
|---|---|
| Inpatient orders with a blank generic name (all had an order name) | 3.3% |
| Orders with a blank class, subclass or route | 0% |
| Discharge prescriptions with a stop date: all drugs / antibiotics | 86.2% / 98.7% |
| Discharge antibiotic prescriptions running over 30 days | 27.6% |
| Inpatient antibiotic orders whose stop falls after discharge | 61.3% |
| Lab results with a LOINC code / a collection time / a plain number | 100% / 100% / 89.6% |
| Creatinine in the year before, among admissions with a year of labs before them | 78.4% |
| Ferritin in the year before / during the stay (same admissions) | 39.1% / 21.2% |
| Admissions with a full year of orders before them | 43.6% |
| Admissions with a weight on the stay / year before / 90 days after discharge | 1.4% / 19.6% / 8.9% |

**Interpretation.** Drugs and labs can be found reliably. Inpatient stop dates, taking the discontinued
date first, could not be used, which led to the rerun below. Vitals come almost entirely from home care
and clinic visits, so they don't describe the hospital stay. The export held almost no outpatient
encounters, so prescriptions written in clinic are probably missing from it.

### Rerun with all encounters, diagnoses and medications (27h, 27i)

| Measure | Antibiotics | IV loop diuretics |
|---|---|---|
| Scheduled end between the start and the discharge day | 89.6% | 95.2% |
| Scheduled end 1-7 days after discharge / later | 3.5% / 0% | 2.6% / 0% |
| Discontinued date more than 30 days after discharge | 51.3% | 54.1% |
| Stays whose last order stops on or before the discharge day | 77.0% | 91.2% |

Medication orders now come from outpatient encounters too (21% of orders, 88% of patients).

**Interpretation.** The scheduled end is usable for inpatient orders, and the discontinued date is not.
Antibiotics as a whole just missed the 80% bar set beforehand. That bar counted patients who were still
on treatment at discharge as failures, so it is replaced by a check on each study's own drug and cohort
(M8 design, section 7).
