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
