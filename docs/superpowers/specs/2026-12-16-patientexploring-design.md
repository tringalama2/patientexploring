# PatientExploring: design spec

**Status:** Final for handoff to development (v1 scope). Decisions from Steve's review on 2026-12-16 are folded in. **v1 is Fresno-only (FRESNO_PEDB)**, built to support local research for the San Joaquin Valley.
**Date:** 2026-12-16
**Owner:** Steve (UCSF Fresno IM Residency)

---

## 1. Intent

Residents without coding experience should be able to take a PatientExploreR (PEDB) export, answer a basic clinical research question, and come away with what an abstract needs: a **Table 1** and **one regression**, along with a methods paragraph that holds up under review.

Right now that takes a programmer. The cocci-cohort project needed about 18 SQL scripts and several R scripts. Most residents would otherwise fall back on Excel pivot tables, which leads to common design errors: immortal time bias, covariates measured after the exposure, and complications counted as comorbidities.

The tool's core idea is to **keep the statistics simple and let the software enforce the design rigor.** Every study is framed with the target trial emulation (TTE) protocol (Fourati et al., *Eur J Prev Cardiol* 2026, doi:10.1093/eurjpc/zwag267). The timing rules are applied by the software, so the resident doesn't have to know them.

**v1 data scope:** UCSF Fresno data (FRESNO_PEDB, Community Health System Epic) only. Nothing in v1 may depend on a table or field that exists only in UCSF SF data. SF support is a later version.

Exemplars for the kind of question and output: National Inpatient Sample (NIS) publications, which typically look at trends, disparities, or the effect of a comorbidity on in-hospital outcomes.

## 2. Goals, non-goals, anti-goals

**Goals (v1)**
- A resident with PEDB CSVs and no coding experience gets from raw files to Table 1 plus a regression in under an hour.
- Two pathways that share one interface:
  - **A. Association:** the exposure is a characteristic or condition (e.g., cirrhosis, race, insurance) and the analysis is a regression.
  - **B. Treatment decision (TTE):** the exposure is an actionable choice (e.g., steroids vs. no steroids in pneumonia, drug A vs. drug B) and the full TTE protocol applies.
- Time-zero alignment is enforced by construction. A covariate measured after time zero can't be selected.
- Outputs can go straight into an abstract or manuscript: Table 1, a regression table, a methods paragraph, the protocol table (pathway B), and a cohort flow diagram.
- Handles PEDB exports of 1 to 4 GB (millions of rows) on an ordinary Mac or Windows laptop.
- Runs fully locally, so no patient data leaves the machine.
- Installs without administrator rights.

**Non-goals (v1)**
- g-computation, g-estimation, sequential trial emulation, clone-censor-weight, per-protocol/IPCW analyses, or competing-risks models.
- Multiple imputation. v1 reports missingness and runs complete-case analysis.
- Free-form SQL or scripting.
- Building cohorts from scratch. The PatientExploreR GUI already does the first cut (ICD-10 codes and age, Fresno/SF/both). This tool starts from that export.
- Multi-user, server, or cloud hosting.
- UCSF SF (Health PEDB) data and any SF-only table or field (see §4.1).

**Anti-goals (would count as failure even if the tool works)**
- Output that reads causally when the design doesn't support it. For example, writing "cirrhosis *causes*" or reporting a "treatment effect" for race.
- Silently producing a regression with too few events per variable, or with groups that don't overlap.
- Any route by which PHI ends up in git, a log file, or a crash report sent off the machine.
- A tool that only Steve can maintain. The code and docs have to be understandable to a future chief resident or analyst who comes after him.

## 3. Constraints

| Constraint | Source | Design consequence |
|---|---|---|
| Users are residents with no coding experience | Steve | A wizard with plain-language help on every screen and no syntax. |
| Data is 1 to 4 GB of CSVs; large tables are split across several files | Steve, PEDB export limits | A native DuckDB engine and a loader that combines `labs_1of3.csv`-style splits into one table. |
| Must run on Mac and Windows | Steve | A cross-platform runtime is needed (see §5). |
| Prefer no admin rights | Steve | The runtime is bundled inside the app, with no system install. |
| PHI | IRB/HIPAA | Local only, no telemetry, and the project folder lives next to the data, outside any git repository. |
| Dates shifted 0 to 364 days per patient | PEDB dictionary (`DEID Method = DATE SHIFT`) | Day intervals within a patient are exact. Calendar years are fuzzy by up to 1 year (`*_Year` fields come from shifted dates). Trend analyses carry an automatic caveat. |
| Ages over 89 set to 90 | PEDB dictionary (`Patient_Age`) | Age is capped at 90 in Table 1, with a footnote. |
| v1 uses FRESNO_PEDB only: 713,824 patients with at least one Jun 2020 to May 2025 encounter at a CHS site involving a UCSF Fresno provider, with their full CHS history; data through May 31, 2025 | Steve, PEDB description | The loader keeps only Fresno rows (`Data_Source`) and warns if it finds SF rows. Time zero is restricted to the enrollment window (§4.1). |

## 4. Data inputs

The PEDB field dictionary (Aug 2025) lists 22 tables. v1 uses these:

| Table | Used for | Key fields |
|---|---|---|
| PATIENTS, PATIENT_RACE | Demographics, death | `Patient_ID`, `Patient_Sex`, `Patient_Ethnicity_Derived`, `Patient_Race_Derived`, `Patient_Birth_Date`, `Patient_Death_Date`, `Patient_Preferred_Language`, `Patient_Smoking_Status` |
| ENCOUNTERS | Index admission, time zero, LOS, in-hospital death, readmission | `Encounter_ID`, `EncounterDate`, `EncounterDischargeDate`, `Encounter_Age`, `is_inpatient_admission`, `is_ed_visit`, `Encounter_LOS_in_Days`, `Encounter_Discharge_Disposition` ("Deceased"), `Encounter_DRG_Code`, `Encounter_Admission_Source` |
| DIAGNOSES | Eligibility, comorbidities, complications | `ICD10_Code`, `Diagnosis_Start_Date`, `Diagnoses_Encounter_ID`, **`Diagnosis_Present_On_Admission`**, `Primary_Coded_Diagnosis`, `Diagnosis_Hospital_Diagnosis` |
| BILLING, PROCEDURE_ORDERS | Not used in v1: Fresno billing dates are all the admission day (check 20), so procedures can't be timed. TAVR was removed on 2026-12-21. | `Billing_Procedure_Code`, `Billing_Service_Date` |
| DEPARTMENTS | ICU stays (Steve, 2026-12-21). Units of each stay, with no times: one "Admit" row (the admitting unit), later units as "Procedure" rows, the last as "Discharge". ICU = unit name matches ICU, MICU, SICU, CVICU, NEURO ICU, CCU, intensive or critical care; CVU, step-down, CPCU, NICU and PICU are not ICU. Gives the covariate "Admitted to the ICU", an eligibility rule (ICU admissions only, or none), and the outcome "ICU transfer after admission (timing unknown)", which drops stays admitted straight to an ICU. A timed 48-hour ICU upgrade needs the ADT bed-movement table, which PEDB does not export. | `Department_Name`, `Department_Type`, `Departments_Encounter_ID` |
| COVERAGE | Insurance at baseline | `Coverage_Financial_Class`, `Coverage_Date`, `Coverage_Encounter_ID` |
| MEDICATION_ORDERS | Drug exposures (pathway B), baseline medications | `Medication_Generic_Name`, `Medication_Pharmaceutical_Class`, `Medication_Order_Start_Date` |
| LAB, VITALS | Baseline labs and vitals (optional covariates) | `LOINC_Code`, `Lab_Value`, `Lab_Collection_Date`, `Vitals_BMI`, `Vitals_Date` |

Every table has `Data_Source`, which the loader uses to keep Fresno rows only.

### 4.1 Fresno-specific data rules (v1)

**Fields and tables marked "UCSF only" in the dictionary are off-limits in v1.** That rules out:
- **Tables:** FLOWSHEETROWDIM, FLOWSHEEVALUEFACT, Imaging, Surgical_Cases, Surgical_Procedures, Dental_Findings, Dental_Procedures.
- **Fields:** `Primary_Coded_Diagnosis`, `Billing_Transaction_Type`, `Medication_Frequency`, the medication dose/quantity unit fields, `Gender_Identity`, `Sex_Assigned_At_Birth`, `Sexual_Orientation`, `UCSF_Derived_Race_Ethnicity_X`, `Death_Date_UCSF_Internal_Use_Only`, `PatientID2`.

**Fresno-only fields v1 should use:** `is_inpatient_admission`, `is_observation`, and `is_hospital_outpatient_visit` (ENCOUNTERS). "Inpatient admission" means `is_inpatient_admission = 1`, and observation stays can optionally be included.

**Cohort definition: coded and present on admission (Steve, Dec 19).** The default way an admission enters a cohort is that the condition's ICD-10 code appears on the admission **in any position and is present on admission**. "Principal diagnosis only" is offered as the narrower alternative. Whichever one the resident picks, the app runs the other as a sensitivity analysis and reports both. Why this is the default rather than principal diagnosis (the NIS convention):
- Principal flags in the EHR are often unclear or not updated at discharge. On the real Fresno export (spike Task 8), the original rule below gave exactly one principal diagnosis on only 18% of admissions (52% had several, 30% none), and Billing Diagnosis rows, which are on 99% of admissions and carry POA, never carry a principal flag.
- Clinically, patients are often admitted for several things at once, so "coded and POA" captures the patients a clinician would count as having the condition on arrival, and "principal only" checks whether results hold when the condition is clearly the reason for the stay.

**What counts as present on admission** (CMS POA indicator codes; ICD-10-CM Official Guidelines, Appendix I): **Y** (yes) and **W** (clinically undetermined) count, as CMS treats both as POA. **E** (on the exempt list, shown in the export as "Exempt from POA reporting") also counts, because exempt codes describe conditions such as history, congenital and status (Z) codes where timing on admission does not apply. **N** (no) and **U** (documentation insufficient) do not count. The loader maps the export's labels to these letters in `poa_code`.

**Qualifying diagnosis and exclusions (Steve, 2026-12-21).** For deciding which admissions qualify, and for exclusions, only **N** fails: Y, W, E, U and blank all count as present on admission. "Blank" means no POA was recorded for that code on the admission; a row without POA (such as a problem-list row) does not override a billing row's N, and one N row does not cancel a Y row. Under the principal-diagnosis rule, pathway A ignores POA, while pathway B (target trial emulation) also requires the principal code not to be POA = N, since a condition that arose during the stay cannot define who was eligible at time zero. Comorbidity scores (Elixhauser, Charlson, HFRS) keep the stricter published rule above (Y, W, E count; N and U do not).

**Principal diagnosis (for the "principal only" option):** `Primary_Coded_Diagnosis` is UCSF-only, and the design's original Fresno rule (`Diagnosis_Hospital_Diagnosis = Yes` and `Principal_Problem_Diagnosis = Yes`, fallback `Visit_Primary_Diagnosis = Yes`) failed on the real export (see above). Rule (Steve, Dec 19, after spike check 11): **the principal diagnosis is the admission's Hospital Problem row with `Principal_Problem_Diagnosis = Yes`; if there are several, the one with the latest start date.** On the real export every flagged admission had a Hospital Problem principal, so Problem List and Encounter Diagnosis levels add nothing. About 30% of admissions have no principal flag; they are not in the principal-only cohort, and the app reports how many admissions lacked a flag so the reader can judge the sensitivity analysis. A DRG-based fallback (inferring the principal from the billed code that fits the MS-DRG) was considered and set aside; it could return in a later version.

**The enrollment-window rule for time zero:** Fresno patients are in PEDB *because* they had an encounter between Jun 2020 and May 2025. A 2015 admission is therefore only visible if the patient survived and came back after mid-2020, which is built-in selection and immortal-time bias. So in v1:
- **Time zero must fall in the enrollment window.** Since PEDB shifts dates *backward* by 0 to 364 days, a shifted time zero on or after **2020-06-01** guarantees the real date is too. The upper bound is **2025-05-31 minus the outcome window** (e.g., minus 30 days for a 30-day outcome), so every patient has full follow-up.
- **History before 2020 can still be used** as the lookback for baseline covariates (comorbidities, prior medications). It just can't be time zero.
- Trend questions cover about 5 years (mid-2020 to mid-2025, including the COVID era), and the output says so.

**Other Fresno caveats that go into every methods paragraph:**
- Deaths are only those recorded in CHS Epic (`Patient_Death_Date`), so death after discharge may be undercounted. In-hospital death from discharge disposition is the most reliable mortality outcome.
- Readmissions are counted only within CHS facilities.
- Whether `Diagnosis_Present_On_Admission` and BILLING CPT codes are well populated in Fresno data gets checked in the spike. If POA is sparse, the fallback rule is "diagnosis recorded before the admission date counts as baseline.

**Present on admission is the main advantage over NIS.** For an admission-anchored study, a diagnosis counts as a *baseline comorbidity* only if `Present_On_Admission = Yes` or it was recorded before the admission. A diagnosis with `POA = No` during the stay is a *complication* and can only be used as an outcome. The tool applies this rule automatically.

## 5. Approaches

### Platform

| Option | Verdict | Why |
|---|---|---|
| Browser-only (DuckDB-WASM + webR) | Rejected | WebAssembly caps memory at 4 GB, and browsers can set even lower limits ([DuckDB known issues](https://duckdb.org/docs/current/clients/wasm/known_issues)). That's too tight for a 1 to 4 GB export plus joins. |
| Laravel/PHP web app | Rejected | PHP has weak statistics libraries, it would need a local server and database, and it's not portable without admin rights. |
| **R + Shiny + native DuckDB, packaged as a desktop app** with R bundled inside (e.g., [shinyelectron](https://rdrr.io/cran/shinyelectron/f/README.md), which bundles portable R for macOS 13+ and Windows) | **Leading candidate** | Reuses Steve's existing R stack: `gtsummary`/`tableone` for Table 1, `WeightIt`/`cobalt` for IPTW and balance, `survival` for v1.1. Has the best statistics ecosystem for this work. Risk: shinyelectron is labeled experimental, and unsigned apps trigger OS warnings. |
| Python + DuckDB + a desktop UI (e.g., Streamlit or PySide), packaged with a bundled interpreter | Fallback | Mature packaging with python-build-standalone or PyInstaller. Statistics would come from `statsmodels`, and the Table 1 and balance tables would need more hand-built code. |

**Decision rule:** the step 2 spike (§10) builds a thin "load, then Table 1" prototype in the leading candidate. If it passes every acceptance check on Mac and Windows, we go with R. If it fails one, we try the Python fallback against the same checks.

### Unit of analysis (decided by Steve)

Every study has an **index admission**: the first qualifying admission per patient, which sets time zero. On screen 2, the resident chooses one of these:
- **Index admission only** (the default): one row per patient.
- **All qualifying admissions** (pathway A only): every qualifying admission becomes a row, the way NIS counts discharges. Table 1 reports admissions and also unique patients. Regression uses cluster-robust standard errors by patient. Baseline covariates are re-measured at each admission's own time zero.

Pathway B always uses the index admission only in v1. Re-entering patients at later admissions would turn the study into a sequential trial emulation, which is a non-goal for v1.

## 6. User flow

### Screen 0: Load data
- The user points the app at a folder of PEDB CSVs. The app recognizes tables by their header row (matched against the field dictionary), not by file name, and combines split files.
- It builds a local DuckDB file in that same folder (`.patientexploring/pedb.duckdb`), with a progress bar. Later opens reuse it.
- It shows a summary: patients, admissions, and date span. Non-Fresno rows are dropped with a notice.

### Shared screens (both pathways)

| # | Screen | TTE component | What the resident does | What the tool enforces |
|---|---|---|---|---|
| 1 | **Question type** | — | Chooses "How does a characteristic relate to an outcome?" (A) or "Does choosing treatment X over Y change outcomes?" (B). Trend questions also go through A, with year as the exposure. | A plain-language decision helper: "Could a clinician decide to give this? If not, it's an association question." |
| 2 | **Eligibility** | 1 | Unit of analysis (index admission only, or all qualifying admissions; see §5). Index event: an admission with an ICD-10 code from a picker, coded and present on admission (default) or as the principal diagnosis (narrower option; the other is run as a sensitivity analysis, §4.1) (searchable codes plus a library of saved code sets). Adds age range (time zero is automatically restricted to the enrollment window in §4.1), site, and exclusions. | Only information available at or before time zero. Shows a live count with each change. |
| 3 | **Time zero** | 4 | Usually fixed to "admission date of the first qualifying admission." Pathway B also allows "date of decision" (e.g., the procedure order date). | Eligibility, exposure assignment, and the start of follow-up all line up at time zero. Shows a picture of the timeline, styled after Fourati Fig 2. |
| 4 | **Exposure / strategies** | 2 | **A:** a characteristic (e.g., cirrhosis = comorbidity flag; race; insurance; admission year). **B:** strategy A vs. B, each defined by a procedure or medication within a *grace period* (default 0 to 2 days, adjustable). | **A:** comorbidity flags are POA-only for the index stay. **B:** new-user requirement (no exposure in the prior 365 days, adjustable). Anyone who gets the treatment after the grace period is in the "no treatment" arm under ITT. |
| 5 | **Outcome** | 5 | Chooses from the outcome library: in-hospital death, LOS, 30-day readmission, death within 30/90 days, a complication (non-POA ICD-10 code set), or a custom code set. | The outcome must occur after time zero. Complications must be non-POA. |
| 6 | **Covariates** | 3 | Checks boxes from the covariate library: age, sex, race/ethnicity, insurance, Elixhauser or Charlson score or individual flags, Hospital Frailty Risk Score, admission year. Suggested sets are pre-checked. | Covariates must be measured in the 365 days before time zero (or POA for the index stay). Post-time-zero variables are greyed out with an explanation. Warns when events per variable is under 10. |
| 7 | **Estimand and analysis** | 6, 7 | **A:** nothing to pick. **B:** confirms ITT/ATE (fixed in v1) and IPTW with stabilized weights. | Feasibility checks: at least 10 outcome events, at least 50 exposed, EPV of at least 10, SMD under 0.10 after weighting, and extreme-weight and overlap warnings (Fourati p.11). Hard failures block the analysis. Soft failures put a flag in the output. |
| 8 | **Results** | — | Reviews and exports the outputs. | See §7. |

**Added in M6 (2026-12-22):**

- **Screen 0** says the download is the pool and must hold the comparison patients too.
- **Screen 2** can leave out elective admissions. An admission with no recorded or unmapped type is kept, and screen 7 warns when more than 5% of admissions have none.
- **Screen 4** (association questions) shows the live count of the study population, the exposed and the comparison group. It never shows outcome counts.
- **Screen 7** offers two extra results for association questions, both off by default: the difference in mean LOS in days (linear model, robust errors), and p for trend across admission years. Table 1 has no other p-values (Steve, 2026-12-21).
- **Library:** age group (18-44, 45-64, 65-79, 80 and over), Charlson group (0, 1, 2, 3 or more), combined race and ethnicity, and flags for arrhythmia, prior MI, high cholesterol, tobacco use and medication nonadherence. Variables that measure the same thing (e.g., age and age group) can't be exposure and covariate in one study, and the app warns when both are covariates.

### Library of pre-built variables (shipped with the app; reviewed and versioned)

Steve signs off on every code set and algorithm before it ships. Each one is a CSV or YAML file in `codesets/`, with its source citation and version, so new ones can be added without coding.

**Tier 1: in v1 (all from fields available in Fresno data)**

| Variable | Built from | Notes |
|---|---|---|
| Demographics: age, sex, race, ethnicity, preferred language, smoking status | PATIENTS, PATIENT_RACE | Age capped at 90. |
| Insurance group | COVERAGE `Coverage_Benefit_Plan_Product_Type` on the index admission, or else the patient's latest specified type in the 365 days before T0. On the real Fresno export, financial class is almost always unspecified (check 18, 2026-12-19). | Groups: Medicare / Medi-Cal-Medicaid / Commercial / HMO (Medi-Cal or commercial) / Self-pay-Other / Unknown. HMO is kept apart because it likely mixes Medi-Cal managed care with commercial plans. Unknown is kept as a category rather than dropped. The mapping is `inst/codesets/insurance_benefit_plan_v1.csv` (DRAFT until Steve signs off). |
| Comorbidities: Elixhauser (AHRQ Elixhauser Comorbidity Software Refined for ICD-10-CM, v2025.1, with its mortality and readmission indexes) and Charlson (Quan 2005 ICD-10), plus individual flags | DIAGNOSES | POA rule (§4); Elixhauser follows AHRQ's own POA rules. |
| Hospital Frailty Risk Score (Gilbert 2018) | DIAGNOSES | |
| **Functional dependence flags** (proxy for ECOG/Karnofsky) | DIAGNOSES Z/R codes (e.g., Z74.0x reduced mobility, Z99.3 wheelchair dependence, Z91.81 history of falls, R26.x gait abnormality), prior SNF stays (`is_skilled_nursing_facility_visit`), and admission source | A proxy, labeled as one in the output. See tier 3. |
| **Polypharmacy**: count of active outpatient medication orders at time zero, plus ≥5 and ≥10 flags | MEDICATION_ORDERS with `Order_Mode = Outpatient`, start ≤ T0, and not ended or discontinued before T0 | Counts unique generic names. Caveat in output: orders are not proof the patient was taking the drug. |
| **High-risk medication flags**: anticoagulants, immunosuppressants, systemic glucocorticoids, opioids, insulin | MEDICATION_ORDERS `Medication_Pharmaceutical_Class` / `Subclass` / `Generic_Name` lists | Same active-at-T0 rule. |
| **Beers Criteria medication use** (AGS 2023, ages ≥65) | MEDICATION_ORDERS generic names, from the Beers list as a code set | Only the "avoid in older adults" table (table 2) in v1. The disease- and interaction-specific tables need more logic. |
| Outcomes: in-hospital death, LOS, 30-day readmission, death at 30/90 days, non-POA complications | ENCOUNTERS, PATIENTS, DIAGNOSES | Death outside the health system may be missed. |

**Tier 2: v1.1, feasible but needs a mapping table**

| Variable | Why it waits | Plan |
|---|---|---|
| **RxRisk-V** (Sloan 2003; updated by Pratt 2018) and **Chronic Disease Score** (Von Korff 1992; Clark 1995) | Both score medications by ATC or drug-class categories. PEDB carries Epic pharmaceutical classes and generic names, not ATC codes. | Ship a generic-name-to-ATC map (from RxNorm/RxClass) as a code set, then implement the scores. Orders stand in for dispensing. |

**Tier 3: not possible with Fresno data in v1** (missing from the export, or exists only in UCSF SF data)

| Variable | What's missing | Path forward |
|---|---|---|
| **ADI, SVI, DCI** | The PEDB dictionary has **no geographic fields** (no address, ZIP, tract, or county). All three indices link through census tract or ZIP. | Ask the PEDB team whether they can attach ADI/SVI percentiles before de-identification. In the meantime, insurance group, preferred language, and ethnicity serve as socioeconomic proxies, and the output says they're proxies. |
| **NEWS2, qSOFA** | Need respiratory rate, SpO2, supplemental O2, temperature, heart rate, and consciousness level. The VITALS table holds only BP, BMI, height, and weight. The other vitals live in **flowsheets, which are UCSF SF only** (`FLOWSHEETROWDIM` notes say "UCSF only"). | Not for Fresno until vital-sign flowsheets are added to FRESNO_PEDB (ask the PEDB team). |
| **SOFA** | Platelets, bilirubin, creatinine, and PaO2 are in LAB. FiO2, MAP, GCS, and urine output are flowsheets (SF only). Vasopressors are only *orders*, since there's no administration (MAR) table. | Not in v1. A partial lab-only SOFA (coagulation, liver, renal) is possible with Fresno labs, but it has to be labeled as partial. |
| **LAPS2** (Escobar 2008/2013) | Needs about 14 labs plus vital signs and neuro status within 72 hours before admission. The labs exist, but the vitals and neuro status are flowsheet-only. | Not in v1. Ask the PEDB team about Fresno vital signs. |
| **ECOG / Karnofsky** | No structured field. These may exist as oncology flowsheet rows (SF only), and documentation is sparse outside oncology. | Not in v1. Tier 1 functional dependence flags stand in for them. |

## 7. Outputs

1. **Cohort flow diagram:** counts at each eligibility step.
2. **Table 1:** by exposure group, showing n (%), median [IQR], missingness, and SMD. Pathway B also gets a weighted Table 1 next to the unweighted one.
3. **Regression table:**
   - Binary outcome: logistic regression. Unadjusted OR and adjusted OR with 95% CI and p-value.
   - LOS: linear regression on log(LOS), reported as a ratio of geometric means. (My call. Negative binomial is the alternative.)
   - **Pathway B also reports:** the IPTW-weighted risk in each arm, the risk difference, and the risk ratio with robust (sandwich) CIs. Absolute risks come first, as Fourati recommends.
4. **Diagnostics (pathway B):** a love plot of SMDs before and after weighting, the weight distribution, and propensity-score overlap.
5. **Methods paragraph:** auto-written from the choices on each screen, with the PEDB source, dates, code sets, model, and covariates.
   - Pathway A uses association wording ("was associated with").
   - Pathway B adds a protocol table in the style of Fourati Table 4 (target trial vs. emulation), and its wording is causal but conditional ("would have been observed under the emulated trial, assuming no unmeasured confounding").
6. **Export:** a single Word document with all tables and text, CSVs of each table, and a project file (JSON) that saves every choice so the analysis can be re-run or reviewed. The project file and exports contain **only aggregates, never patient-level rows**.

**Small-cell suppression (decided: on by default):** in exported tables, any count from 1 to 10 shows as "<11", and percentages that could be used to back-calculate it are hidden too. On screen the resident sees exact numbers. A "Show exact counts in export" toggle exists, and when it's on, the export carries a warning line. This matches the HCUP/NIS and CMS rule of reporting no cells of 10 or fewer. It also keeps a rare combination (e.g., "2 Pacific Islander women over 85 with TAVR at Fresno") from pointing to an identifiable person when an abstract circulates. Steve will confirm with the UCSF PEDB / IRB guidance whether this is required or only best practice.

## 8. Worked test cases (acceptance tests for the build)

| # | Question | Pathway | Eligibility (screen 2) | Exposure | Outcome | Notes |
|---|---|---|---|---|---|---|
| T1 | Trends in PE admissions, in-hospital mortality, and LOS (Fresno, mid-2020 to 2025) | A | Admissions with ICD-10 I26.x coded and present on admission (principal-only as sensitivity), time zero in the enrollment window | Admission year (categorical or linear) | In-hospital death, LOS | Tests the enrollment-window rule (§4.1), the trend caveat (±1 year date shift), and that "rate" means per admission, not per population. |
| T2 | Insurance and in-hospital death in aortic stenosis admissions (replaced "disparities in TAVR use" on 2026-12-21, when TAVR was removed) | A | Admissions with I35.0/I35.2 | Insurance | In-hospital death | Tests a categorical exposure on a second planted cohort. |
| T3 | Effect of frailty or cirrhosis on in-hospital mortality in sepsis | A | Admissions with sepsis code set | Frailty (HFRS ≥5) or cirrhosis (POA) | In-hospital death | Tests the POA comorbidity rule and association-only wording. |
| T4 | Cocci cohort reproduction | A | Admitted subset (Steve, 2026-12-20): first B38-coded, POA admission, adults, 2020-06-01 to 2024-05-31 | — | — | Compared with cocci patients whose index encounter was an admission (`tools/validate/t4_cocci.R`): overlap, age, sex, Charlson, in-hospital death. An outpatient (first-diagnosis) time zero is a v1.1 idea. |
| T5 | Treatment-decision example (M5b, 2026-12-21): systemic corticosteroids ordered within 1 day vs. none in community-acquired pneumonia admissions, COVID-19 excluded; target trial STEP (Blum, Lancet 2015). Replaces TAVR, which Fresno billing dates can't time. | B | CAP admissions, new users (90-day washout) | Strategy A/B with a 1-day grace period | Death at 30 days | Tests IPTW, the SMD table, the protocol table, and the feasibility blocks. A software test, not a study. |
| T6 | Active comparator at discharge (M7, 2026-12-21): IV iron during the stay vs oral iron (including discharge prescriptions) in heart failure admissions with iron deficiency (E61.1) and no anemia (D50-D64), time zero at discharge; target trial AFFIRM-AHF (Ponikowski, Lancet 2020), with oral iron as the comparator. | B | HF + E61.1, no anemia, alive at discharge and not to hospice, new users of either iron (90-day washout), received one of the two | IV iron vs oral iron during the stay | Readmission within 30 days of discharge | Tests the active comparator, time zero at discharge, and a second required diagnosis. Ejection fraction is not in the export. A software test, not a study. |
| T7 | Myxedema coma among hypothyroidism admissions (M6; after Chen, Thyroid 2024) | A | Adults with hypothyroidism as the principal diagnosis (custom code set E03 and E89.0), elective admissions left out | Myxedema coma, E03.5 as the principal diagnosis (custom variable) | In-hospital death; LOS, with the difference in mean days | Tests a built exposure, the admission type filter, age groups and the mean difference. A software test, not a study. |
| T8 | Heart failure among hypertrophic cardiomyopathy admissions (M6; after Ismail, Curr Probl Cardiol 2024) | A | Adults with I42.1 or I42.2 present on admission, every qualifying admission | Heart failure (custom variable) | In-hospital death | Tests every-admission analysis with patient-clustered errors, combined race and ethnicity, Charlson groups, the new condition flags, and p for trend by admission year. A software test, not a study. |

The tests run against a **synthetic PEDB-shaped dataset** checked into the repo (generated, no PHI). T4 runs locally against real data on Steve's machine only.

## 9. Repository and safety

- `tringalama2/patientexploring` contains code, code-set CSVs, synthetic data generator, docs. **Never real data.**
- `.gitignore` blocks `*.csv` outside `codesets/` and `tests/synthetic/`, `*.duckdb`, `*.parquet`, `*.xlsx`, `*.docx` outputs, and `.patientexploring/`.
- The app writes nothing outside the user's chosen data folder except app settings, and sends no network traffic once installed.

## 10. Roadmap

1. **This spec.** Steve reviews and edits.
2. **Platform spike** (throwaway code). Uses the synthetic generator to make a 4 GB PEDB-shaped export split across several files, then a minimal app (load, then Table 1 for one fixed cohort). Acceptance:
   - Installs and runs without admin rights on macOS 13+ (Apple Silicon) and on Windows 10/11.
   - The first load of 4 GB finishes in under 10 minutes on a 16 GB RAM laptop, and reopening takes under 30 seconds.
   - Table 1 for a 50,000-patient cohort appears in under 30 seconds.
   - The installer is under 500 MB. Steve can install it from a download link with at most one OS warning dialog.
3. **Build v1:** loader, shared screens, then pathway A end to end (T1 to T4), then pathway B (T5).
4. **Validate and pilot:** T4 against the cocci pipeline, then 2 or 3 residents run their own question while we watch where they get stuck.

## 11. Decisions from Steve's review (2026-12-16)

0. **Data scope:** v1 is Fresno-only (FRESNO_PEDB), focused on San Joaquin Valley research (§4.1).
1. **Small-cell suppression:** on by default at "<11" in exports (§7). Steve will check whether UCSF requires it.
2. **Code signing:** no budget for now. OS warnings on first launch are acceptable for v1, and the install guide shows users how to get past them.
3. **Code sets:** Steve signs off on every shipped code set and algorithm.
4. **Unit of analysis:** the resident chooses index admission only or all qualifying admissions. An index admission is always required (§5).
5. **Variable library:** tiers 1 to 3 as in §6. Geography-based indices (ADI/SVI/DCI) and vital-sign scores (NEWS2, qSOFA, SOFA, LAPS2) are out of v1 because the export doesn't support them.

### Still open (not blocking development)
- Ask the PEDB team whether ADI/SVI percentiles can be added to exports.
- Ask the PEDB team whether Fresno vital-sign flowsheets or geographic indices could be added.
- Resolved in the spike: principal-diagnosis rule signed off (§4.1); POA (99.6% of admissions have a Y/N value) and CPT (on all admissions) confirmed on the real Fresno export.
- Confirm the small-cell requirement with UCSF.

## 12. Defaults chosen by Claude (Steve can still override)

- Pathway B uses the index admission only in v1 (§5).
- A grace period of 0 to 2 days and a new-user lookback of 365 days as the pathway B defaults (§6).
- A 365-day covariate lookback window, plus POA for the index stay (§6).
- log(LOS) linear regression for LOS (§7).
- Polypharmacy counts unique generic names among active outpatient orders at T0 (§6).
- The ITT/ATE estimand only, with IPTW, for pathway B in v1 (§2, §6).
- Cox/time-to-event models moved to v1.1 (cocci uses them, but they aren't needed for the abstract-level target).

### Pathway B calls made in M5 (2026-12-21; plan `docs/superpowers/plans/2026-12-21-v1-m5-pathway-b.md`)

Calls 1 and 2 were replaced by M5b, and the TAVR/CPT strategy path was removed on 2026-12-21 (Steve).

1. Treatment strategies are procedure (CPT) code sets in v1, marked `role: strategy` in `inst/codesets/index.yaml`. The control arm is always "no treatment within the grace period". Medication strategies wait for the medication variables.
2. The arm is set by the billed CPT's `billing_service_date` falling in `[T0, T0 + grace_days]` on any of the patient's encounters. Treatment after the grace period stays in the control arm (intention to treat). Check 19 in `tools/validate/fresno_checks.R` tests the TAVR timing on the real export.
3. Pathway B outcomes are yes/no only (in-hospital death, death at 30 or 90 days, 30-day readmission, complications), so that risk difference and risk ratio apply. LOS stays in pathway A.
4. Time zero is the index admission date. A "date of decision" time zero moves to v1.1.
5. Death during the grace period: kept in the control arm in the main analysis (Steve's choice, 2026-12-20), with a sensitivity analysis that excludes deaths in the grace period. Clone-censor-weight is a v1.1 idea.
6. The weighted Table 1 shows percentages, means and SMDs, never counts (weighted counts are pseudo-counts). Export suppression applies to the unweighted table.
7. Feasibility for B: hard fails are fewer than 10 events, fewer than 50 in either arm, or no propensity-score overlap; soft fails are EPV under 10, an SMD over 0.10 after weighting, a stabilized weight over 10, or an effective sample size under half of an arm.

### Pathway B calls made in M5b (2026-12-21; plan `docs/superpowers/plans/2026-12-21-v1-m5b-medication-strategies.md`)

These replace M5 calls 1 and 2 for Fresno data. Checks 19 and 20 showed every CPT billed on an inpatient admission carries the admission date, so billing can't place a treatment in the grace period; Fresno also has no surgical procedures. Steve chose medication strategies (2026-12-21).

1. A strategy code set has a kind: `medication` (pharmaceutical class or generic name, plus route) or `codes` (CPT). Screen 4 lists medication sets first.
2. Medication arm: an inpatient order on the index admission's encounter whose start date falls in `[T0, T0 + grace_days]`. Orders started before T0, with no start date, or cancelled (discontinued before their start date) never count. The export has orders, not administrations, so the methods say "ordered".
3. Medication washout: any matching order, inpatient or outpatient, on any encounter, starting in the washout before T0. A home medication continued on admission therefore drops the patient as a prevalent user.
4. CPT strategies and their `billing_dates` soft fail were removed on 2026-12-21 together with TAVR (Steve): v1 is Fresno only, and Fresno billing can't time a procedure.
5. T5 settings: grace 1 day (STEP's 24-hour window), washout 90 days, death at 30 days. The app defaults stay at 2 and 365.
