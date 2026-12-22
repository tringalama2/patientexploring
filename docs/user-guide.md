# PatientExploring user guide

**Status:** first draft (2026-12-21). Written for investigators with no coding experience. Words in **bold** on first use are defined in the glossary, `CONTEXT.md`.

PatientExploring turns a PatientExploreR (PEDB) download into a study of hospital admissions. You answer one question per screen. At the end you get a flow diagram, a Table 1, a regression (or, for a treatment question, weighted risks), a methods paragraph, and a Word export ready for an abstract. The app runs on your own laptop and never sends data anywhere.

## Contents

1. [Before you start: the download is your pool](#1-before-you-start-the-download-is-your-pool)
2. [Pick your question type](#2-pick-your-question-type)
3. [The screens at a glance](#3-the-screens-at-a-glance)
4. [Study ideas](#4-study-ideas)
5. [Worked examples](#5-worked-examples)
6. [What Fresno data can and can't tell you](#6-what-fresno-data-can-and-cant-tell-you)
7. [Things that trip people up](#7-things-that-trip-people-up)

---

## 1. Before you start: the download is your pool

The app can only study patients who are in your download. Think of the download as the **pool**, and the app's screens as the way you carve the pool into P, I and C:

| PICO | Where it comes from |
|---|---|
| Pool | Your PatientExploreR download: everyone who had the code you searched for, with their history in the dates you exported |
| **P** (population) | Screen 2 narrows the pool to the admissions that qualify (diagnosis, age, admission type, exclusions) |
| **I** (exposure or intervention) | Screen 4: the characteristic or treatment you are interested in |
| **C** (comparison group) | Everyone else in P. You never pick it; it is what is left |
| **O** (outcome) | Screen 5 |

**The one rule that matters most:** your download must include the comparison patients, not just the exposed ones. It must hold everyone you want to study: the patients with your exposure or treatment and the patients to compare them with. If it holds only exposed patients, there is no comparison group, and the app can't add one. If you want myxedema coma compared with other hypothyroidism, download *all* hypothyroidism. If you download only myxedema coma, there is no one left to compare with.

### Choose a cohort the right size

PatientExploreR caps each table's export at about 1 million rows, and a big cohort can run to tens of gigabytes (labs are by far the largest table). So keep the download small and the question narrow:

- **Aim for 100 to 1,000 patients.** A narrow condition works better than a broad one: right heart failure rather than all heart failure, HCM rather than all cardiomyopathy.
- **Check the low end against what the app needs.** It won't fit a model unless at least 10 patients have the outcome, every group you compare has at least 50 patients, and there are about 10 outcome events for each covariate. Do the arithmetic before you download: with 300 patients and an outcome in 7% of them, you get about 21 events. That is enough for a comparison with 1 or 2 covariates, not 6. With 100 patients, you need both groups near 50 and a common outcome.
- **Limit encounter dates to 2020 to 2025 or less.** The app only uses admissions from June 1, 2020 to May 31, 2025 as time zero, so older encounters matter only as history (see below).

### Export only the tables the app uses

These are the tables in the PEDB field dictionary, and what each is worth for Fresno exports. Tables the dictionary marks **UCSF only** are empty in Fresno exports: imaging, surgical cases, surgical procedures, the two flowsheet tables, dental findings and dental procedures. Don't export them.

| Table | Export it? | What the app uses it for today |
|---|---|---|
| Patients | Yes, always | Age, sex, ethnicity, death date |
| Patient race | Yes | Race |
| Encounters | Yes, always | Admissions, LOS, discharge disposition, readmissions |
| Diagnoses | Yes, always | Qualifying diagnosis, exclusions, comorbidities, Elixhauser, Charlson, HFRS |
| Coverage | Yes | Insurance |
| Medication orders | For treatment-decision questions | Treatment strategies and the washout |
| Labs | Not yet | Nothing yet. Lab-defined eligibility is planned; until then skip labs, or scope them tightly (below) |
| Billing | Not needed | Nothing. Fresno billing stamps every procedure on the admission day, so procedures can't be timed |
| Vitals | Not needed yet | Nothing yet. Fresno vitals come almost entirely from clinic and home-care visits, not hospital stays, so they can't describe a patient on arrival. If you export them, don't scope them to hospital encounters: that drops nearly all of them |
| Procedure orders | Not needed | Nothing yet |
| Allergies, immunizations, providers, departments | Not needed | Nothing; the app skips them |
| Imaging, surgical, flowsheet, dental | No | UCSF only: empty for Fresno |

### Set the export scope

Each table's export has a **Scope of Export** step. For any table that would be large (labs first, then medication orders or diagnoses if they hit the row cap), choose:

- **Limit the export scope by proximity to an index event**
- Define an index event as **any** occurrence of **Encounter** (with your date limit, e.g. encounters from 2023 on)
- **Export data that occurred in the same clinical encounter as the index event**
- Leave **Include patients with no ... records** switched on, so no patient drops out of the pool.

("Directly belonging to the index event" is greyed out for encounters; "within a specific time range" is the alternative if you need a fixed window.)

**Mind the history you cut.** Covariates look back 365 days before time zero, and the treatment washout looks back 90 to 365 days. "Same clinical encounter as any encounter from 2023 on" keeps nothing from before 2023, so an admission in early 2023 has almost no year-before history: its comorbidities are undercounted, its baseline labs look missing, and if medication orders were limited the same way, "not on the drug" may only mean "not downloaded".

- **Export encounters, diagnoses and medication orders in full** when they fit under the cap. For medication orders, that means all encounters, clinic visits included, reaching back at least a year before the first admission you study; clinic prescriptions are how the app tells who was already on a drug. They matter most for history: in a test download scoped to encounters from 2023 on, fewer than half the admissions had a full year of history before them. Patients and coverage are small, so export them in full too.
- If you must date-limit a table, **start its date range at least one year before the first admissions you want to study** (e.g. encounters from 2022 on to study 2023 to 2025 admissions). Another option is "within a specific time range of the index event" with a window that reaches 365 days back; we haven't checked that option's settings yet.
- The app can't yet move the start of its enrollment window to match your download, so admissions in the first year of a date-limited export still enter the study. Treat them with care. (A planned change will count history the download doesn't cover as "not known" rather than "no".)

### Put it together

- In PatientExploreR, build the cohort by ICD-10 code (and age if you like). Make the codes **broad enough to cover P, I and C**; you narrow it in the app.
- Choose the Fresno data source. The app keeps Fresno rows only, and its dates run from June 1, 2020 to May 31, 2025 (the **data end**).
- Export the tables marked *Yes* above, scoped as above. The app recognises each file by its columns, so file names don't matter, split files (e.g. `diagnoses1of2.csv`) are fine, and a missing table is simply treated as empty.
- Put all the CSVs in one folder on your laptop, outside any shared drive. That folder is what you choose on screen 0.

## 2. Pick your question type

Ask: **could a clinician decide to give this?**

- **No** (a diagnosis, age, sex, race, insurance, frailty, the year): it is an **association question**. "Is cirrhosis associated with death in sepsis?" Trends over time are association questions too, with admission year as the exposure.
- **Yes** (a drug), and you want to know what would happen if patients got it versus not: it is a **treatment-decision question (target trial emulation)**. "Does giving steroids in the first day of a pneumonia admission change 30-day death?" The app then sets up a target trial: new users only, a short grace period to start treatment, intention to treat, and inverse probability weighting.

If you are unsure, start with an association question. It is simpler to read and harder to over-interpret.

## 3. The screens at a glance

| # | Screen | What you choose | Tip |
|---|---|---|---|
| 0 | Load data | The folder with your CSVs, or a saved study file | The first load takes a few minutes; after that it opens in seconds |
| 1 | Question type | Title; association or treatment decision | See section 2 |
| 2 | Who is in the study | **Qualifying diagnosis** (a signed-off code set or your own **custom code set**), the **diagnosis rule**, observation stays, age range, exclusions, first or every admission; *coming in M6:* keep all admissions or leave out elective ones | Watch the live admission count. The other diagnosis rule runs automatically as a sensitivity analysis |
| 3 | Time zero | Nothing to choose: **time zero** is the admission date | Eligibility, exposure and the start of follow-up all line up here, which avoids immortal time bias |
| 4 | Exposure or intervention | Association: one library variable. Treatment decision: the **treatment strategy**, **grace period** and **washout** | The exposure must be known at admission. *Coming in M6:* live counts of P, I and C. The comparison group is always the rest of P; to compare with a narrower group, change who is in the study on screen 2 |
| 5 | Outcome | In-hospital death, LOS, death at 30 or 90 days, 30-day readmission | Outcomes with follow-up shrink the **enrollment window** (see section 6) |
| 6 | Covariates | What the model adjusts for | Suggested ones are ticked. Fewer is often better: about 10 outcome events per covariate |
| 7 | Check and run | Review, then **Run the analysis** | The app blocks the regression if there are fewer than 10 outcome events or under 50 patients in any group, the comparison group included. *Coming in M6:* two optional results, off by default: the difference in mean LOS in days, and a p for trend across admission years. Table 1 has no other p-values |
| 8 | Results | Look, then **Export results** | The export shows counts of 1 to 10 as "<11" unless you tick the box |

Save your study (screen 0) whenever you like. A **study file** holds your choices, never patient data, so you can email it to a co-investigator who has their own download.

**Comparison groups the app picks for you.** For a Yes/No exposure, the comparison group is "No". For admission year, it is the earliest year. For other categories (race, insurance), it is the largest group. For a continuous exposure like age, the result is "per 10 years" (or per unit).

## 4. Study ideas

These are the kinds of questions the app handles well, modelled on National Inpatient Sample (NIS) papers.

**Association questions (works today)**

- *Trends:* how did admissions, in-hospital death or LOS for a condition change by year? (Exposure: admission year.)
- *Disparities:* does an outcome differ by insurance, race, ethnicity or sex? (Exposure: one of those.)
- *A comorbidity and an outcome:* does cirrhosis, diabetes, heart failure or frailty change death, LOS or readmission in a condition? (Exposure: an Elixhauser condition, the Charlson index or the Hospital Frailty Risk Score.)
- *Age:* how does risk change per 10 years of age? (Exposure: age.)

**Treatment-decision questions (being built)**

- A drug started in the first day or two of an admission versus not starting it: steroids in pneumonia, for example. The treatment must be a **medication order**. Procedures can't be treatments, because Fresno billing stamps every procedure on the admission day, so the app can't tell whether it happened within the grace period.

**Not yet**

- An exposure, covariate or outcome made from your own ICD-10 codes (today custom code sets work only for who is in the study and exclusions). Planned next (plan M6).
- Two active treatments compared with each other (IV vs. oral iron), with time zero at discharge: being built (plan M7). Eligibility defined by a lab value: later.
- Anything by season, month or weekday. PEDB dates are shifted, so these can never be studied.

## 5. Worked examples

Each example lists what to download and what to pick on each screen. Screens not listed keep their defaults. Examples 1 to 5 run in the app today; 6 to 8 say what is still missing.

### Example 1: Trends in pulmonary embolism mortality

*Question:* did in-hospital death among adults admitted with PE change from year to year?

- **Download:** everyone with ICD-10 I26.
- **Screen 1:** association.
- **Screen 2:** qualifying diagnosis *Pulmonary embolism (I26)*; present on admission; age 18 and over; first admission only.
- **Screen 4:** exposure *Admission year*.
- **Screen 5:** *In-hospital death*.
- **Screen 6:** age, sex, race, insurance.
- **Read it as:** odds ratios for each year against the earliest year. Table 1 by year doubles as the trend in admission counts.
- **Watch for:** shifted dates can move an admission into the neighbouring year, so read year-to-year swings with care and trust the overall direction more.

### Example 2: Insurance and death in aortic stenosis

*Question:* among adults admitted with aortic stenosis, does in-hospital death differ by insurance?

- **Download:** everyone with aortic stenosis (I35.0, I35.2, I06.0, I06.2, Q23.0).
- **Screen 1:** association.
- **Screen 2:** *Aortic stenosis*; present on admission; age 18 and over; first admission only.
- **Screen 4:** *Insurance*.
- **Screen 5:** *In-hospital death*.
- **Screen 6:** age, sex, race, number of Elixhauser comorbidities.
- **Read it as:** odds of death in each insurance group against the largest group.
- **Watch for:** insurance is often unknown in Fresno data (section 6); if the Unknown group is large, the comparison may not mean much. "HMO" mixes Medi-Cal managed care and commercial plans (the caveat shows on screen 4). The app no longer offers procedures such as TAVR, as an outcome or a treatment, because Fresno billing stamps every procedure on the admission day.

### Example 3: Cirrhosis and death in sepsis

*Question:* among adults admitted with sepsis, is cirrhosis associated with in-hospital death?

- **Download:** everyone with sepsis codes (A40, A41, R65.2 and organism-specific sepsis). Cirrhosis patients and those without it are both in there.
- **Screen 1:** association.
- **Screen 2:** *Sepsis, explicit codes*; present on admission; age 18 and over; first admission only.
- **Screen 4:** *Cirrhosis* (from the admission or the year before).
- **Screen 5:** *In-hospital death*.
- **Screen 6:** age, sex, Hospital Frailty Risk Score.
- **Read it as:** odds ratio for cirrhosis vs. no cirrhosis, adjusted.
- **Try next:** swap the exposure to *Hospital Frailty Risk Score group* for a frailty question on the same cohort.

### Example 4: Race and death in coccidioidomycosis admissions (your own code set)

*Question:* among adults admitted with cocci, does in-hospital death differ by race? This is close to the cohort the app was checked against the cocci-cohort study with (test T4).

- **Download:** everyone with B38.
- **Screen 1:** association.
- **Screen 2:** open **Make a custom code set**, search "B38", add *B38 (and all its subcodes)*, save it, and choose it as the qualifying diagnosis; present on admission; age 18 and over; first admission only.
- **Screen 4:** *Race*.
- **Screen 5:** *In-hospital death*.
- **Screen 6:** age, sex, Charlson comorbidity index.
- **Read it as:** odds of death in each race group against the largest group.
- **Watch for:** the methods paragraph lists your codes and labels the set as yours, not signed off. If a race group has under 50 patients, the app stops at screen 7; combining groups isn't possible yet, so try a broader question or describe the cohort with Table 1 alone.

### Example 5: Heart failure and death in hypertrophic cardiomyopathy (NIS-style, Ismail 2024)

Based on Ismail et al., *Curr Probl Cardiol* 2024;49:102665 ([doi](https://doi.org/10.1016/j.cpcardiol.2024.102665)): among HCM admissions, is heart failure associated with in-hospital death?

- **Download:** everyone with HCM (I42.1, I42.2). Heart failure is decided in the app, so don't add it to the download.
- **Screen 1:** association.
- **Screen 2:** custom code set with I42.1 and I42.2; present on admission; age 18 and over; **every qualifying admission** (NIS counts admissions, not patients; the app then corrects the confidence intervals for patients with several stays).
- **Screen 4:** *Heart failure* (Elixhauser).
- **Screen 5:** *In-hospital death*.
- **Screen 6:** age, sex, race, insurance, and either the Charlson index or a few Elixhauser conditions.
- **Read it as:** odds of death with vs. without heart failure.
- **Closer to the paper with M6 (built, not yet released):** on screen 2, *Leave out elective admissions* (NIS studies often do, since planned stays are for different, usually lower-risk, reasons; admissions with no recorded type are kept, and the app warns when there are many). On screen 6, *Age group*, *Charlson group*, combined *race and ethnicity*, and flags for *arrhythmia*, *prior MI*, *high cholesterol* and *tobacco use* (the AHRQ Elixhauser set has none of these; the flags use DRAFT code sets). The paper's own covariates were measured on the NIS record; here they come from the admission plus the year before.

### Example 6: Myxedema coma vs. other hypothyroidism (NIS-style, Chen 2024)

Based on Chen et al., *Thyroid* 2024;34(4):419-28 ([doi](https://doi.org/10.1089/thy.2023.0559)): among admissions for hypothyroidism, how do death and LOS compare for myxedema coma?

- **Download:** **all** hypothyroidism (E03 and E89.0), not just myxedema coma (E03.5). The other hypothyroidism admissions are your comparison group.
- **Screen 1:** association.
- **Screen 2:** custom code set E03 (all subcodes) and E89.0; **principal diagnosis**; age 18 and over; first admission only; with M6, *Leave out elective admissions*, as the paper did.
- **Screen 4:** a custom exposure *Myxedema coma* (E03.5 as the principal diagnosis). **Not possible yet:** an exposure must be a library variable today, and the library's *Hypothyroidism* flag covers every patient in P, which leaves no comparison group. Plan M6 adds a code set builder on screen 4.
- **Screen 5:** *In-hospital death* (then rerun with *Length of stay*).
- **Screen 6:** age, sex, race, insurance, Charlson index.
- **Watch for:** the exposure sits inside the qualifying diagnosis here, so watch the live P, I and C counts on screen 4 (M6): the comparison group needs at least 50 patients too. With M6 you can also tick the optional LOS difference in days on screen 7.

### Example 7: Steroids in community-acquired pneumonia (treatment decision, STEP trial)

Emulates the STEP trial (Blum et al., *Lancet* 2015;385:1511-8, [doi](https://doi.org/10.1016/S0140-6736(14)62447-8)): in adults admitted with CAP, does starting systemic steroids within a day of admission change death at 30 days? This is the app's own test study. It is in review (PR 21), and its code sets are DRAFT until signed off.

- **Download:** everyone with pneumonia or influenza codes (J09 to J18, A48.1), including COVID-19 (U07.1) and the non-community pneumonias, so the app can recognise and leave them out.
- **Screen 1:** treatment decision.
- **Screen 2:** *Community-acquired pneumonia* (version 2: bacterial, viral and influenza pneumonia, J17 and Legionnaires'); present on admission; age 18 and over; exclusions *COVID-19* and *Pneumonia that is not community-acquired* (ventilator-associated, Pneumocystis, CMV, congenital, TB). Each patient's first qualifying admission is used automatically.
- **Screen 4:** treatment *Systemic corticosteroids*; grace period **1 day** (STEP randomised within 24 hours); washout **90 days** (365 would drop anyone with one past steroid burst).
- **Screen 5:** *Death within 30 days*.
- **Screen 6:** keep the suggested covariates; they feed the treatment model behind the weights.
- **Read it as:** weighted risk of death in each group first, then the risk difference and risk ratio. Check the balance table: every standardized difference should be under 0.10 after weighting.
- **Watch for:** the data hold orders, not doses given. Patients who start steroids after day 1 stay in the comparison group (intention to treat), just as in a trial. The STEP trial did not have mortality as its primary endpoint, so treat this as a method example, not a finding.

### Example 8: IV vs. oral iron in heart failure with iron deficiency (planned, plan M7)

*Question:* in adults admitted with heart failure who have iron deficiency, does IV iron before discharge, compared with oral iron, change 30-day readmission? The nearest trial is AFFIRM-AHF (Ponikowski et al., *Lancet* 2020, [doi](https://doi.org/10.1016/S0140-6736(20)32339-4)), which compared IV iron with placebo; no trial compares IV with oral iron head to head.

- **Download:** everyone with heart failure (I50, I11.0, I13.0, I13.2).
- **Screen 1:** treatment decision.
- **Screen 2:** *Heart failure*; also required *Iron deficiency*. Patients with anemia stay in: in real data, IV iron goes mostly to patients with anemia, so leaving them out would leave few IV-iron patients. Patients who die in hospital or go to hospice are left out, since they can't be readmitted.
- **Screen 3:** time zero at **discharge**, because oral iron is usually started at discharge.
- **Screen 4:** treatment *IV iron*, compared with *oral iron* (an active comparator); washout 90 days.
- **Screen 5:** *Readmission within 30 days of discharge*.
- **Screen 6:** keep the suggested covariates and **add anemia**, so the weights balance it between the IV and oral iron groups. (The exact iron deficiency and anemia code sets are being settled in plan M7.)
- **Not possible yet:** two active treatments, time zero at discharge and a second required diagnosis are all being built (plan M7). Defining iron deficiency and anemia by lab values (ferritin, transferrin saturation, hemoglobin) comes later. The export has no ejection fraction, so unlike the trials the study can't be limited to reduced EF.

## 6. What Fresno data can and can't tell you

These limits come from how the Fresno PEDB export is built, checked against real downloads. They hold for every study, whatever you pick on the screens.

**Dates**
- **Every date is shifted** back by up to a year per patient. Intervals within a patient (LOS, days to readmission, days on a drug) are exact; season, month, weekday and holidays can't be studied, and admission year can be off by one.
- **Time zero must fall from June 1, 2020** on. Patients are in the data because they had a Fresno encounter after mid-2020, so earlier admissions would only include people who survived to come back.

**Diagnoses**
- **About 3 in 10 admissions have no principal diagnosis recorded.** They count as "no", so the "principal diagnosis" rule misses them, and it gives a much smaller cohort than "present on admission". That is why the app's default is present on admission, with principal diagnosis as the sensitivity analysis.
- **Present on admission is often blank.** A complication counts only when its code is marked as arising during the stay; blank or unknown marks count as present on admission, so complications are undercounted.

**Treatments**
- **Medications are orders, not doses given, and strength isn't considered.** The app says "ordered", never "received". Check which drugs matched before you run.
- **No dose studies.** Dose, frequency and dose units are UCSF only, so a total daily dose can't be worked out.
- **Inpatient orders end at their scheduled end date.** The discontinued date is usually weeks or months after discharge, so it can't tell you when a hospital drug stopped.
- **Procedures can't be timed.** Every billed procedure carries the admission date, so a procedure can't be a treatment or an outcome. There are no surgical case or procedure tables for Fresno.
- *The next three apply once you can build your own medication variables (plan M8, in review).*
- **A drug that isn't found isn't always "no".** If your download lacks the year before admission, or has no clinic prescriptions, the app counts a missing drug as "unknown", not "no".
- **Medication outcomes are new starts.** Patients already on the drug at admission are left out, and so is a patient whose first order came before counting starts. If that happens more in one group, the comparison can be biased; the app warns you.
- **Routes matter.** Creams, eye drops and inhalers start unticked when you pick a drug's routes. Fresno labels IV drugs "injection" as well as "intravenous", so keep both when you want the IV form.

**Outcomes**
- **Deaths are those recorded in CHS Epic.** Deaths after discharge elsewhere are missed, so 30- and 90-day death are undercounts. In-hospital death is the most reliable.
- **Readmissions are CHS hospitals only.**

**Other variables**
- **Insurance is often unknown.** The admission's own coverage row rarely has a class, so the app uses the benefit plan type on the admission or the latest one in the year before, and keeps "Unknown" as its own group. Check how big the Unknown row is in Table 1 before making insurance your exposure.
- **Vitals don't describe the hospital stay.** Fresno vitals (blood pressure, weight, height, BMI) come almost entirely from clinic and home-care visits, so most admissions have none of their own.
- **Lab history depends on your download.** If labs were limited to hospital encounters, "the year before" means earlier admissions only, not clinic labs. A lab that wasn't downloaded looks the same as a lab that was never done.
- **Empty tables:** imaging, surgical cases, surgical procedures, the flowsheet tables and the dental tables are UCSF only.

## 7. Things that trip people up

- **Present on admission.** A diagnosis counts as present on admission unless its flag says it arose during the stay ("No"). Blank, exempt and unknown count as present.
- **Outcomes with follow-up shorten the enrollment window.** For death at 30 days, admissions must start at least 30 days before the data end so everyone can be followed. Screen 2 shows the study's actual window.
- **Too few events.** The app wants at least 10 outcome events and 50 patients in each exposure group, and about 10 events per covariate. If it blocks you, broaden the cohort or drop covariates. Table 1 and the flow diagram are still produced.
- **The sensitivity analysis.** The app reruns everything with the other diagnosis rule. If the two answers agree, your finding is sturdier.
- **Small numbers in exports.** Counts of 1 to 10 show as "<11" in exported files. Keep it that way for anything you share.
