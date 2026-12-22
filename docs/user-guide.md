# PatientExploring user guide

**Status:** draft, updated 2026-12-22 to match the app with M8 (build your own definitions). Written for investigators with no coding experience. Words in **bold** on first use are defined in the glossary, `CONTEXT.md`.

PatientExploring turns a PatientExploreR (PEDB) download into a study of hospital admissions. You answer one question per screen. At the end you get a flow diagram, a Table 1, a regression (or, for a treatment question, weighted risks), a methods paragraph, and a Word export ready for an abstract. The app runs on your own laptop and never sends data anywhere.

## Contents

1. [Before you start: the download is your pool](#1-before-you-start-the-download-is-your-pool)
2. [Pick your question type](#2-pick-your-question-type)
3. [The screens at a glance](#3-the-screens-at-a-glance)
4. [Study ideas](#4-study-ideas)
5. [Worked examples](#5-worked-examples)
6. [Build your own definitions](#6-build-your-own-definitions)
7. [What Fresno data can and can't tell you](#7-what-fresno-data-can-and-cant-tell-you)
8. [Things that trip people up](#8-things-that-trip-people-up)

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
| Labs | If you'll build a lab definition | Lab cut-offs and changes you build (section 6.3). Otherwise skip labs, the largest table, or scope them tightly (below) |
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
- The app can't yet move the start of its enrollment window to match your download, so admissions in the first year of a date-limited export still enter the study. Treat them with care. The app does count history the download doesn't cover as "not known" rather than "no" for drugs and labs (section 6.7).

### Put it together

- In PatientExploreR, build the cohort by ICD-10 code (and age if you like). Make the codes **broad enough to cover P, I and C**; you narrow it in the app.
- Choose the Fresno data source. The app keeps Fresno rows only, and its dates run from June 1, 2020 to May 31, 2025 (the **data end**).
- Export the tables marked *Yes* above, scoped as above. The app recognises each file by its columns, so file names don't matter, split files (e.g. `diagnoses1of2.csv`) are fine, and a missing table is simply treated as empty.
- Put all the CSVs in one folder on your laptop, outside any shared drive. That folder is what you choose on screen 0.
- **Big cohorts come in pieces.** PatientExploreR saves at most 1 million records per file, so a large cohort has to be split into several exports (for example by age band or by groups of codes). Put every piece in the same folder, loose or one subfolder per piece. A patient who falls in two pieces is not counted twice: a row that appears in more than one file is kept once. If any file has exactly 1,000,000 rows, screen 0 warns that it was probably cut off; split that piece again.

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
| 2 | Who is in the study | **Qualifying diagnosis** (a signed-off code set or your own **custom code set**), the **diagnosis rule**, observation stays, age range, exclusions, first or every admission; keep all admissions or leave out elective ones; keep or leave out by a definition you build | Watch the live admission count. The other diagnosis rule runs automatically as a sensitivity analysis |
| 3 | Time zero | Nothing to choose: **time zero** is the admission date | Eligibility, exposure and the start of follow-up all line up here, which avoids immortal time bias |
| 4 | Exposure or intervention | Association: a library variable or one you build. Treatment decision: drug vs. no drug, drug A vs. drug B, or a shorter vs. a longer course, with the **grace period** and **washout** | The exposure must be known at admission. Live counts of P, I and C. The comparison group is always the rest of P; to compare with a narrower group, change who is in the study on screen 2 |
| 5 | Outcome | In-hospital death, LOS, death at 30 or 90 days, 30-day readmission, or one you build (section 6.4) | Outcomes with follow-up shrink the **enrollment window** (see section 6) |
| 6 | Covariates | What the model adjusts for, from the library or built yourself | Suggested ones are ticked. Fewer is often better: about 10 outcome events per covariate |
| 7 | Check and run | Review, then **Run the analysis** | The app blocks the regression if there are fewer than 10 outcome events or under 50 patients in any group, the comparison group included. Two optional results, off by default: the difference in mean LOS in days, and a p for trend across admission years. Table 1 has no other p-values |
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

**Treatment-decision questions**

- Drug vs. no drug, drug A vs. drug B, or a shorter vs. a longer course of one drug (section 6).
- A drug started in the first day or two of an admission versus not starting it: steroids in pneumonia, for example. The treatment must be a **medication order**. Procedures can't be treatments, because Fresno billing stamps every procedure on the admission day, so the app can't tell whether it happened within the grace period.

**Your own definitions**

- Treatments, exposures, covariates and outcomes made from your own diagnoses, drugs, lab cut-offs and lab changes. See [section 6](#6-build-your-own-definitions).

**Not possible**

- Anything by season, month or weekday. PEDB dates are shifted, so these can never be studied.

## 5. Worked examples

Each example lists what to download and what to pick on each screen. Screens not listed keep their defaults.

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
- **Watch for:** insurance is often unknown in Fresno data (section 7); if the Unknown group is large, the comparison may not mean much. "HMO" mixes Medi-Cal managed care and commercial plans (the caveat shows on screen 4). The app no longer offers procedures such as TAVR, as an outcome or a treatment, because Fresno billing stamps every procedure on the admission day.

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
- **Closer to the paper:** on screen 2, *Leave out elective admissions* (NIS studies often do, since planned stays are for different, usually lower-risk, reasons; admissions with no recorded type are kept, and the app warns when there are many). On screen 6, *Age group*, *Charlson group*, combined *race and ethnicity*, and flags for *arrhythmia*, *prior MI*, *high cholesterol* and *tobacco use* (the AHRQ Elixhauser set has none of these; the flags use DRAFT code sets). The paper's own covariates were measured on the NIS record; here they come from the admission plus the year before.

### Example 6: Myxedema coma vs. other hypothyroidism (NIS-style, Chen 2024)

Based on Chen et al., *Thyroid* 2024;34(4):419-28 ([doi](https://doi.org/10.1089/thy.2023.0559)): among admissions for hypothyroidism, how do death and LOS compare for myxedema coma?

- **Download:** **all** hypothyroidism (E03 and E89.0), not just myxedema coma (E03.5). The other hypothyroidism admissions are your comparison group.
- **Screen 1:** association.
- **Screen 2:** custom code set E03 (all subcodes) and E89.0; **principal diagnosis**; age 18 and over; first admission only; *Leave out elective admissions*, as the paper did.
- **Screen 4:** build an exposure (section 6): what *Diagnosis*, E03.5; when *principal diagnosis*; name it *Myxedema coma*. Don't use the library's *Hypothyroidism* flag: it covers every patient in P, which leaves no comparison group.
- **Screen 5:** *In-hospital death* (then rerun with *Length of stay*).
- **Screen 6:** age, sex, race, insurance, Charlson index.
- **Watch for:** the exposure sits inside the qualifying diagnosis here, so watch the live P, I and C counts on screen 4: the comparison group needs at least 50 patients too. You can also tick the optional LOS difference in days on screen 7.

### Example 7: Steroids in community-acquired pneumonia (treatment decision, STEP trial)

Emulates the STEP trial (Blum et al., *Lancet* 2015;385:1511-8, [doi](https://doi.org/10.1016/S0140-6736(14)62447-8)): in adults admitted with CAP, does starting systemic steroids within a day of admission change death at 30 days? This is the app's own test study; its code sets are signed off.

- **Download:** everyone with pneumonia or influenza codes (J09 to J18, A48.1), including COVID-19 (U07.1) and the non-community pneumonias, so the app can recognise and leave them out.
- **Screen 1:** treatment decision.
- **Screen 2:** *Community-acquired pneumonia* (version 2: bacterial, viral and influenza pneumonia, J17 and Legionnaires'); present on admission; age 18 and over; exclusions *COVID-19* and *Pneumonia that is not community-acquired* (ventilator-associated, Pneumocystis, CMV, congenital, TB). Each patient's first qualifying admission is used automatically.
- **Screen 4:** treatment *Systemic corticosteroids*; grace period **1 day** (STEP randomised within 24 hours); washout **90 days** (365 would drop anyone with one past steroid burst).
- **Screen 5:** *Death within 30 days*.
- **Screen 6:** keep the suggested covariates; they feed the treatment model behind the weights.
- **Read it as:** weighted risk of death in each group first, then the risk difference and risk ratio. Check the balance table: every standardized difference should be under 0.10 after weighting.
- **Watch for:** the data hold orders, not doses given. Patients who start steroids after day 1 stay in the comparison group (intention to treat), just as in a trial. The STEP trial did not have mortality as its primary endpoint, so treat this as a method example, not a finding.

## 6. Build your own definitions

No ready-made list can hold every outcome or treatment an investigator needs. So instead of picking only from the app's library, you can build a definition yourself. Every definition is three choices: **what**, **when** and **rule**.

### 6.1 The builder

The same panel opens from screens 2 (who is in the study), 4 (exposure or treatment), 5 (outcome) and 6 (covariates). It offers only the timing choices that the role allows, so a covariate can't peek past time zero and an outcome can't reach before it.

| What | When, for a baseline definition (covariate, exposure, who is in the study) | When, for an outcome | Rule |
|---|---|---|---|
| **Diagnosis** (ICD-10 codes you pick) | On the admission and present on admission, or in the year before. For an exposure, also the principal diagnosis | A complication: on the study admission and marked as arising during the stay | Any code in your list |
| **Medication** (drugs you pick) | Active at admission, or any order in the year before | First new order after a day you choose, to discharge or within N days | Any order in your list |
| **Lab** (tests you pick) | The latest result from 365 days before admission through the admission day | First, last, highest or lowest result from day 1 to discharge, or within N days | A cut-off, or a change from baseline |
| **Readmission for a cause** | Not offered | Within N days of discharge | The readmission's principal diagnosis is in your list |

As you build, the panel shows the sentence that will go in your methods ("Low ferritin: latest ferritin from 365 days before admission through the admission day was below 100 ng/mL"). Press **Preview** to see how many patients in your cohort are "yes" and for how many it isn't known or measured. **It never shows the outcome by group**, so you can't tune a definition until the result looks good.

You can also **combine** saved definitions with "any of" or "all of". For example, "low ferritin or low transferrin saturation" (any of), or "a sepsis diagnosis and a lactate above 4" (all of). Outcomes counted from admission can't be combined with outcomes counted from discharge.

Everything you build stays **yours**. It is saved in your study file, not in the app, and the methods paragraph says it was made in the app and not signed off by the PatientExploring Build Team. The export adds a table listing each definition in words, with the drugs or labs that matched.

### 6.2 Treatments

On screen 4, a treatment-decision question asks which comparison you want:

1. **Drug vs. no drug.**
2. **Drug A vs. drug B** (an active comparator: two drugs a clinician could choose between). Time zero can be the admission or, for drugs usually started at discharge, the discharge date.
3. **A shorter vs. a longer course of one drug** (section 6.6).

To pick the drugs, the **medication picker** browses what is actually in your download: therapeutic class, then pharmaceutical class, subclass and drug.

- Tick a class and press *Include the ticked* to take every drug in it. Then tick what doesn't belong and press *Leave out the ticked* ("glucocorticoids, except hydrocortisone"). A drug you leave out stays out, even when its class is ticked.
- Pick routes separately. Creams, eye drops and inhalers start unticked. Fresno orders may label IV drugs "injection" as well as "intravenous", so keep both for the IV form.
- Each class and drug shows how many patients have an order for it.
- Drugs ordered for fewer than 11 patients aren't listed by name. Type how the name starts to reach one.
- **Read the list of matched drugs before you run.** Treatments come from orders, not doses given, and strength isn't considered.

### 6.3 Lab cut-offs and lab changes

The app has no ready-made lab outcomes, not even kidney injury. You define the rule yourself, and the methods paragraph states it word for word.

- **Pick the lab.** The list starts with the labs most patients have, with each lab's units and number of patients. Search by name or LOINC code, or narrow by group if your download has groups. Labs are matched by LOINC code. A result with no code is found only if you also pick that lab by name.
- **Confirm one unit.** Results in another unit aren't converted; they're left out and counted.
- **Baseline** is the latest result from the year before through the admission day. On the admission day the first result counts. In a treatment-decision study, one drawn after the treatment was ordered is skipped (a result with no collection time is kept).
- **Rule: a cut-off** ("ferritin below 100") **or a change from baseline**, as an amount, a percent or a ratio. A change needs a baseline; without one, the outcome is unknown.
- **"<5" or ">1500"** counts only where it settles the rule: ">1500" is above 100, but doesn't settle "above 2000". Text results are ignored.
- **Not measured is never "no".** As a covariate it's its own group. In eligibility, patients without the lab leave at their own flow step. As an outcome, they leave the main result, and a second analysis counts them as no event.
- **New, not long-standing.** For a lab-change outcome, a change already there before counting starts is left out as not new. A cut-off isn't, because a level can be long-standing.

**Example: a rise in creatinine as an outcome.** To ask about kidney injury in the first week, build an outcome on screen 5:

1. **What:** *Labs*. Search "creatinine" and pick serum or plasma creatinine (LOINC 2160-0). Leave urine creatinine out: it often has the same name. Confirm the unit, mg/dL.
2. **When:** *Within a number of days of admission*; start counting on day 1 and stop after day 7.
3. **Rule:** which result: *Highest*. Compare it with *The patient's own baseline*. *Rose* by at least *1.5*, measured as *Times the baseline*. Check that last box: it starts on "An amount", which would mean a rise of 1.5 mg/dL.
4. **Name** it, for example "Creatinine rise, 1.5 times baseline within 7 days", and save.

**Preview** shows how many patients are "yes", how many had already risen before counting started, and for how many it isn't known. Patients with no baseline creatinine are "not measured", and patients whose creatinine had already risen before counting started are left out as not new. Your methods paragraph will say exactly this, so cite the definition you're following (for example, the KDIGO creatinine criterion) and note how yours differs: this one has no urine output and uses a 7-day window.

### 6.4 Outcomes you build

- **Complications:** a diagnosis on the study admission marked as arising during the stay. Undercounted, because blank or unknown marks count as present on admission.
- **New medication starts:** the first order after the day you choose. Patients already on the drug at admission are left out, and so is a patient whose first order came before counting starts; the app warns you if that happens more in one group. In a treatment-decision study, counting starts after the grace period.
- **Lab outcomes:** section 6.3.
- **Readmission for a cause:** the readmission's principal diagnosis is in your list. About 3 in 10 admissions have no principal diagnosis, so a second analysis counts the code in any position. CHS hospitals only.

### 6.5 Who is in the study

On screen 2, a baseline definition can keep or leave out admissions: for example, keep only patients whose latest hemoglobin before admission was below 10 g/dL. Patients the definition can't be worked out for (no lab, no history) leave **either way**, at their own step in the flow diagram, so your study population leans toward patients who had the test. Say so in your limitations.

### 6.6 Comparing treatment durations

Choose "A shorter with a longer course of one treatment" on screen 4 and give two day ranges that don't overlap (say, 3 days or less vs. 5 days or more). Time zero becomes the day treatment starts, and the outcome is death within 30 or 90 days.

- **Why not just group patients by the days they completed?** A patient who dies on day 3 can't finish 7 days, so longer courses would look better (immortal time bias). The app follows every patient in both groups, drops them from a group on the day their treatment stops fitting it, and weights similar patients who stayed ("clone, censor and weight"; Hernán, *BMJ* 2018, [doi](https://doi.org/10.1136/bmj.k182)).
- **How days are counted:** from orders, not doses given. A gap of one day doesn't end a course. A discharge prescription continues it, unless it has no end date or runs over 30 days (it may be long-term treatment).
- If most discharge prescriptions can't be used, the app counts **hospital days only** and says "in hospital" everywhere.
- **The app refuses** when under 80% of patients have a known last day of treatment in hospital, a group has under 50 patients, or fewer than 10 died.
- **Don't use it when** most patients go home on the drug, when the length was decided by something the data don't show (cultures, speed of recovery), or when the treatment is given once.
- **Remaining bias:** patients who improve quickly often get shorter courses. The data have little day-to-day clinical detail, so some of this bias remains, and the results say so.

### 6.7 Missing history is "not known", not "no"

The app works out how far back each table in your download reaches. If a patient's year before admission isn't covered, or the download has no clinic prescriptions, a drug or lab that isn't found is **"not known"** rather than "no", and the new-user rule can't be confirmed for that patient (a second analysis leaves them out). If this affects more than 1 in 5 patients, the screen names the table that's short and suggests a wider export (section 1).

## 7. What Fresno data can and can't tell you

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

## 8. Things that trip people up

- **Present on admission.** A diagnosis counts as present on admission unless its flag says it arose during the stay ("No"). Blank, exempt and unknown count as present.
- **Outcomes with follow-up shorten the enrollment window.** For death at 30 days, admissions must start at least 30 days before the data end so everyone can be followed. Screen 2 shows the study's actual window.
- **Too few events.** The app wants at least 10 outcome events and 50 patients in each exposure group, and about 10 events per covariate. If it blocks you, broaden the cohort or drop covariates. Table 1 and the flow diagram are still produced.
- **The sensitivity analysis.** The app reruns everything with the other diagnosis rule. If the two answers agree, your finding is sturdier.
- **Small numbers in exports.** Counts of 1 to 10 show as "<11" in exported files. Keep it that way for anything you share.
