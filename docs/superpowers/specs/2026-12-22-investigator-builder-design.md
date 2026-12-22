# Investigator-built treatments, outcomes and covariates (M8): design

**Status:** Draft for Steve's review, 2026-12-22. Nothing here is built. The build plan is `docs/superpowers/plans/2026-12-22-v1-m8-investigator-builder.md`.

## 1. Why

The app can only compare treatments we have shipped as code sets, and only use variables we have added to the library. Steve (2026-12-21): "we can't build a treatment option for every possible question. The DuckDB database will have all of the pharmacology classes and categories so the users can make decisions based on their data."

**Goal:** an investigator with no coding experience can define a treatment, an outcome or a covariate from what is in their own download, and run a sound study with it, without waiting for the Build Team.

**What would make this a failure even if it works:**
- An investigator builds something that is measured after treatment and adjusts for it, and the app lets them.
- A definition silently misses patients (for example, IV orders with a blank drug name), and nobody notices.
- Two people reading the methods text could not rebuild the same definition.

## 2. What Steve decided (2026-12-21)

| Topic | Decision |
|---|---|
| Comparisons | Drug vs. no drug, drug A vs. drug B, duration X vs. duration Y |
| Dose | Skipped for now |
| Outcomes and covariates | Diagnoses, medications, labs, readmission for a cause. Vitals were in the first plan; left out of this phase after check 27 (2026-12-22) |
| Lab rules | Cut-off, plus change from baseline |
| Duration | Hospital days plus the discharge prescription. If the real data can't support that, fall back to hospital days only |
| Real-data testing | A right heart failure download of about 300 patients, with labs limited to 2023-2025 encounters. The full heart failure download was over 20 GB (2026-12-22) |
| Download size | Investigators are advised to use 100 to 1,000 patients, encounters within 2020-2025 or less, and an export limited around an index event (2026-12-22) |

Everything else in this document is Claude's proposal. The ones worth checking are listed in section 11.

## 3. Limits of the Fresno export

| Fact | Effect | Source |
|---|---|---|
| Medication frequency, dose unit and quantity unit are UCSF only | No total daily dose, so dose stays out | PEDB field dictionary |
| Orders, not administrations | Text says "ordered", never "received" | M5b |
| IV and compounded antifungal orders often have a blank generic name | The order name stands in when the generic name is blank | cocci-cohort `04_treatment.sql`; PR 27 does this |
| Generic names can carry strength and form | Names must be grouped into drugs | Check 27: cutting names at the first number halves the list |
| Labs always had a LOINC code and a collection time; about 10% of results are not plain numbers and 12% have no unit | LOINC finds labs, with the name as a backup. Text results need rules | Check 27 |
| Discharge prescriptions usually have a stop date (86%, antibiotics 99%), but 28% of the antibiotic ones run over 30 days | A long prescription may be long-term treatment, so its length can't be taken at face value (section 7) | Check 27 |
| Inpatient orders: the scheduled end fits the stay (90% of antibiotic and 95% of IV loop diuretic orders end between the start and the discharge day). The discontinued date does not (over half fall more than 30 days after discharge) | Inpatient orders end at the scheduled end (section 7) | Check 27 |
| Vitals come almost entirely from home care and clinic visits. 1.4% of admissions have a weight of their own, 20% have one in the year before, and 9% in the 90 days after discharge | Vitals can't describe the hospital stay, and most patients would be "not measured", so vitals are left out (section 12) | Check 27 |
| Vitals are only BP, BMI, height and weight, dated to the encounter | Change between visits works. Change within one stay can't be timed | PEDB field dictionary |
| Downloads are often limited to some encounters, to keep files small | Earlier labs and orders are missing, which can look like "never had it" (section 6, rule 9) | Steve, 2026-12-22 |
| Dates are shifted per patient | Only intervals are used (existing rule) | CONTEXT.md |

Check 27 (`tools/validate/builder_checks.R`) measures the unknowns on real data: blank names, usable stop dates, LOINC and unit completeness, baseline values, and vitals per stay. It prints counts and shares only. It also reports how far back each table reaches. First run on the right heart failure download: 2026-12-22 (`docs/validation-results.md`).

## 4. Approaches considered

1. **Keep adding to the shipped library.** Every definition is reviewed, but each new question waits for us. This is the problem Steve raised.
2. **One builder, where every definition is "what, when, rule" (chosen by Steve, 2026-12-22).** One set of screens and one timing check cover all roles. It extends the custom variables already designed in the M6 plan. It can't express every possible definition.
3. **A free query builder** with nested conditions on any field. It is the most flexible, but it is hard to use without coding experience, and timing mistakes would be easy to make and hard to detect.

Approach 2 gives up some flexibility so that the app can check every definition for timing errors.

## 5. How it works for the investigator

### 5.1 The builder

The same panel opens from eligibility, treatment, outcome and covariate screens, and shows only the choices that role allows.

```
 Build a covariate                                     used as: covariate
 1 WHAT   ( ) Diagnosis  ( ) Medication  (o) Lab
          Search: ferritin
          [x] Ferritin           LOINC 2276-4   ng/mL    1,204 patients
          [ ] Ferritin, outside  no LOINC       ng/mL       38 patients
 2 WHEN   (o) At admission (latest value from the year before through day 0)
 3 RULE   (o) Below [100]   ( ) Above [ ]   ( ) Between [ ] and [ ]
 Name     Low ferritin
 --------------------------------------------------------------------
 In your cohort: 412 yes, 390 no, 96 not measured
 In words: "Low ferritin: latest ferritin from 365 days before
 admission through the admission day was below 100 ng/mL."
                                                    [Save variable]
```

The lab list opens with the labs most patients have, and narrows by LOINC group (when the download has groups) or by typing a name or code. Each line shows the lab's units and patients. Labs with fewer than 11 patients in any one unit are counted but not listed.

(The numbers are made up.) The sentence at the bottom is the one that goes in the methods text.

### 5.2 Choosing drugs

The medication picker browses the investigator's own data in a tree: therapeutic class, pharmaceutical class, subclass, drug. Search works at any level.

- Ticking a class includes every drug in it. Drugs can then be unticked, for example "Glucocorticoids, except hydrocortisone".
- Routes are ticked separately. Topical, eye, ear, nasal and inhaled routes start unticked.
- Counts are patients in the download, with 1 to 10 shown as "<11".
- Drugs ordered for fewer than 11 patients are not listed by name. They show as one "rare drugs" line. A typed name ("starts with") can still reach them.
- Orders with no class are listed under "No class recorded", so they are visible rather than lost.

### 5.3 What, when and rule

| What | When: baseline (covariate, exposure, eligibility) | When: outcome | Rule |
|---|---|---|---|
| Diagnosis | On the admission and present on admission, or in the lookback; or principal diagnosis | Complication: on the study admission with POA = No | Any code in the set |
| Medication | Active at admission: an outpatient order that started before time zero and had not stopped; or any order in the lookback | First order after a chosen day, to discharge or within N days | Any order in the set |
| Lab | Latest value from 365 days before admission through day 0; if several on day 0, the first | First, last, highest or lowest value from day 1 to discharge, or within N days | Cut-off, or change from baseline (amount, percent or ratio) |
| Readmission for a cause | Not offered | Within N days of discharge | Principal diagnosis in the set |

**Combining:** a definition can also be "any of" or "all of" other saved definitions. This is needed for lab-defined iron deficiency as used in AFFIRM-AHF: ferritin below 100, or ferritin 100 to 299 with transferrin saturation below 20%.

**Eligibility:** baseline definitions can also be required or excluded on screen 2, which is how lab-based inclusion works.

### 5.4 Treatments

Screen 4 for treatment-decision questions asks which comparison:

1. **Drug vs. no drug.** Pick one treatment, from the signed-off list or built here.
2. **Drug A vs. drug B.** Pick two. This is M7's active comparator, with built treatments allowed.
3. **Shorter vs. longer course.** Pick one treatment and two day ranges, such as 5 days vs. 7 days or more.

The preview shows the size of each group and the drugs that matched. **It never shows outcomes by group**, so definitions can't be tuned until the result looks good.

## 6. Rules that protect the result

1. **Role limits timing.** Baseline definitions can't use anything after time zero, and outcomes can't use anything before it. This uses the app's existing timing check. The builder doesn't offer disallowed choices, and opening an edited study file runs the same check.
2. **Medication outcomes are new starts.** Patients already on the drug at time zero can't have the outcome, and leave at a flow step. In a treatment-decision study the outcome window starts after the grace period.
3. **The treatment can't also be the outcome or a covariate.** The app compares the drugs that matched, not just the names of the definitions.
4. **"Not measured" is not "no".**
   - Covariate: "Not measured" is its own category.
   - Eligibility: patients without the lab leave at their own flow step, with a count.
   - Outcome: patients without a value are left out of the main analysis and counted. A sensitivity analysis counts them as having no event.
5. **One unit per lab.** The investigator confirms the unit. Results in another unit are not converted. They are left out and counted.
6. **Results like "<5" or ">1500"** are used only when they settle the rule. ">1500" is above 100, but does not settle "above 2000". Those that don't settle it count as not measured.
7. **Day 0 labs.** The first value on day 0 is used, since later ones may follow treatment. Collection times are filled (check 27), so a value taken after the first treatment order is not used as baseline.
8. **No change without a baseline.** A change rule needs a baseline value. Otherwise the outcome is unknown.
9. **Missing history is not "no".** The app works out where each table's data starts in this download. If the table doesn't cover the whole lookback before a patient's admission:
   - a baseline medication or lab that isn't found is "not known" instead of "no";
   - the new-user rule can't be confirmed for that patient. The flow step counts them, and a sensitivity analysis leaves them out.
   - A download can reach back in time and still hold hospital encounters only. Then clinic prescriptions are missing, so the app also checks that the history includes outpatient encounters. Without them, "not on the drug before" is "not known".
   - A download can also be cut to a window around an index event, holding only days or weeks for each patient. So at least 20% of the study's patients must have an order from before the look-back; otherwise "not found" is "not known" for everyone (added after the Part 1 review; the 20% is Claude's call).
   - If this affects more than 20% of the cohort, the screen says which table is short and suggests a wider export.
10. **Built definitions stay the investigator's own.** They carry the existing "not signed off by the Build Team" label (CONTEXT.md, custom code set).

## 7. Duration

**Can the data support it?** Yes, for drugs that pass a check inside the app. The bar set before check 27h was that 80% of stays have their last order stop on or before the discharge day:

| Drugs | Stays that met it | Bar |
|---|---|---|
| IV loop diuretics | 91% | Met |
| Antibiotics, all together | 77% | Just missed |

That bar was too blunt. It counted an order planned to end a few days after discharge as a failure, although such a patient was simply still on treatment when they left. No scheduled end fell more than 7 days after discharge for either group. What does make a course unknown is an order with no stop date (5% of antibiotic orders). So the overall yes or no is replaced by a check on each study's own drug and cohort: **at least 80% of patients must have a known last day of treatment in hospital, or the app does not run the comparison.**

**The problem.** A patient who dies on day 3 can never complete 7 days, so grouping patients by the days they completed makes longer courses look better (immortal time bias).

**The method** is clone, censor and weight ([Hernán, BMJ 2018](https://doi.org/10.1136/bmj.k182); step-by-step tutorial with R code, [Maringe et al., Int J Epidemiol 2020](https://doi.org/10.1093/ije/dyaa057)):

1. **Cohort:** new users who start the drug within the grace period. Time zero is the day the drug starts. Covariates are still measured as of admission.
2. **Clone:** each patient is copied into both groups.
3. **Censor:** a copy is dropped on the day its patient departs from that group's plan. Death while on treatment is not a departure, so it counts in both groups.
4. **Weight:** the remaining copies are weighted for the chance of staying uncensored, given baseline covariates and day.
5. **Compare:** risk by day 30 or 90, as risk difference and risk ratio. Confidence intervals come from resampling patients, so both copies stay together.

**Counting days**
- Orders for any drug in the treatment set are joined into one course. An IV to oral switch continues the course if both drugs are in the set.
- A gap of up to 1 day doesn't end a course. The gap is adjustable.
- An inpatient order's last day is the earlier of its scheduled end and its discontinued date. In practice that is the scheduled end.
- An inpatient order that runs past discharge ends on the discharge day, and the patient counts as still on treatment when they left. What happens next depends on the discharge prescription.
- An inpatient order with no stop date makes the course unknown from that order's start, unless a later order for the treatment shows it continued. Both copies are censored there.
- An order whose stop is before its start (1 to 2% of orders) is treated as cancelled.
- A discharge prescription continues the course until the earlier of its two dates.
- A discharge prescription longer than a limit the investigator sets (30 days unless changed) may be long-term treatment. Its length counts as unknown.

**If the discharge prescription has no usable end date**, how long the patient continued is unknown. Both copies are censored at discharge.

**If the patient went to another facility** (such as skilled nursing) without a matching prescription, the course may have continued there, and the export would not show it. This also counts as unknown from discharge.

**Fallback: hospital days only.** If fewer than 80% of the matching discharge prescriptions in the cohort have a usable end date (present, and within the limit above), the app switches to hospital days:
- On the first real-data run, all antibiotics together would fall below 80% (99% have a date, but 28% of those run over 30 days). A single drug may pass.
- The question becomes "days of the drug ordered in hospital".
- Patients sent home on a matching prescription are censored at discharge. Patients sent home without one stopped on their last order day. Patients sent to another facility are censored at discharge.
- The screen, methods text and results title all say "in hospital", and a warning explains why.
- If more than half the cohort goes home still on the drug, the app does not run the comparison, because too few courses are fully seen.

**Outcomes** in duration studies are death by day 30 or 90, and built outcomes that have a date. Readmission counted from discharge is not offered, because discharge comes after time zero and can depend on the course.

**Main limitation, stated in the output:** patients who improve quickly often get shorter courses. The export has little daily clinical detail, so weights use baseline covariates only, and some of this bias will remain.

## 8. What gets saved

The study file gains two lists, holding definitions only, never patient data:

- **Code sets** (existing `custom_codesets`), now with a kind: `icd10`, `medication` or `lab`. A medication set stores included classes and drugs, excluded drugs, and routes. A lab set stores LOINC codes, names and one unit.
- **Custom variables** (`custom_variables`, from the M6 plan): id, title, what, set, when, rule.

Opening a study on a different download re-runs the definitions there. If a drug or lab matches nothing, the app says so.

**Export:** a supplementary table lists each built definition in words, with the drugs or lab names that matched and their counts (small counts suppressed).

## 9. How this fits with M6 (PR 22) and M7 (PR 27)

- **M6:** this design **absorbs M6 Tasks 2 and 3** (custom variables and the ICD-10 picker on screens 4 to 6). Their rules carry over unchanged, and they become the diagnosis part of this builder. Building them separately would mean writing the same screens twice. **The rest of M6 stays as planned** and follows Part 1: PICO screens, non-elective filter, NIS groupings, new code sets, reporting extras and the two test studies.
- **M7:** Part 1 starts after PR 27 merges, since both change the treatment code. M7's active comparator, discharge time zero and drug-name matching are reused.
- **What reaches main first (Steve, 2026-12-22):** M8 ships without the iron study. It carries M7's engine (active comparator, time zero at discharge, split exports, drug-name matching, the washout's stop date). The iron study itself (T6), its code sets and its real-data checks stay in PR 27.
- **M7's "Later" list:** lab-defined eligibility and heart failure readmission are covered here.
- **Test names:** M7 uses T6, so M6's tests become T7 and T8. This phase adds T9 to T11.

## 10. Testing

**Synthetic data (in the repo, in CI).** Planted answers for each rule, including the awkward cases: blank generic names, combination drugs, mixed units, "<5" results, missing baselines, gaps in a course.

**Real data (Steve's Mac, right heart failure download, about 300 patients).** Aggregate checks that Steve runs locally. No patient data enters the repo or this project.

| Test | Study | What it proves |
|---|---|---|
| T9 | Systemic steroids **built** in the app from a class and routes, vs. the signed-off set | A built treatment gives the same groups as a reviewed one |
| T10 | Iron deficiency by **ferritin and TSAT**; outcomes creatinine 1.5 times baseline, and heart failure readmission within 30 days | Lab eligibility, combining, change from baseline and cause-specific readmission |
| T11 | IV loop diuretic for 3 days or less vs. 5 days or more, death by day 30 | Duration, and how often the fallback is needed |

For T10, about half of the admissions with a year of labs before them had a ferritin in that year or during the stay, so expect many patients to be "not measured".

About 300 patients is enough to check that definitions pick the right patients. It is probably too few to run every study, because the app requires 50 patients per group and 10 events. So each test has two parts:

1. **Definitions (must pass on real data):** the numbers of patients found, missed and not measured are right. This works at any size.
2. **Full analysis (must pass on synthetic data):** the effect estimate matches a planted answer. On real data it runs only if the limits are met. Being stopped by the limits is a correct result, not a failure.

These are software tests, not studies. T11 is confounded by how sick the patient is, and its result should not be interpreted. The diuretic is used because it should be common in this download and is given in hospital.

**Ready to use on real data when:** T9's two versions give the same groups apart from differences we can explain, no definition drops patients without a count on screen, and Steve can build T9 without help.

## 11. Calls Claude made that Steve can override

1. Timing comparisons (day 0 vs. day 2) are out, since Steve didn't name them.
2. "At admission" for a medication means an outpatient order still active at time zero. An order with no stop date counts as active for 365 days.
3. Outcomes that weren't measured are left out of the main analysis, with a sensitivity analysis counting them as "no event".
4. Cause-specific readmission uses the principal diagnosis, with any present-on-admission position as the sensitivity analysis. About 30% of admissions have no principal flag, so the main count runs low.
5. The fallback switches on below 80% usable end dates, and the comparison is refused when more than half go home still on the drug.
6. A course survives a 1-day gap.
7. Duration groups can't overlap, but can leave a gap (such as 5 days vs. 7 or more). A patient who falls between them is censored from both.
8. Drugs ordered for fewer than 11 patients are not listed by name.
9. **Changed by Steve, 2026-12-22:** no ready-made kidney injury outcome or creatinine set ships. Investigators define lab outcomes themselves, for example a creatinine at least 1.5 times baseline within 7 days, or up by 0.3 mg/dL, or either (combined). The builder compares with the baseline only, so a rise between any two results 48 hours apart, as in the [KDIGO definition](https://pmc.ncbi.nlm.nih.gov/articles/PMC4089595), can't be built yet.
10. History that a limited download doesn't cover counts as "not known", never as "no" (section 6, rule 9).

11. Inpatient orders end at the earlier of their two stop dates and never after discharge. A duration study runs only if at least 80% of its patients have a known last day of treatment in hospital. Antibiotics as a whole just missed the earlier bar (section 7).
12. A discharge prescription over 30 days counts as unknown length in a duration study.
13. "New user" needs outpatient history in the download, not only a full year of hospital records (section 6, rule 9).
14. In a duration study, discharge to another facility without a matching prescription counts as unknown, not as stopped.

Added while building Part 2 (labs, readmission, combining):

15. A lab is matched by its LOINC code. Results with no code are matched only when the investigator picks that lab by name, so a code and a name can sit in one definition.
16. Baseline is the latest result from 365 days before through the admission day: the first of that day, or the last of an earlier day. In a treatment-decision study a day-0 result collected after the first treatment order is skipped; one with no collection time is kept.
17. A lab cut-off outcome can be met by a patient already past the cut-off at admission. The screen says so and suggests a change from baseline, or leaving those patients out on screen 2. A change already there between admission and the day counting starts is not a new event: those patients leave the analysis at their own flow step, with a warning.
18. The analysis that counts unmeasured outcomes as "no event" also covers results that don't settle the rule and changes with no baseline.
19. "Any of" and "all of" work by three-valued logic and can be nested. Outcomes counted from admission and from discharge can't be mixed, and newly started medications can't be combined, because patients already on the drug leave the study.
20. On screen 2, an admission where a definition can't be worked out is left out whether the definition is required or excluded, at its own flow step.
21. (Removed with the ready-made kidney injury outcome; see 9.)

Added while building Part 3 (duration):

22. The outcome of a duration study is death by day 30 or 90 only. Built outcomes with a date are left for later, because the engine doesn't yet keep the day an event happened (section 7 allowed them).
23. "Home" is recognized from the discharge disposition's wording. Any label the app doesn't recognize, including a blank one, counts as another place, so the course is unknown rather than stopped. The wording is a placeholder until a real export's labels are checked.
24. An order with no stop date runs until the next order for the treatment starts. With no later order, only its first day is known.
25. Within the 30 or 90 days, day 1 is the day treatment starts, so follow-up runs through day 31 or 91. A patient who started late in the grace period needs that many more days inside the data.
26. The confidence intervals are percentiles of 500 resamples, and weights are cut off at the 1st and 99th percentiles in each group. Small covariate categories (under 10 patients) are combined, as in the other target trial analyses.
27. Table 1 has no group columns, because every patient starts in both groups.
28. The interface keeps ranges that don't work (overlapping, or blank) and refuses to run them, so the screen and the saved study always agree.

## 12. Not in this phase

- Dose, until the PEDB team adds frequency and dose unit to the Fresno export.
- Timing comparisons, three or more treatment groups, and add-on therapy (A plus B vs. A).
- Vitals: weight, BMI and blood pressure (Steve, 2026-12-22). About 80% of admissions had no weight in the year before, and those who did were mostly home care patients. Revisit if inpatient vitals reach the Fresno export.
- Unit conversion.
- Sharing definitions between investigators outside a study file.
