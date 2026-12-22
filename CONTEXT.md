# PatientExploring

A no-code app that lets residents turn a PatientExploreR (PEDB) export into an admission-anchored study: who is in it, what they are compared by, what happened to them, and the Table 1 and regression that answer the question.

## Language

### People

**Investigator**:
The person who builds and runs a study in the app, usually a resident. A role, not a job title: a Build Team member running their own study is an investigator for that study.
_Avoid_: resident, user, researcher

**Build Team**:
The PatientExploring Build Team: the people who build the app and sign off code sets and library variables.
_Avoid_: study team, developer, Steve

### Admissions and time zero

**Time zero**:
The moment eligibility, the exposure (or treatment strategy), and the start of follow-up line up. Always the study admission's admission date.
_Avoid_: T0 (outside code), index date, baseline date

**Qualifying admission**:
Any admission that meets the study's eligibility rules.
_Avoid_: eligible admission, index event

**Index admission**:
A patient's first qualifying admission. Every patient in a study has exactly one.
_Avoid_: using it for any admission that sets a time zero

**Study admission**:
A qualifying admission that becomes a row in the analysis. Its admission date is its time zero. Under "first admission only" it is the patient's index admission; under "every qualifying admission" every qualifying admission is one.
_Avoid_: unit, analysis unit, row

**Qualifying diagnosis**:
The code set an admission must carry to qualify.
_Avoid_: index diagnosis, index event, index condition, condition list

**Diagnosis rule**:
How the qualifying diagnosis must appear on the admission: *present on admission* (any position, and not marked as arising during the stay) or *principal diagnosis*. Whichever rule is not chosen runs as the sensitivity analysis.
_Avoid_: cohort rule, dx position

**Present on admission (POA)**:
A diagnosis counts as present on admission unless its POA flag says it arose during the stay ("No"). A blank, "Exempt", "Unknown" (documentation insufficient), or "Clinically undetermined" flag counts as present. For a treatment-decision question, a qualifying diagnosis marked "No" never qualifies the admission, even as the principal diagnosis. For an association question, it may qualify the admission as the principal diagnosis.

**Admission type**:
Inpatient admissions only, or inpatient admissions plus observation stays.

### Code sets and the library

**Code set**:
A named list of codes (ICD-10-CM or CPT) with its source and version.
_Avoid_: codeset (in prose), code list, condition list

**Signed-off code set**:
A code set reviewed by the PatientExploring Build Team and shipped with the app.
_Avoid_: reviewed by the study team, approved list

**Custom code set**:
A code set an investigator builds in the app's picker. It stays theirs, saved inside their study file, and the methods paragraph labels it as theirs. Shipping it would make a new, separate signed-off code set; the custom one never changes status.
_Avoid_: your own list, user list

**Custom variable** (proposed, M8; awaits Steve's wording):
A yes/no exposure, outcome or covariate an investigator builds in the app from a custom code set or a custom medication set plus a rule for when it counts. It stays theirs, saved in their study file, like a custom code set.
_Avoid_: user-defined variable, calling it a library variable

**Custom medication set** (proposed, M8; awaits Steve's wording):
Classes and drugs an investigator picks from their download, with any left out and the routes that count. Used for a built treatment or a custom variable.
_Avoid_: drug list, formulary

**Library variable**:
A ready-made variable built from code sets plus rules (e.g., Elixhauser, Charlson, HFRS, in-hospital death, insurance group), which an investigator picks as an exposure, outcome, or covariate.
_Avoid_: calling it a code set

### What is measured when

**Baseline**:
Known at or before time zero: recorded in the lookback, or present on admission for the study admission.
_Avoid_: pre-admission, prior

**Active at admission** (proposed, M8; awaits Steve's wording):
Of a medication: an outpatient prescription started before time zero and still running at time zero. A prescription with no stop date counts for 365 days. It says the drug was prescribed, not that it was taken.
_Avoid_: home medication, on the drug, prevalent use

**Unknown** (of medication history):
A baseline medication that isn't found, when the download doesn't hold enough history to say it wasn't there. It is its own category, never counted as "no".
_Avoid_: missing, no

**Comorbidity**:
A baseline diagnosis. A diagnosis coded on the study admission is a comorbidity unless its POA flag is "No". Comorbidity scores (Elixhauser, Charlson, HFRS) follow their source's own POA rule instead.

**Complication**:
A diagnosis on the study admission whose POA flag is "No". It can only be an outcome. Counts are conservative, since blank or "Unknown" flags count as present on admission.
_Avoid_: in-hospital diagnosis, hospital-acquired condition

**Covariate**:
A baseline variable the model adjusts for.
_Avoid_: confounder (unless the investigator means it), adjustment variable

**Table 1 variable**:
A baseline variable shown in Table 1 but kept out of the model (e.g., the 38 Elixhauser flags).
_Avoid_: describe variable

### Questions

**Question type**:
What a study asks: an association question or a treatment-decision question.
_Avoid_: pathway, pathway A/B (outside code)

**Association question**:
How a characteristic relates to an outcome. Trends over time are association questions with admission year as the exposure, not a separate type.
_Avoid_: trend question, pathway A

**Treatment-decision question (target trial emulation)**:
Whether choosing one treatment strategy over another changes outcomes, answered by emulating a target trial.
_Avoid_: causal question, TTE question, pathway B

**Exposure**:
In an association question, the characteristic the cohort is compared by (the I in PICO). It must be known at time zero.
_Avoid_: using it in a treatment-decision question (that is the intervention)

**Outcome**:
What happens to a study admission after time zero, within its follow-up period (e.g., in-hospital death, LOS, 30-day readmission, a complication).
_Avoid_: endpoint, result

**Comparison group**:
The group the exposure group is compared against (the C in PICO); odds ratios are measured relative to it. In a treatment-decision question, it is the study admissions assigned to the other treatment strategy.
_Avoid_: reference group, control group, unexposed

**Treatment strategy**:
In a treatment-decision question, one of the two choices a clinician could make, started within the grace period.
_Avoid_: exposure, treatment group, arm

**Intervention**:
In a treatment-decision question, the treatment strategy being tested (the I in PICO), and the group of study admissions assigned to it. It plays the role the exposure plays in an association question.
_Avoid_: arm, treatment arm, exposure

**Built treatment** (proposed, M8; awaits Steve's wording):
A treatment strategy defined by a custom medication set instead of a signed-off code set.
_Avoid_: custom drug, user treatment

**Active comparator** (proposed, M7; awaits Steve's wording):
A comparison group that receives a second treatment strategy instead of no treatment, such as oral iron compared with IV iron. Study admissions that received neither strategy are not eligible; those with both count as the intervention.
_Avoid_: control drug, active control

**Time zero at discharge** (proposed, M7; awaits Steve's wording):
In a treatment-decision question, time zero set to the discharge date of the index admission, for a treatment chosen during the stay or at discharge. The stay is the treatment window, only patients alive at discharge and not discharged to hospice are eligible, covariates are still measured as of admission, and the outcome is counted from discharge.
_Avoid_: discharge index date

### Windows and periods

**Shifted date**:
Every date in PEDB, moved back by a fixed 0 to 364 days per patient for de-identification. Intervals between one patient's dates are real; a date's place in the calendar is not. So no variable may depend on season, month, week, weekday, weekend, or holiday. Admission year is the only calendar variable allowed, and it carries an off-by-up-to-one-year caveat.
_Avoid_: calendar date, real date

**Enrollment window**:
The dates a study admission's time zero may fall in: from June 1, 2020 to the data end minus the outcome's follow-up period. It depends on the outcome chosen, and the app shows the study's actual window.
_Avoid_: data window, study period

**Data end**:
The last date the Fresno export covers (May 31, 2025). The export holds history from well before the enrollment window.
_Avoid_: data window

**Lookback**:
The 365 days before time zero in which baseline is measured.
_Avoid_: using it for the washout

**Washout**:
In a treatment-decision question, the 365 days before time zero in which a study admission must show no use of either treatment strategy (the new-user rule).
_Avoid_: new-user lookback

**Grace period**:
The days after time zero (default 0 to 2) in which a treatment strategy must start.

**Course** (proposed, M8; awaits Steve's wording):
The run of days a patient is on a treatment, counted from orders: day 1 is the day the first hospital order starts, and short gaps don't end it. Used to compare durations.
_Avoid_: exposure time, days of therapy

**Known days of treatment** (proposed, M8; awaits Steve's wording):
The part of a course the export shows. After it, a course has stopped, ended in death, or is not known (for example, treatment that may go on at another facility).
_Avoid_: treatment length, when some of it isn't known

**Follow-up period**:
From time zero to the outcome's horizon (e.g., 30 or 90 days), or to discharge for in-hospital outcomes.

### Studies

**Study**:
The full set of choices a resident makes (question, eligibility, exposure, outcome, covariates). It holds no patient data.
_Avoid_: project, analysis

**Study file**:
A study saved to disk, so it can be reopened, shared, and re-run.
_Avoid_: project file

**Cohort**:
The study admissions that pass every eligibility step. Its size is counted the way Table 1 counts it: patients under "first admission only", admissions (with unique patients alongside) under "every qualifying admission".
_Avoid_: population, sample, using "cohort rule" for the diagnosis rule
