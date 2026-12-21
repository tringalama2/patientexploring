# PatientExploring

A no-code app that lets residents turn a PatientExploreR (PEDB) export into an admission-anchored study: who is in it, what they are compared by, what happened to them, and the Table 1 and regression that answer the question.

## Language

### Admissions and time zero

**Qualifying admission**:
Any admission that meets the study's eligibility rules.
_Avoid_: eligible admission, index event

**Index admission**:
A patient's first qualifying admission. Every patient in a study has exactly one.
_Avoid_: using it for any admission that sets a time zero

**Study admission**:
A qualifying admission that becomes a row in the analysis. Its admission date is its time zero. Under "first admission only" it is the patient's index admission; under "every qualifying admission" every qualifying admission is one.
_Avoid_: unit, analysis unit, row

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
