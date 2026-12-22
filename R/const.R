# Every fixed value lives here, with its source (dev spec section 4.4).
# Nothing else in the package may hard-code these.

#' Fixed values used across the package
#'
#' See dev spec section 4.4 for the source of each value.
#' @name pe_constants
#' @keywords internal
NULL

# Data_Source value of Fresno rows. Source: Steve's real Fresno export, spike
# Task 8 (2026-12-18): patients.csv and coverage.csv carry "FRESNO" (open item
# O2 resolved). The synthetic generator writes this value for Fresno rows and
# "UCSF_PEDB" for SF rows.
# For Task 8 the value can be tried without editing this file: set the
# environment variable PE_FRESNO_SOURCE before loading the package.
PE_FRESNO_SOURCE <- Sys.getenv("PE_FRESNO_SOURCE", "FRESNO")

# Enrollment window start: shifted T0 on/after this date guarantees the real
# date is too, because PEDB shifts dates backward 0-364 days (design 4.1).
PE_ENROLL_START <- as.Date("2020-06-01")

# Last date covered by the FRESNO_PEDB export (design section 3).
PE_DATA_END <- as.Date("2025-05-31")

# Ages above this are shown as this value (design section 3).
PE_AGE_CAP <- 90L

# Dates before this are PEDB's "unknown date" sentinel (e.g. 1899-12-31,
# seen in cocci-cohort 00_setup.sql) and become NULL at load (dev spec 4.1).
PE_MIN_VALID_DATE <- as.Date("1900-01-01")

# Spellings accepted for Yes/No flag columns, compared after trim + upper case.
# Source: spike Task 8 on a real Fresno export (2026-12-18, open item O3):
# Yes/No, 0/1, and Inpatient/Outpatient for the *_encounter_is_inpatient
# columns. The rest are kept for other exports.
PE_FLAG_YES <- c("Y", "YES", "1", "TRUE", "T", "INPATIENT")
PE_FLAG_NO <- c("N", "NO", "0", "FALSE", "F", "OUTPATIENT")
# Spellings that mean "not known" and load as NULL without counting as a
# failed cast. Source: same export, diagnosis_present_on_admission holds
# "Unknown", "*Unspecified" and "*Not Applicable" besides Yes/No.
# The second run showed two longer POA labels too.
PE_FLAG_UNKNOWN <- c(
  "UNKNOWN", "*UNSPECIFIED", "UNSPECIFIED", "*NOT APPLICABLE", "NOT APPLICABLE",
  "CLINICALLY UNDETERMINED", "EXEMPT FROM POA REPORTING"
)

# Present-on-admission labels mapped to the CMS POA indicator codes: Y, N,
# U (documentation insufficient), W (clinically undetermined), E (exempt from
# POA reporting; CMS writes it as "1" or blank). "*Not Applicable" and
# "*Unspecified" carry no CMS code and load as NULL. Source: spike Task 8
# second run (2026-12-18) and the CMS POA indicator reporting guidelines.
PE_POA_CODES <- c(
  "YES" = "Y", "Y" = "Y", "NO" = "N", "N" = "N", "UNKNOWN" = "U", "U" = "U",
  "CLINICALLY UNDETERMINED" = "W", "W" = "W",
  "EXEMPT FROM POA REPORTING" = "E", "1" = "E"
)

# POA codes that count as present on admission: Y (yes), W (clinically
# undetermined) and E (exempt from POA reporting). N (no) and U
# (documentation insufficient) do not. Source: design spec 4.1 (Steve,
# 2026-12-19); ICD-10-CM Official Guidelines for Coding and Reporting,
# Appendix I (POA reporting guidelines).
PE_POA_PRESENT <- c("Y", "W", "E")
PE_POA_NOT_PRESENT <- c("N", "U")

# For the qualifying diagnosis and exclusions (not comorbidities), only POA =
# N counts as not present: Y, W, E, U and blank all qualify. "Blank" means no
# POA was recorded for the code on that admission; a row without POA does not
# override another row's N. Principal-only in pathway B also needs the
# principal code not to be POA = N; pathway A's principal rule ignores POA.
# Comorbidity scores keep PE_POA_PRESENT (the published AHRQ/Quan rules).
# Source: Steve, 2026-12-21 (terminology thread).
PE_POA_ELIG_NO <- "N"

# Discharge dispositions that mean in-hospital death, compared after trim +
# upper case. Source: Steve's real Fresno export, fresno_checks check 13
# (2026-12-19): "Deceased/Expired". "Expired" (synthetic export) and
# "Deceased" (design spec 4) are kept for other exports.
PE_DEATH_DISPOSITIONS <- c("DECEASED/EXPIRED", "EXPIRED", "DECEASED")
# Dispositions that mean "not recorded": in-hospital death is unknown (NULL),
# not "no". Source: same check 13 ("*Unspecified").
PE_DISPOSITION_UNKNOWN <- c("*UNSPECIFIED", "UNSPECIFIED")

# A CSV belongs to the dictionary table whose columns cover at least this
# share of the file's header (dev spec 4.1 step 2).
PE_MIN_HEADER_MATCH <- 0.8

# Bump whenever the std_* layout or load rules change: a cached pedb.duckdb
# built under another version is rebuilt on open (dev spec 4.1 step 6).
PE_SCHEMA_VERSION <- 10L # 10: rows repeated across split files counted once (2026-12-22)

# PatientExploreR exports at most this many records per file (Steve, PEDB
# export screen, 2026-12-22). A file with exactly this many rows was probably
# cut off, so the load screen and fresno_checks.R warn about it.
PE_EXPORT_ROW_CAP <- 1e6

# The mapping of admission type labels to elective and non-elective (plan M6).
PE_ADMISSION_TYPE_SET <- "admission_type_v1"
# Above this share of admissions with no usable admission type, the
# non-elective filter draws a warning: those stays are kept. Same cut as the
# warning for unrecorded outcomes.
PE_MAX_UNKNOWN_TYPE_SHARE <- 0.05

# Study defaults (dev spec 4.4/4.5). Not used by the spike yet.
PE_LOOKBACK_DAYS <- 365L
PE_GRACE_DAYS <- 2L
PE_NEW_USER_DAYS <- 365L
PE_MIN_EVENTS <- 10L
PE_MIN_EXPOSED <- 50L
# Pathway B treatment model: a category of a covariate with fewer than this
# many patients in either the intervention or the comparison group is
# combined into PE_SMALL_GROUP_LABEL before the propensity score is fitted,
# so one small group can't be all treated or all untreated (Steve chose this
# default, 2026-12-21, after rare race groups blocked the CAP study). Table 1
# keeps the original categories. Ordered covariates (library `ordered: true`)
# are never combined.
PE_MIN_LEVEL_PER_ARM <- 10L
PE_SMALL_GROUP_LABEL <- "Other (small groups combined)"
PE_MIN_EPV <- 10
PE_MAX_SMD <- 0.10
PE_MAX_STAB_WEIGHT <- 10
# Pathway B (plan M5): the grace slider's upper end, and the share of each
# arm's n the effective sample size after weighting should keep (a soft
# flag below it; Austin & Stuart 2015, Stat Med 34:3661, on checking IPTW).
PE_GRACE_MAX <- 30L

# A propensity score this close to 0 or 1 means a patient was certain to get
# (or not get) the treatment: a positivity violation, a hard fail on overlap.
# Source: M5 final review (2026-12-21); Hernan & Robins, Causal Inference:
# What If (2020), section 3.3 (positivity).
PE_PS_EPS <- 1e-6
PE_ESS_MIN_SHARE <- 0.5
PE_SMALL_CELL_MAX <- 10L

# Hospital Frailty Risk Score group cut points: low < 5, intermediate 5-15,
# high > 15. Source: Gilbert T et al. Lancet 2018;391:1775-82.
PE_HFRS_CUTS <- c(5, 15)

# Covariates pre-checked on a new study (plan M4 task 5, Claude's
# call pending Steve's review 2026-12-20): demographics, insurance as the
# socioeconomic proxy (design spec 6, tier 3), and a comorbidity burden count.
PE_SUGGESTED_COVARIATES <- c("age", "sex", "race", "ethnicity", "insurance", "elix_count")

# Medication order fields a medication code set may match on (M5b plan, call 4;
# names from the PEDB MEDICATION_ORDERS columns medication_pharmaceutical_class,
# medication_generic_name and medication_route, read by strategy_med.sql).
PE_MED_FIELDS <- c("pharm_class", "generic_name", "route")

# ICU units in PEDB DEPARTMENTS, matched on upper-case department_name. Real
# Fresno names put the unit type in the name ("4N ICU CRMC", "10W NEURO ICU
# CRMC", "1 ICU CCMC"); department_specialty is "Inpatient Unit" for wards and
# ICUs alike, so it can't be used (real-export check, 2026-12-21). Steve chose
# ICU only (2026-12-21): CVU, step-down and CPCU units do not count. A
# spelled-out pediatric ICU ("4N PEDIATRIC ICU CRMC", seen in the real export)
# counts as ICU; the abbreviations NICU and PICU are not matched, which only
# matters for a cohort of children.
PE_ICU_UNIT_REGEX <- "\\b(M|S|CV|T|B|NEURO|NS)?ICU\\b|\\bCCU\\b|INTENSIVE CARE|CRITICAL CARE"
# department_type of the unit a stay was admitted to. Each real admission has
# exactly one "Admit" row; later units appear as untimed "Procedure" rows
# and the last as "Discharge" (real-export check, 2026-12-21).
PE_DEPT_ADMIT_TYPE <- "ADMIT"

# Width of the flow diagram in inches: a US Letter page (8.5 in) less 1-inch
# margins, the Word export's body width (officer default page).
PE_FLOW_WIDTH_IN <- 6.5

# Discharge dispositions that end follow-up at discharge for a time zero at
# discharge (plan M7, call 3): hospice. Matched as a regular expression on the
# upper-cased disposition; a placeholder until check 25 shows the Fresno
# spelling (check 13 showed death is "Deceased/Expired").
PE_HOSPICE_DISPOSITION_REGEX <- "HOSPICE"

# Custom medication sets (plan M8): stand-in for a blank route.
PE_NO_ROUTE <- "(NO ROUTE RECORDED)"

# How far back a download reaches (plan M8, task 4b). A table starts at the
# 1st percentile of its dates, so a few stray early rows don't count as
# history. Medication history also needs clinic orders: a download limited to
# hospital encounters holds none, and "not on the drug" would only mean "not
# downloaded". Real right heart failure export, 2026-12-22: 305 of 347
# patients had a clinic order in a full export; a hospital-only export held
# 18 clinic encounters in total. The cut-off sits between the two.
PE_REACH_QUANTILE <- 0.01
PE_MIN_CLINIC_SHARE <- 0.20
# Warn when medication history is not covered for more than this share of the
# cohort (M8 design, section 6, rule 9).
PE_MAX_UNKNOWN_HISTORY <- 0.20
# Share of the cohort (with any order) that must have an order from before the
# look-back, or the download is treated as cut to a window around admission
# (M8 final review). Low on purpose: patients new to the health system have no
# earlier orders either.
PE_MIN_HISTORY_SHARE <- 0.20
# Percentage points by which the share of too-early first orders may differ
# between the groups before the app warns (same 5% as missing outcomes).
PE_MAX_EARLY_GAP <- 5
# Routes that act where they are put on: unticked at first in the medication
# picker (M8 design 5.2), since a steroid cream isn't systemic treatment.
PE_LOCAL_ROUTE_REGEX <- "TOPICAL|OPHTH|EYE|OTIC|EAR|NASAL|NOSTRIL|INHAL|NEBULI|VAGINAL|MOUTH.THROAT|SWISH|SKIN|DENTAL|IRRIGATION"
# What a covariate's missing lab result is called in Table 1 (M8 design,
# section 6, rule 4: "not measured" is its own category).
PE_NOT_MEASURED <- "Not measured"
# Warn when more than this share of a group has no lab outcome, or when the
# groups differ by more than this many percentage points (plan M8 task 11).
PE_MAX_UNMEASURED <- 0.20
PE_MAX_UNMEASURED_GAP <- 10
# Acute kidney injury, the creatinine part of KDIGO 2012: a rise of 0.3 mg/dL
# within 48 hours, or 1.5 times baseline within 7 days (Kidney Int Suppl
# 2012;2:1-138; PMC4089595).
PE_AKI_RISE <- 0.3
PE_AKI_RATIO <- 1.5
PE_AKI_DAYS <- 7L

# Comparing durations (plan M8 part 3, design section 7).
# A gap of up to this many days without an order doesn't end a course.
PE_COURSE_GAP <- 1L
# Share of patients whose last day of treatment in hospital must be known, or
# the comparison isn't run (design section 11, item 11).
PE_MIN_KNOWN_COURSE <- 0.80
# Share of matching discharge prescriptions that need a usable stop date, or
# only hospital days are counted (design section 7, fallback).
PE_MIN_RX_STOP_SHARE <- 0.80
# Under that fallback, the most who may go home still on the drug.
PE_MAX_HOME_ON_DRUG <- 0.50
# A discharge prescription longer than this may be long-term treatment, so
# its length counts as unknown (design section 11, item 12).
PE_MAX_DISCHARGE_RX_DAYS <- 30L
# Discharge dispositions that mean the patient went home, where a course with
# no prescription has ended. Everywhere else it may have gone on unseen, so an
# unrecognized label counts as unknown, not as stopped. Placeholders until a
# real export's labels are checked (check 13, check 25).
PE_HOME_DISPOSITION_REGEX <- "HOME|SELF[- ]?CARE|AGAINST MEDICAL|\\bAMA\\b"
PE_NOT_HOME_DISPOSITION_REGEX <- "HOSPICE|BOARD|SHELTER|HOMELESS|GROUP|NURSING|FACILITY|HOSPITAL|REHAB"
# The course-length preview groups anything this long or longer.
PE_COURSE_PREVIEW_DAYS <- 15L
# Weights are cut off at these percentiles (Cole and Hernan, Am J Epidemiol
# 2008;168:656-64), and intervals come from this many resamples with this seed.
PE_CCW_TRUNCATE <- c(0.01, 0.99)
PE_CCW_REPS <- 500L
# The second analyses use fewer, so a run takes minutes rather than an hour.
PE_CCW_REPS_SENS <- 200L
PE_CCW_SEED <- 20261222L
