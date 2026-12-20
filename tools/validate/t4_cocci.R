# Test case T4 (design spec 8): compare the app's cohort with the cocci
# study (tringalama2/cocci-cohort, master_cohort.csv). Run on Steve's machine
# only.
#
# The cocci cohort starts at the first B38 diagnosis, often outpatient; the
# app's v1 starts at an admission. Steve chose (2026-12-20) to compare the
# admitted subset: cocci patients whose index encounter was an inpatient
# admission (inpatient_at_index) against the app's cohort of first B38-coded,
# present-on-admission inpatient admissions, adults, admitted 2020-06-01 to
# 2024-05-31 (the cocci enrollment window).
#
# Prints AGGREGATES ONLY: counts, shares, medians. No IDs or dates. Counts
# 1 to 10 show as "<11". Nothing is written anywhere.
#
# Usage (from the repo root), with these in your user-level ~/.Renviron:
#   PE_REAL_DATA=~/PEDB/<the cocci export folder>
#   COCCI_MASTER=~/www/cocci-cohort/data/analytic/master_cohort.csv
# then:  Rscript tools/validate/t4_cocci.R

suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))

real <- Sys.getenv("PE_REAL_DATA"); master <- Sys.getenv("COCCI_MASTER")
if (!nzchar(real) || !nzchar(master)) stop("Set PE_REAL_DATA and COCCI_MASTER in ~/.Renviron first.", call. = FALSE)

small <- function(n) ifelse(!is.na(n) & n >= 1 & n <= 10, "<11", format(n, big.mark = ",", trim = TRUE))
share <- function(k, n) if (n > 0 && !(k >= 1 && k <= 10)) sprintf("%.1f%%", 100 * k / n) else ""
row <- function(what, app, cocci, note = "") data.frame(Measure = what, App = app, Cocci = cocci, Note = note)

# --- the app's cohort ------------------------------------------------------
con <- pe_build_db(path.expand(real))
s <- study_new()
s$title <- "T4 cocci comparison"
s$eligibility$index_codeset <- "cocci_b38"
s$eligibility$age_min <- 18L
s$exposure$variable <- "sex"
s$outcome$variable <- "inhospital_death"
# cocci's cci_score uses Quan 2011 weights, so compare with the same weights
s$covariates <- list("age", "race", "ethnicity", "charlson_score_quan2011", "elix_count")
b <- build_analytic(con, s, lib_load(), codesets = list(cocci_b38 = data.frame(code = "B38", match = "prefix")))
app <- b$data[b$data$t0 <= as.Date("2024-05-31"), ]

# --- the cocci admitted subset ---------------------------------------------
cm <- utils::read.csv(path.expand(master), stringsAsFactors = FALSE,
  colClasses = c(patient_id = "character", index_encounter_id = "character"))
cm$inpatient_at_index <- as.logical(cm$inpatient_at_index)
cocci <- cm[cm$inpatient_at_index %in% TRUE, ]

both <- intersect(app$patient_id, cocci$patient_id)
a <- app[app$patient_id %in% both, ]
k <- cocci[match(a$patient_id, cocci$patient_id), ]

# Any of the five counts below that is 1 to 10 could be worked out from the
# others, so if one is small all of them are hidden.
cnt <- c(nrow(app), nrow(cocci), length(both), nrow(app) - length(both), nrow(cocci) - length(both))
if (any(cnt >= 1 & cnt <= 10)) cnt_txt <- rep("<11 (hidden)", 5) else cnt_txt <- small(cnt)
few <- length(both) < 11 # summaries of fewer than 11 patients are not shown
sm <- function(x) if (few) "<11 patients" else x
k$cci_score <- as.numeric(k$cci_score)
out <- rbind(
  row("Patients in cohort", cnt_txt[1], cnt_txt[2], "app: first B38 POA admission; cocci: inpatient at index"),
  row("Patients in both", cnt_txt[3], cnt_txt[3]),
  row("Only in this cohort", cnt_txt[4], cnt_txt[5]),
  row("Same index admission (of both)", sm(share(sum(a$unit_id == k$index_encounter_id, na.rm = TRUE), nrow(a))), ""),
  row("Median age (both)", sm(sprintf("%.0f", stats::median(a$age))), sm(sprintf("%.0f", stats::median(as.numeric(k$age_at_index), na.rm = TRUE)))),
  row("Female (both)", sm(share(sum(a$sex == "Female", na.rm = TRUE), nrow(a))),
    sm(share(sum(tolower(k$sex) == "female", na.rm = TRUE), nrow(k)))),
  row("In-hospital death (both)", sm(small(sum(a$inhospital_death, na.rm = TRUE))), sm(small(sum(as.logical(k$inhosp_death), na.rm = TRUE)))),
  row("Mean Charlson, Quan 2011 weights (both)", sm(sprintf("%.2f", mean(a$charlson_score_quan2011))), sm(sprintf("%.2f", mean(k$cci_score, na.rm = TRUE))),
    "app: Quan 2005 codes, POA + 365-day lookback; cocci: its own CCI window"),
  row("Charlson within 1 point (both)", sm(share(sum(abs(a$charlson_score_quan2011 - k$cci_score) <= 1, na.rm = TRUE), nrow(a))), ""),
  row("Mean Elixhauser count (app only)", if (nrow(app) < 11) "<11 patients" else sprintf("%.2f", mean(app$elix_count)), "", "AHRQ Refined v2025.1")
)
cat("\nT4: app cohort vs cocci admitted subset (aggregates only)\n\n")
print(out, row.names = FALSE, right = FALSE)
cat("\nFlow (app):\n")
f <- b$flow
print(data.frame(Step = f$step, Admissions = small(f$n_units), Patients = small(f$n_patients)), row.names = FALSE, right = FALSE)
cat("\nNote: the app flow counts admissions through 2025-05-31; the table above keeps admissions through 2024-05-31.\n")
