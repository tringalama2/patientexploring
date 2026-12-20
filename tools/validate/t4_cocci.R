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
s$covariates <- list("age", "race", "ethnicity", "charlson_score", "elix_count")
b <- build_analytic(con, s, lib_load(), codesets = list(cocci_b38 = data.frame(code = "B38", match = "prefix")))
app <- b$data[b$data$t0 <= as.Date("2024-05-31"), ]

# --- the cocci admitted subset ---------------------------------------------
cm <- utils::read.csv(path.expand(master), stringsAsFactors = FALSE)
cm$inpatient_at_index <- as.logical(cm$inpatient_at_index)
cocci <- cm[cm$inpatient_at_index %in% TRUE, ]

both <- intersect(app$patient_id, cocci$patient_id)
a <- app[app$patient_id %in% both, ]
k <- cocci[match(a$patient_id, cocci$patient_id), ]

out <- rbind(
  row("Patients in cohort", small(nrow(app)), small(nrow(cocci)), "app: first B38 POA admission; cocci: inpatient at index"),
  row("Patients in both", small(length(both)), small(length(both))),
  row("Only in this cohort", small(nrow(app) - length(both)), small(nrow(cocci) - length(both))),
  row("Same index admission (of both)", share(sum(a$unit_id == k$index_encounter_id, na.rm = TRUE), nrow(a)), ""),
  row("Median age (both)", sprintf("%.0f", stats::median(a$age)), sprintf("%.0f", stats::median(as.numeric(k$age_at_index), na.rm = TRUE))),
  row("Female (both)", share(sum(a$sex == "Female", na.rm = TRUE), nrow(a)),
    share(sum(tolower(k$sex) == "female", na.rm = TRUE), nrow(k))),
  row("In-hospital death (both)", small(sum(a$inhospital_death, na.rm = TRUE)), small(sum(as.logical(k$inhosp_death), na.rm = TRUE))),
  row("Mean Charlson (both)", sprintf("%.2f", mean(a$charlson_score)), sprintf("%.2f", mean(as.numeric(k$cci_score), na.rm = TRUE)),
    "app: Quan 2005, POA + 365-day lookback; cocci: its own CCI window"),
  row("Charlson within 1 point (both)", share(sum(abs(a$charlson_score - as.numeric(k$cci_score)) <= 1, na.rm = TRUE), nrow(a)), ""),
  row("Mean Elixhauser count (app only)", sprintf("%.2f", mean(app$elix_count)), "", "AHRQ Refined v2025.1")
)
cat("\nT4: app cohort vs cocci admitted subset (aggregates only)\n\n")
print(out, row.names = FALSE, right = FALSE)
cat("\nFlow (app):\n")
f <- b$flow
print(data.frame(Step = f$step, Admissions = small(f$n_units), Patients = small(f$n_patients)), row.names = FALSE, right = FALSE)
cat("\nNote: the app flow counts admissions through 2025-05-31; the table above keeps admissions through 2024-05-31.\n")
