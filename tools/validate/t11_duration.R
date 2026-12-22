# Test case T11 on real data (plan M8 task 16): can a Fresno export support a
# comparison of treatment durations? IV loop diuretic for 3 days or less vs. 5
# days or more in heart failure, death by day 30.
#
# Prints AGGREGATES ONLY: counts, with 1 to 10 shown as "<11" and any count
# that would give one away by subtraction shown as "hidden"; shares are
# rounded to 5%. No outcome by group. No IDs, dates or free text. Writes
# nothing.
#
# Usage (from the repo root):
#   R_ENVIRON_USER=/dev/null PE_REAL_DATA=~/Downloads/rhf Rscript tools/validate/t11_duration.R
#
# Questions answered:
#   lengths     known days of treatment, in bands
#   ended       how each course ended: stopped, died, or not known
#   discharge   share of discharge prescriptions with a usable end date, and
#               whether only hospital days can be counted
#   followed    patients whose course fits each group
#   checks      which of the app's checks pass

suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))

T11_DRUGS <- c("FUROSEMIDE", "BUMETANIDE", "TORSEMIDE")
t11_study <- function(index = "hf_v1") {
  s <- study_new("tte")
  s$title <- "T11"
  s$eligibility$index_codeset <- index
  s <- study_add_custom_medset(s, "IV loop diuretic", data.frame(
    field = c(rep("generic", length(T11_DRUGS)), rep("route", 3)),
    value = c(T11_DRUGS, "INTRAVENOUS", "INJECTION", "IV"),
    match = c(rep("prefix", length(T11_DRUGS)), rep("exact", 3))))
  s$strategies$treat <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  s$strategies$duration <- duration_defaults()
  s$time_zero$anchor <- "treatment_start"
  s$outcome$variable <- "death_30d"
  s$covariates <- list("age", "sex")
  s$describe <- list()
  s
}
