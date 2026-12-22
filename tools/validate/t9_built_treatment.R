# Test case T9 on real data (plan M8 task 7): a treatment built in the app
# from a medication class and its routes, instead of the signed-off set. The
# two versions should put the same patients in the same groups. The example is
# systemic corticosteroids, whose set is signed off.
#
# Prints AGGREGATES ONLY: counts, with 1 to 10 shown as "<11", and matched
# drug names ordered for at least 11 patients. No IDs, no dates. Writes
# nothing but the app's own database beside the export.
#
# Usage (from the repo root), or run all the M8 checks with m8_checks.R:
#   R_ENVIRON_USER=/dev/null PE_REAL_DATA=~/Downloads/rhf Rscript tools/validate/t9_built_treatment.R

suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))

# Heart failure, for these checks only: a list made in the study, as an
# investigator would, not a signed-off one. `index`: a shipped set instead.
T9_HF <- data.frame(code = c("I50", "I110", "I130", "I132"), match = c("prefix", "exact", "exact", "exact"))

# The study with the signed-off set, and the same study with a built one.
t9_studies <- function(index = NULL) {
  s <- study_new("tte")
  s$title <- "T9"
  if (is.null(index)) {
    s <- study_add_custom_codeset(s, "Heart failure", T9_HF)
    index <- attr(s, "new_id")
  }
  s$eligibility$index_codeset <- index
  s$strategies[c("treat", "grace_days", "new_user_days")] <- list("glucocorticoid_systemic_v1", 1L, 90L)
  s$outcome$variable <- "death_30d"
  s$covariates <- list("age")
  routes <- c("oral", "po", "intravenous", "iv", "intramuscular", "im", "per ng tube", "per g tube", "injection")
  b <- study_with_definition(s, list(role = "treat", title = "Built steroids", what = "med", rows = data.frame(
    field = c("pharm_class", rep("route", length(routes))), value = c("glucocorticoids", routes), match = "exact", include = TRUE)))
  attr(s, "new_id") <- attr(b, "new_id") <- NULL
  list(shipped = s, built = b)
}

# Group sizes of both versions and how many patients differ. When only a few
# differ, the built version's sizes are hidden: the two would show how many.
.t9_table <- function(a, b) {
  small <- function(n) ifelse(n >= 1 & n <= PE_SMALL_CELL_MAX, "<11", format(n, big.mark = ",", trim = TRUE))
  m <- merge(a[c("unit_id", "treated")], b[c("unit_id", "treated")], by = "unit_id", all = TRUE)
  n <- function(x) small(sum(x %in% TRUE))
  apart <- c(sum(is.na(m$treated.x) != is.na(m$treated.y)), sum(m$treated.x != m$treated.y, na.rm = TRUE))
  built <- if (any(apart >= 1 & apart <= PE_SMALL_CELL_MAX)) c("hidden", "hidden") else c(n(b$treated), n(!b$treated))
  data.frame(
    Measure = c("Steroids", "No steroids", "In only one of the two cohorts", "In both, but in different groups"),
    Signed_off = c(n(a$treated), n(!a$treated), "", ""), Built = c(built, "", ""),
    Differ = c("", "", small(apart)))
}

t9_compare <- function(con, index = NULL) {
  st <- t9_studies(index)
  tab <- .t9_table(build_analytic(con, st$shipped)$data, build_analytic(con, st$built)$data)
  set <- study_custom_codesets(st$built)[[st$built$strategies$treat]]
  list(table = tab, drugs = as.character(stats::na.omit(med_preview(con, set)$drugs$drug)))
}

t9_print <- function(con, index = NULL) {
  r <- t9_compare(con, index)
  cat("\nT9. A built treatment against the signed-off one:\n")
  print(r$table, row.names = FALSE)
  cat("\nDrugs the built one matched:", if (length(r$drugs)) paste(tolower(r$drugs), collapse = "; ") else "none with 11 patients or more", "\n")
}

if (sys.nframe() == 0L) {
  real <- Sys.getenv("PE_REAL_DATA")
  if (!nzchar(real)) stop("Set PE_REAL_DATA to the export folder first.", call. = FALSE)
  a <- commandArgs(trailingOnly = TRUE)
  t9_print(pe_build_db(path.expand(real)), if (length(a)) a[1])
}
