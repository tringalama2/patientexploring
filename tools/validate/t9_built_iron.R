# Test case T9a on real data (plan M8 task 7): the iron study (T6) with both
# treatments built in the app instead of the shipped sets. The two versions
# should put the same patients in the same groups.
#
# Prints AGGREGATES ONLY: counts, with 1 to 10 shown as "<11", and matched
# drug names ordered for at least 11 patients. No IDs, no dates. Writes
# nothing.
#
# Usage (from the repo root):
#   R_ENVIRON_USER=/dev/null PE_REAL_DATA=~/Downloads/rhf Rscript tools/validate/t9_built_iron.R

suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))

# The iron study with shipped sets, and the same study with built ones.
t9_studies <- function() {
  s <- study_new("tte")
  s$title <- "T9a"
  s$eligibility$index_codeset <- "hf_v1"
  s$time_zero$anchor <- "discharge_date"
  s$strategies[c("treat", "control", "new_user_days")] <- list("iron_iv_v1", "iron_oral_v1", 90L)
  s$outcome$variable <- "readmit_30d"
  s$covariates <- list("age")
  b <- s
  def <- function(role, title, drugs, routes) list(role = role, title = title, what = "med", rows = data.frame(
    field = c(rep("drug", length(drugs)), rep("route", length(routes))), value = c(drugs, routes),
    match = c(rep("prefix", length(drugs)), rep("exact", length(routes))), include = TRUE))
  b <- study_with_definition(b, def("treat", "Built IV iron",
    c("iron sucrose", "ferric carboxymaltose", "ferumoxytol", "ferric derisomaltose", "sodium ferric gluconate", "iron dextran"),
    c("intravenous", "iv", "injection")))
  b <- study_with_definition(b, def("control", "Built oral iron",
    c("ferrous sulfate", "ferrous gluconate", "ferrous fumarate", "polysaccharide iron", "iron bisglycinate", "carbonyl iron"),
    c("oral", "po", "per ng tube", "per g tube")))
  attr(b, "new_id") <- NULL
  list(shipped = s, built = b)
}

t9_compare <- function(con) {
  small <- function(n) ifelse(n >= 1 & n <= PE_SMALL_CELL_MAX, "<11", format(n, big.mark = ",", trim = TRUE))
  st <- t9_studies()
  a <- build_analytic(con, st$shipped)$data
  b <- build_analytic(con, st$built)$data
  m <- merge(a[c("unit_id", "treated")], b[c("unit_id", "treated")], by = "unit_id", all = TRUE)
  n <- function(x) small(sum(x %in% TRUE))
  tab <- data.frame(
    Measure = c("IV iron", "Oral iron", "In only one of the two cohorts", "In both, but in different groups"),
    Shipped = c(n(a$treated), n(!a$treated), "", ""), Built = c(n(b$treated), n(!b$treated), "", ""),
    Differ = c("", "", n(is.na(m$treated.x) != is.na(m$treated.y)), n(m$treated.x != m$treated.y)))
  sets <- study_custom_codesets(st$built)
  drugs <- lapply(sets, function(d) stats::na.omit(med_preview(con, d)$drugs$drug))
  list(table = tab, drugs = drugs)
}

if (sys.nframe() == 0L) {
  real <- Sys.getenv("PE_REAL_DATA")
  if (!nzchar(real)) stop("Set PE_REAL_DATA to the export folder first.", call. = FALSE)
  r <- t9_compare(pe_build_db(path.expand(real)))
  print(r$table, row.names = FALSE)
  cat("\nDrugs matched, built IV iron:  ", paste(tolower(r$drugs[[1]]), collapse = "; "),
    "\nDrugs matched, built oral iron:", paste(tolower(r$drugs[[2]]), collapse = "; "), "\n")
}
