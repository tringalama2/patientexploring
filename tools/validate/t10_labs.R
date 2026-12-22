# Test case T10 on real data (plan M8 task 12): how well lab definitions and
# cause-specific readmission work on a Fresno export.
#
# Prints AGGREGATES ONLY: counts, with 1 to 10 shown as "<11" and any count
# that would give one away by subtraction shown as "hidden". Lab names are
# listed only when at least 11 patients have a result. No IDs, dates or free
# text. Writes nothing but the app's own database beside the export.
#
# Usage (from the repo root), or run all the M8 checks with m8_checks.R:
#   R_ENVIRON_USER=/dev/null PE_REAL_DATA=~/Downloads/rhf Rscript tools/validate/t10_labs.R
#   # another cohort: add its code set, e.g. ... tools/validate/t10_labs.R cap_v1
#
# Questions answered:
#   labs      which ferritin, transferrin saturation and creatinine results
#             exist, under which code and unit (a lab with no code, or in a
#             unit other than the one used below, is missed)
#   patients  yes / no / not known for each definition, first admissions
#   coded     the same for patients who also carry the iron deficiency code
#             (E61.1): how far the lab definition and the code agree

suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))

T10_LABS <- list(ferritin = c("2276-4", "ng/mL"), tsat = c("2502-3", "%"), creatinine = c("2160-0", "mg/dL"))

# Iron deficiency as heart failure trials define it (AFFIRM-AHF, Ponikowski
# 2020): ferritin below 100 ng/mL, or 100 to 299 with a transferrin saturation
# below 20%.
# Heart failure, for these checks only: a list made in the study, as an
# investigator would, not a signed-off one. `index`: a shipped set instead.
T10_HF <- data.frame(code = c("I50", "I110", "I130", "I132"), match = c("prefix", "exact", "exact", "exact"))
t10_study <- function(index = NULL) {
  s <- study_new()
  s$title <- "T10"
  if (is.null(index)) {
    s <- study_add_custom_codeset(s, "Heart failure", T10_HF)
    index <- attr(s, "new_id")
  }
  s$eligibility$index_codeset <- index
  s$exposure$variable <- "sex"
  s$outcome$variable <- "inhospital_death"
  s$covariates <- list("age")
  keep <- function(s, ...) study_with_definition(s, list(role = "covariate", keep_only = TRUE, ...))
  lab <- function(s, title, l, rule, when = "baseline", ...) keep(s, title = title, what = "lab", when = when, rule = rule,
    rows = data.frame(field = c("loinc", "unit"), value = T10_LABS[[l]], label = c(title, "")), ...)
  s <- lab(s, "Ferritin below 100", "ferritin", list(type = "cutoff", op = "below", value = 100))
  s <- lab(s, "Ferritin 100 to 299", "ferritin", list(type = "cutoff", op = "between", value = 100, value2 = 299))
  s <- lab(s, "Saturation below 20", "tsat", list(type = "cutoff", op = "below", value = 20))
  s <- keep(s, title = "Ferritin 100 to 299 and low saturation", what = "combine", when = "all", parts = c("custom_var_2", "custom_var_3"))
  s <- keep(s, title = "Iron deficiency by labs", what = "combine", when = "any", parts = c("custom_var_1", "custom_var_4"))
  s <- lab(s, "Creatinine 1.5 times baseline within 7 days", "creatinine",
    list(type = "change", op = "rise", measure = "ratio", value = 1.5, stat = "highest"), "within", from_day = 1L, days = 7L)
  s <- keep(s, title = "Heart failure readmission within 30 days", what = "readmit", when = "after_discharge", days = 30L,
    rows = data.frame(code = "I50", match = "prefix"))
  s <- keep(s, title = "Iron deficiency code (E61.1)", what = "dx", when = "baseline", rows = data.frame(code = "E611", match = "exact"))
  s <- lab(s, "Creatinine up by 0.3 within 2 days", "creatinine",
    list(type = "change", op = "rise", measure = "amount", value = 0.3, stat = "highest"), "within", from_day = 1L, days = 2L)
  s <- keep(s, title = "Either creatinine rise", what = "combine", when = "any", parts = c("custom_var_6", "custom_var_9"))
  attr(s, "new_id") <- NULL
  s
}

# yes / no / not known, with small counts and the ones that give them away
# hidden. `all`: the same three counts in a group these patients are part of.
.t10_part <- function(x, all = NULL) {
  n <- c(yes = sum(x %in% TRUE), no = sum(x %in% FALSE), not_known = sum(is.na(x)))
  small <- function(v) v >= 1 & v <= PE_SMALL_CELL_MAX
  out <- ifelse(small(n), "<11", format(n, big.mark = ",", trim = TRUE))
  if (!is.null(all)) out[out != "<11" & small(all - n)] <- "hidden"
  if (sum(out == "<11") + sum(out == "hidden") == 1L) { # the total gives a lone hidden count away
    rest <- which(!out %in% c("<11", "hidden") & n > 0)
    if (length(rest)) out[rest[which.min(n[rest])]] <- "hidden"
  }
  list(shown = out, n = n)
}

# Definitions that sit inside another: every patient counted by the first is
# counted by the second, so two close counts would show the few in between.
T10_NESTED <- list(
  c("Ferritin below 100", "Iron deficiency by labs"),
  c("Heart failure readmission within 30 days", "Heart failure readmission, diagnosis in any position"),
  c("Creatinine 1.5 times baseline within 7 days", "Either creatinine rise"),
  c("Creatinine up by 0.3 within 2 days", "Either creatinine rise"))

# Hide the inner definition's row when any of its counts is 1 to 10 away from
# the outer one's.
.t10_nested <- function(p, pairs = T10_NESTED) {
  for (k in pairs) if (all(k %in% names(p))) {
    d <- abs(p[[k[1]]]$n - p[[k[2]]]$n)
    if (any(d >= 1 & d <= PE_SMALL_CELL_MAX)) p[[k[1]]]$shown[] <- "hidden"
  }
  p
}

t10_report <- function(con, index = NULL) {
  lib <- lib_load()
  s <- t10_study(index)
  get <- function(id, position = NULL) {
    x <- s
    # an outcome is looked at as the outcome, everything else as a covariate
    out <- "outcome" %in% lib_for_study(x, lib)[[id]]$roles && !"covariate" %in% lib_for_study(x, lib)[[id]]$roles
    if (out) x$outcome$variable <- id else x$covariates <- c(x$covariates, list(id))
    if (!is.null(position)) x <- .any_position(x)
    d <- build_analytic(con, x, lib)$data
    stats::setNames(d[[id]], d$unit_id)
  }
  ids <- c("custom_var_1", "custom_var_3", "custom_var_5", "custom_var_8", "custom_var_6", "custom_var_9", "custom_var_10", "custom_var_7")
  title <- function(id) lib_for_study(s, lib)[[id]]$label
  x <- lapply(ids, get)
  names(x) <- vapply(ids, title, "")
  x[["Heart failure readmission, diagnosis in any position"]] <- get("custom_var_7", "any")
  # Each definition keeps its own patients (a readmission needs a discharge
  # alive). Only those in every one are counted, so no two rows' totals differ.
  both <- Reduce(intersect, lapply(x, names))
  x <- lapply(x, function(v) unname(v[both]))
  p <- .t10_nested(lapply(x, .t10_part))
  coded <- x[["Iron deficiency code, E61.1"]] %in% TRUE
  with_code <- .t10_nested(lapply(x[1:3], function(v) .t10_part(v[coded], .t10_part(v)$n)))
  tab <- function(l) data.frame(definition = names(l), do.call(rbind, lapply(l, `[[`, "shown")), row.names = NULL)
  cat <- lab_catalog(con)
  labs <- cat[grepl("ferritin|transferrin|iron sat|tsat|creatinine", cat$label, ignore.case = TRUE) | cat$value %in% vapply(T10_LABS, `[`, "", 1L), ]
  used <- do.call(rbind, T10_LABS)
  labs$used <- ifelse(paste(labs$value, toupper(labs$unit)) %in% paste(used[, 1], toupper(used[, 2])), "yes", "")
  # patients in any unit, less those in the listed one, would show a rare unit
  labs$lab_patients <- NULL
  list(labs = as.data.frame(labs), patients = tab(p), coded = tab(with_code), raw = x)
}

t10_print <- function(con, index = NULL) {
  r <- t10_report(con, index)
  cat("\nT10. Labs in the export (patients):\n"); print(r$labs, row.names = FALSE)
  cat("\nFirst admissions that every definition below can be asked of:\n"); print(r$patients, row.names = FALSE)
  cat("\nAmong patients who also have the iron deficiency code (E61.1):\n"); print(r$coded, row.names = FALSE)
}

if (sys.nframe() == 0L) {
  real <- Sys.getenv("PE_REAL_DATA")
  if (!nzchar(real)) stop("Set PE_REAL_DATA to the export folder first.", call. = FALSE)
  a <- commandArgs(trailingOnly = TRUE)
  t10_print(pe_build_db(path.expand(real)), if (length(a)) a[1])
}
