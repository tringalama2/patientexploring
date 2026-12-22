# Test case T11 on real data (plan M8 task 16): can a Fresno export support a
# comparison of treatment durations? IV loop diuretic for 3 days or less vs. 5
# days or more in heart failure, death by day 30.
#
# Prints AGGREGATES ONLY: counts, with 1 to 10 shown as "<11" and any count
# that would give one away by subtraction shown as "hidden"; shares are
# rounded to 5%. No outcome by group. No IDs, dates or free text. Writes
# nothing but the app's own database beside the export.
#
# Usage (from the repo root), or run all the M8 checks with m8_checks.R:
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
# Heart failure, for these checks only: a list made in the study, as an
# investigator would, not a signed-off one. `index`: a shipped set instead.
T11_HF <- data.frame(code = c("I50", "I110", "I130", "I132"), match = c("prefix", "exact", "exact", "exact"))
t11_study <- function(index = NULL) {
  s <- study_new("tte")
  s$title <- "T11"
  if (is.null(index)) {
    s <- study_add_custom_codeset(s, "Heart failure", T11_HF)
    index <- attr(s, "new_id")
  }
  s$eligibility$index_codeset <- index
  s <- study_add_custom_medset(s, "IV loop diuretic", data.frame(
    field = c(rep("drug", length(T11_DRUGS)), rep("route", 3)),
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

# Counts of a set of patients split into parts: 1 to 10 as "<11", and one more
# part hidden when the total would give a lone small one away.
.t11_parts <- function(n) {
  small <- n >= 1 & n <= PE_SMALL_CELL_MAX
  out <- ifelse(small, "<11", format(n, big.mark = ",", trim = TRUE))
  if (sum(small) == 1L) {
    rest <- which(!small & n > 0)
    if (length(rest)) out[rest[which.min(n[rest])]] <- "hidden"
  }
  out
}
.t11_share <- function(x) if (!length(x) || is.na(mean(x))) "none" else sprintf("about %d%%", as.integer(5 * round(20 * mean(x))))

t11_tables <- function(con, study = t11_study()) {
  lib <- lib_load()
  b <- build_analytic(con, study, lib)
  d <- b$data
  if (nrow(d) <= PE_SMALL_CELL_MAX) return(list(patients = data.frame(Patients = "<11, nothing more is shown")))
  fallback <- !.rx_usable(d)
  used <- study
  if (fallback) {
    used$strategies$duration$hospital_only <- TRUE
    b <- build_analytic(con, used, lib)
    d <- b$data
  }
  x <- .duration_data(d, used, lib)
  counts <- ccw_counts(x$course, .duration_plans(used), timing_horizon(lib[[used$outcome$variable]]), used$strategies$duration$gap)
  feas <- rbind(b$checks, .duration_feas(x$data, counts, used, .duration_labels(used)))
  band <- cut(d$known_days, c(0, 1, 3, 4, 7, 14, Inf), c("1 day", "2 to 3 days", "4 days", "5 to 7 days", "8 to 14 days", "15 days or more"))
  cn <- counts$censored
  tab <- out_followed(list(censored = cn, arms = counts$arms), full = c(Overall = nrow(d)))
  show <- function(k) ifelse(tab[[k]] == PE_SECONDARY_MARK, "hidden", tab[[k]])
  list(
    # analysed patients are fewer when an outcome or covariate is missing
    patients = data.frame(Patients = if (.sup_small(nrow(d) - nrow(x$data), PE_SMALL_CELL_MAX)) "hidden" else format(nrow(d), big.mark = ",")),
    lengths = data.frame(Days = levels(band), Patients = .t11_parts(as.numeric(table(band)))),
    # deaths on treatment aren't separated: only what is known about length
    ended = data.frame(Course = c("Length known", "Length not known"), Patients = .t11_parts(c(sum(d$course_reason != "unknown"), sum(d$course_reason == "unknown")))),
    discharge = data.frame(Question = c("Went home on a prescription for it", "Those prescriptions with a usable end date", "Only hospital days counted"),
      Answer = c(.t11_share(d$home_on_drug), if (sum(d$n_rx) > PE_SMALL_CELL_MAX) sprintf("about %d%%", as.integer(5 * round(20 * sum(d$n_rx_ok) / sum(d$n_rx)))) else "too few to say",
        if (fallback) "yes" else "no")),
    followed = data.frame(Group = unname(.duration_labels(used)), Other_length = show("Had a different length of treatment"),
      Not_known = show("Length of treatment not known"), Followed = show("Followed this duration")),
    checks = as.data.frame(feas[c("check", "status", "message")])
  )
}

t11_print <- function(con, study = t11_study()) {
  r <- t11_tables(con, study)
  cat("\nT11. IV loop diuretic, 3 days or less vs. 5 days or more:\n")
  for (n in names(r)) {
    cat("\n==", n, "==\n")
    print(r[[n]], row.names = FALSE, right = FALSE)
  }
}

if (sys.nframe() == 0L) {
  real <- Sys.getenv("PE_REAL_DATA")
  if (!nzchar(real)) stop("Set PE_REAL_DATA to the export folder first.", call. = FALSE)
  t11_print(pe_build_db(path.expand(real)))
}
