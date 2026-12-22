# Outputs of a duration comparison (plan M8 task 15): the protocol table, who
# followed each duration and who didn't, the reading of the risks, and the
# numbered results. The effect and sensitivity tables are the ones every
# target trial analysis uses (R/out_tte.R).

# Words for a duration comparison: labels already say "in hospital" when only
# hospital days were counted.
.duration_words <- function(study) {
  d <- study$strategies$duration
  l <- .duration_labels(study)
  list(short = l[["short"]], long = l[["long"]], treat = .lc_first(.strategy_label(study)), hospital = isTRUE(d$hospital_only),
    gap = as.integer(d$gap), rx_days = as.integer(d$rx_days), grace = .n_days(study$strategies$grace_days))
}
PE_CCW_CITE <- "Hern\u00e1n, BMJ 2018;360:k182, doi:10.1136/bmj.k182; Maringe et al., Int J Epidemiol 2020;49:1719-1729, doi:10.1093/ije/dyaa057"

# What the export can't show about how long treatment lasted.
.duration_unknown_words <- function(w) {
  if (w$hospital) return(sprintf(paste("Only days in hospital were counted, because fewer than %d%% of the discharge prescriptions for the treatment",
    "had an end date within %d days. Patients who went home on a prescription for it, or to another facility while on it,",
    "were followed on it only up to discharge."), as.integer(100 * PE_MIN_RX_STOP_SHARE), w$rx_days))
  sprintf(paste("A discharge prescription continued the course to its end date. When it had no end date or ran longer than %d days, or when a patient",
    "on treatment went to another facility without one, the course was unknown from discharge on."), w$rx_days)
}

.protocol_duration <- function(study, idx, ov, covs, rule, nu) {
  e <- study$eligibility
  w <- .duration_words(study)
  h <- timing_horizon(ov)
  data.frame(
    Component = c("Eligibility criteria", "Treatment strategies", "Assignment procedures", "Follow-up period",
      "Outcome", "Causal contrast", "Analysis plan"),
    `Target trial` = c(
      sprintf("Adults %s with %s, aged %d%s, who start %s within %s of admission and had none in the previous %d days.", .admitted(e), tolower(idx),
        as.integer(e$age_min %||% 0L), if (is.null(e$age_max)) " or older" else sprintf(" to %d", as.integer(e$age_max)), w$treat, w$grace, nu),
      sprintf("1. %s for %s. 2. %s for %s. Stopping because of death is not a departure from either.", .uc_first(w$treat), w$short, .uc_first(w$treat), w$long),
      "Random assignment to a duration on the day treatment starts; patients and clinicians know the assignment.",
      sprintf("From the day treatment starts (time zero) until the outcome or %d days.", h),
      ov$label,
      "Per-protocol effect: the risk if everyone had followed the assigned duration.",
      "Risk with each duration, risk difference and risk ratio, among patients who follow their assigned duration, adjusted for why others don't."
    ),
    Emulation = c(
      sprintf("Each patient's first admission in the study window with a code %s, from the PEDB export; new users only (no %s order running in the %d days before admission).",
        rule, w$treat, nu),
      paste(sprintf("Same, from medication orders (orders, not administrations). Orders for any drug in the set form one course, which up to %s without an order don't end.",
        .n_days(w$gap)), .duration_unknown_words(w)),
      sprintf("Each patient is copied into both groups, since on the first day their course fits both. Assumed random given %s (no unmeasured confounding).",
        if (length(covs)) paste(.fmt_list(covs), "measured at admission") else "no measured characteristics"),
      "Same. Eligibility, assignment and the start of follow-up are aligned on the day treatment starts.",
      "Same, from the health record; deaths outside the health system may be missed.",
      "Same, emulated by the observational analogue of the per-protocol effect.",
      sprintf(paste("Clone, censor and weight (%s): a copy is dropped on the day its patient departs from that group's duration or can no longer be followed on treatment,",
        "and the copies left are weighted by the inverse probability of staying in. Confidence intervals come from resampling patients."), PE_CCW_CITE)
    ),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

#' Who followed each duration, for export
#'
#' The three counts in a row add up to every patient, so when exactly one of
#' them is 1 to 10 the larger of the others is hidden too, and so is
#' "Followed" when all but 1 to 10 patients did.
#' @param effect `pe_results$effect` of a duration comparison
#' @param exact_counts TRUE to skip suppression
#' @param full Table 1's counts (`n_by_group`), or NULL
#' @return a data.frame
#' @keywords internal
out_followed <- function(effect, exact_counts = FALSE, full = NULL) {
  cn <- effect$censored
  m <- cbind(cn$departed, cn$unknown, effect$arms$n)
  txt <- matrix(.fmt_n(m, exact_counts), nrow(m))
  copies <- .fmt_n(cn$copies, exact_counts)
  if (!exact_counts) for (i in seq_len(nrow(m))) {
    small <- .sup_small(m[i, ], PE_SMALL_CELL_MAX)
    near <- .sup_small(c(cn$copies[i], if (!is.null(full)) full[["Overall"]]) - m[i, 3], PE_SMALL_CELL_MAX)
    if (any(near) && !small[3]) txt[i, 3] <- PE_SECONDARY_MARK
    if (.near_all(cn$copies[i], full)) copies[i] <- PE_SECONDARY_MARK
    if (sum(small) == 1L) txt[i, which.max(ifelse(small, -1, m[i, ]))] <- PE_SECONDARY_MARK
  }
  data.frame(Group = cn$arm, `All patients` = copies, `Had a different length of treatment` = txt[, 1],
    `Length of treatment not known` = txt[, 2], `Followed this duration` = txt[, 3], check.names = FALSE)
}

# Which death counts an export must hide because another one gives 1 to 10
# deaths away by subtraction: `arm`, those of each group (from Table 1's
# total); `either`, those of the sensitivity table, which counts deaths in
# patients who followed either duration.
.events_hidden <- function(arm, either, all) {
  small <- function(x) .sup_small(x, PE_SMALL_CELL_MAX)
  list(arm = small(all - arm), either = any(small(c(all - either, outer(either, arm, `-`), sum(arm) - either)), na.rm = TRUE))
}

# The sensitivity table of either kind of target trial study.
.out_sens <- function(results, exact_counts = FALSE, full = NULL) {
  if (!.is_duration(results$study)) return(out_sensitivity_tte(results$sensitivity, exact_counts, full))
  out <- out_sensitivity_tte(results$sensitivity, exact_counts, full, duration = TRUE)
  if (.duration_words(results$used_study)$hospital) names(out) <- sub("(shorter|longer) course", "\\1 course in hospital", names(out))
  e <- results$effect
  if (!exact_counts && .events_hidden(e$arms$events, results$sensitivity$events, e$deaths)$either) out$Events <- PE_SECONDARY_MARK
  out
}

# TRUE when an export must hold back the risks (a count of 1 to 10 behind them).
.effect_small <- function(effect) {
  a <- effect$arms
  any(.sup_small(c(a$events, a$n - a$events), PE_SMALL_CELL_MAX))
}

# The figures an export may hold.
.export_plots <- function(results, exact_counts) {
  p <- results$plots %||% list()
  if (!exact_counts && !is.null(p$risk_curve) && .effect_small(results$effect)) p$risk_curve <- NULL
  p
}

# How to read the risks, as out_effect_text() does for treatments.
.duration_effect_notes <- function(results, lib, exact_counts) {
  study <- results$used_study
  w <- .duration_words(study)
  e <- results$effect
  outcome <- .text_label(lib[[study$outcome$variable]]$label)
  covs <- setdiff(as.character(unlist(study$covariates)), study$outcome$variable)
  c(sprintf("Patients and Events are the raw counts: patients whose course fits the group, and how many of them had %s. A patient who died early on treatment fits both.", outcome),
    sprintf("Weighted estimate: the risk expected if everyone had been treated for that long. Patients who left a group are made up for by giving more weight to similar patients who stayed, alike on %s.",
      if (length(covs)) .fmt_list(vapply(covs, function(v) .text_label(lib[[v]]$label), "")) else "no covariates"),
    if (!is.null(e$risks) && (exact_counts || !.effect_small(e))) {
      rd <- 100 * e$rd$estimate
      sprintf("Risk difference: %.1f %s patients with %s per 100 treated for %s instead of %s (95%% CI %+.1f to %+.1f percentage points).%s",
        abs(rd), if (rd < 0) "fewer" else "more", outcome, w$long, w$short, 100 * e$rd$lo, 100 * e$rd$hi,
        if (isTRUE(e$rd$lo <= 0 && e$rd$hi >= 0)) " The interval includes 0, so no difference is still plausible." else " The interval does not include 0.")
    } else sprintf("Risk difference: how many more (+) or fewer (\u2212) patients per 100 have the outcome when treated for %s instead of %s.", w$long, w$short),
    help_text("results.duration_limit"),
    "CI, confidence interval.")
}

# The numbered results (see out_result_items()).
.duration_items <- function(results, lib, exact_counts, item, flow, smd_note, hidden, defs) {
  study <- results$used_study
  w <- .duration_words(study)
  tc <- tools::toTitleCase
  outc <- tc(.text_label(lib[[study$outcome$variable]]$label))
  where <- if (w$hospital) " in Hospital" else ""
  flow$notes <- c(paste("Boxes on the left give the admissions and patients remaining after each eligibility step; boxes on the right",
    "give the admissions excluded at that step and why. Every analysed patient is counted in both groups at the start."), hidden)
  q <- results$course_days
  c(list(
    flow,
    item("table1", "Table 1", "Baseline Characteristics of Patients Who Started Treatment",
      c("Values are No. (%) for categories and median [IQR] for numbers. Groups aren't shown, because every patient starts in both.", hidden), short = "Table 1: Baseline"),
    item("risk_curve", "Figure 2", sprintf("Weighted Risk of %s by Days of Treatment%s", outc, where),
      "The curves start together and part on the first day a patient can leave one of the groups.", short = "Figure 2: Risk by day"),
    item("effect", "Table 2", sprintf("Risk of %s by Days of Treatment%s", outc, where), .duration_effect_notes(results, lib, exact_counts), short = "Table 2: Outcomes"),
    item("followed", "Table 3", sprintf("Patients Who Followed Each Duration of Treatment%s", where),
      c(help_text("results.followed"), if (!is.na(q[1])) sprintf("Known days of treatment%s: median %s [IQR %s to %s].", if (w$hospital) " in hospital" else "",
        format(q[1]), format(q[2]), format(q[3])), hidden), short = "Table 3: Who followed"),
    item("sensitivity", "Table 4", sprintf("Sensitivity Analyses%s", if (w$hospital) ", Days of Treatment in Hospital" else ""), c(help_text("results.duration_sens"),
      if (any(startsWith(results$sensitivity$description, "Only patients with medication history"))) help_text("results.washout_known"), hidden), short = "Table 4: Sensitivity"),
    item("protocol", "eTable 1", "Protocol of the Target Trial and Its Emulation", supplement = TRUE),
    item("weights", "eFigure 1", "Distribution of the Weights by Group",
      sprintf("Weights at the end of the period in which patients can leave a group, for those still in. Weights far above %d mean that a few patients drive the result.",
        as.integer(PE_MAX_STAB_WEIGHT)), supplement = TRUE)
  ), defs(2L))
}

# Text for the methods paragraph (inst/text/methods/tte_duration.md).
.duration_methods <- function(study, results, set_ref) {
  w <- .duration_words(study)
  gaps <- setdiff(c(0L, 2L), w$gap)
  list(
    treat_text = w$treat, short_text = w$short, long_text = w$long, grace_text = w$grace, gap_text = .n_days(w$gap), treat_set = set_ref,
    unknown_text = .duration_unknown_words(w),
    trunc_text = "1st and 99th percentiles", reps_text = as.character(PE_CCW_REPS), sens_reps_text = as.character(PE_CCW_REPS_SENS), cite = PE_CCW_CITE,
    more_sens = paste0(paste(vapply(gaps, function(g) if (g) sprintf(", with a gap of up to %s allowed", .n_days(g)) else ", with no gap allowed within a course", ""), collapse = ""),
      if (PE_SENS_HOSPITAL %in% results$sensitivity$description) ", and counting hospital days only" else "")
  )
}
