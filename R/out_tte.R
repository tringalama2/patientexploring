# Pathway B outputs (design spec 7; dev spec 8; plan M5 task 3): the
# protocol table (target trial vs. emulation, after Fourati et al. 2026
# Table 4 and Hernan & Robins 2016), the effect table (absolute risks first,
# then RD and RR), the weighted Table 1, balance and the sensitivity table.
# All are plain text data frames, suppressed unless the resident turned
# that off, and shared by the Word file and the CSVs.

.pct <- function(x) ifelse(is.na(x), "", sprintf("%.1f%%", 100 * x))
.pct_ci <- function(e, lo, hi) ifelse(is.na(e), "", sprintf("%.1f%% (%.1f%% to %.1f%%)", 100 * e, 100 * lo, 100 * hi))
.pp_ci <- function(e, lo, hi) ifelse(is.na(e), "", sprintf("%+.1f (%+.1f to %+.1f)", 100 * e, 100 * lo, 100 * hi))

# "admitted", or without elective admissions (plan M6).
.admitted <- function(e) if (identical(e$admission_types, "nonelective")) "admitted non-electively" else "admitted"

# Definitions that decide who is in the study, in words: "with "Iron
# deficiency" and without "On dialysis"" (plan M8 part 2).
.elig_words <- function(study, lib) {
  q <- function(k) vapply(as.character(unlist(study$eligibility[[k]])), function(v) sprintf("\u201c%s\u201d", lib[[v]]$label %||% v), "")
  need <- q("require_vars"); out <- q("exclude_vars")
  paste(c(if (length(need)) paste("with", .fmt_list(need)), if (length(out)) paste("without", .fmt_list(out))), collapse = ", and ")
}

#' Protocol table: the target trial and how these data emulate it
#' @param study a pathway B `pe_study`
#' @param lib from [lib_load()]
#' @return a data.frame: Component, Target trial, Emulation
#' @keywords internal
out_protocol_table <- function(study, lib) {
  lib <- lib_for_study(study, lib)
  cs <- .codesets_for(study)
  e <- study$eligibility
  st <- study$strategies
  g <- as.integer(st$grace_days)
  nu <- as.integer(st$new_user_days)
  idx <- cs$title[cs$id == e$index_codeset]
  treat <- .strategy_label(study)
  ov <- lib[[study$outcome$variable]]
  covs <- vapply(as.character(unlist(study$covariates)), function(v) .text_label(lib[[v]]$label), "")
  rule <- if (identical(e$dx_position, "principal")) "as the principal diagnosis, not marked as arising during the stay (POA = N)" else
    "coded and not marked as arising during the stay (POA = N)"
  w <- .tte_words(study)
  extra <- function(tab) {
    if (!length(.elig_vars(study))) return(tab)
    tab[["Target trial"]][1] <- sprintf("%s Only patients %s.", tab[["Target trial"]][1], .elig_words(study, lib))
    tab$Emulation[1] <- paste(tab$Emulation[1], "Patients for whom these could not be worked out, such as a lab not measured, were not eligible.")
    tab
  }
  if (.is_duration(study)) return(extra(.protocol_duration(study, idx, ov, covs, rule, nu)))
  if (w$active || w$disch) return(extra(.protocol_m7(study, lib, w, idx, ov, covs, rule, nu)))
  extra(data.frame(
    Component = c("Eligibility criteria", "Treatment strategies", "Assignment procedures", "Follow-up period",
      "Outcome", "Causal contrast", "Analysis plan"),
    `Target trial` = c(
      sprintf("Adults %s with %s, aged %d%s, with no %s in the previous %d days.", .admitted(e), tolower(idx),
        as.integer(e$age_min %||% 0L), if (is.null(e$age_max)) " or older" else sprintf(" to %d", as.integer(e$age_max)), tolower(treat), nu),
      sprintf("1. %s within %s of admission. 2. No %s within %s.", treat, .n_days(g), tolower(treat), .n_days(g)),
      "Random assignment to a strategy at admission; patients and clinicians know the assignment.",
      sprintf("From admission (time zero) until the outcome or %s.", if (timing_horizon(ov) > 0) sprintf("%d days", timing_horizon(ov)) else "discharge"),
      ov$label,
      "Intention-to-treat effect: the average treatment effect in everyone eligible.",
      "Risk in the intervention and comparison groups, risk difference and risk ratio, by intention to treat."
    ),
    Emulation = c(
      sprintf("Each patient's first admission in the study window with a code %s, from the PEDB export; new users only (%s in the %d days before admission).",
        rule, sprintf("no %s order running", tolower(treat)), nu),
      sprintf("Same, from inpatient medication orders for the admission (orders, not administrations), by start date. An order starting after day %d counts as no treatment.", g),
      sprintf("Assumed random given %s (no unmeasured confounding), handled with inverse probability of treatment weights.",
        if (length(covs)) .fmt_list(covs) else "no measured characteristics"),
      sprintf("Same. Eligibility, assignment (within the %d-day grace period) and the start of follow-up are aligned at admission.", g),
      sprintf("Same, from the health record%s.", if (grepl("death", ov$id)) "; deaths outside the health system may be missed" else ""),
      "Same, emulated by the observational analogue of the intention-to-treat effect.",
      "Same, weighted by stabilized inverse probability of treatment weights from a logistic propensity score model, with robust confidence intervals."
    ),
    check.names = FALSE, stringsAsFactors = FALSE
  ))
}

# Protocol table for an active comparator and/or time zero at discharge
# (plan M7), e.g. T6: IV iron during the stay vs oral iron, from discharge.
.protocol_m7 <- function(study, lib, w, idx, ov, covs, rule, nu) {
  e <- study$eligibility
  also <- as.character(unlist(e$also_required))
  cs <- .codesets_for(study)
  also_txt <- if (length(also)) sprintf(" and %s", paste(tolower(vapply(also, function(id) .set_label(study, id), "")), collapse = " and ")) else ""
  h <- timing_horizon(ov)
  data.frame(
    Component = c("Eligibility criteria", "Treatment strategies", "Assignment procedures", "Follow-up period",
      "Outcome", "Causal contrast", "Analysis plan"),
    `Target trial` = c(
      sprintf("Adults %s with %s%s, aged %d%s, with no %s in the previous %d days%s.", .admitted(e), tolower(idx), also_txt,
        as.integer(e$age_min %||% 0L), if (is.null(e$age_max)) " or older" else sprintf(" to %d", as.integer(e$age_max)),
        if (w$active) sprintf("%s or %s", w$treat, w$control) else w$treat, nu,
        if (w$disch) ", alive at discharge and not discharged to hospice" else ""),
      sprintf("1. %s %s. 2. %s %s.", .uc_first(w$treat), w$when,
        if (w$active) .uc_first(w$control) else sprintf("No %s", w$treat), w$when),
      sprintf("Random assignment to a strategy at %s; patients and clinicians know the assignment.", w$tz),
      sprintf("From %s (time zero) until the outcome or %s.", w$tz, if (h > 0) sprintf("%d days", h) else "discharge"),
      ov$label,
      "Intention-to-treat effect: the average treatment effect in everyone eligible.",
      "Risk in the intervention and comparison groups, risk difference and risk ratio, by intention to treat."
    ),
    Emulation = c(
      sprintf("Each patient's first admission in the study window with a code %s, from the PEDB export; new users only (no order for %s running in the %d days before admission)%s.",
        rule, if (w$active) "either treatment" else w$treat, nu,
        if (w$active) "; patients who received neither treatment were not eligible" else ""),
      sprintf("Same, from medication orders for the admission (orders, not administrations)%s, by start date%s.%s",
        if (w$disch) ", including discharge prescriptions" else "", if (w$disch) " or order date during the stay" else "",
        if (w$active) sprintf(" Orders for both count as %s.", w$treat) else ""),
      sprintf("Assumed random given %s measured at admission (no unmeasured confounding), handled with inverse probability of treatment weights.",
        if (length(covs)) .fmt_list(covs) else "no measured characteristics"),
      if (w$disch) "Same. Eligibility and the start of follow-up are aligned at discharge, when the in-hospital treatment choice is complete." else
        sprintf("Same. Eligibility, assignment (within the %d-day grace period) and the start of follow-up are aligned at admission.", as.integer(study$strategies$grace_days)),
      sprintf("Same, from the health record%s.", if (grepl("death", ov$id)) "; deaths outside the health system may be missed" else
        if (grepl("readmit", ov$id)) "; readmissions to other hospitals are missed" else ""),
      "Same, emulated by the observational analogue of the intention-to-treat effect.",
      "Same, weighted by stabilized inverse probability of treatment weights from a logistic propensity score model, with robust confidence intervals."
    ),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

#' Effect table for export: risks by arm, then RD and RR
#' @param effect `pe_results$effect`
#' @param exact_counts TRUE to skip suppression
#' @return a data.frame
#' @keywords internal
out_effect <- function(effect, exact_counts = FALSE, full = NULL) {
  if (is.null(effect$risks)) return(data.frame(Note = effect$reason %||% "No effect was estimated."))
  a <- effect$arms
  small <- !exact_counts && any(.sup_small(c(a$events, a$n - a$events), PE_SMALL_CELL_MAX))
  dur <- !is.null(effect$censored) # a duration comparison (plan M8 part 3)
  note <- if (small) .small_effect_note(dur) else ""
  hide <- function(x) if (small) "" else x
  out <- rbind(
    data.frame(Measure = paste("Risk,", effect$risks$arm), Patients = ifelse(!exact_counts & !.sup_small(a$n, PE_SMALL_CELL_MAX) & .near_full(a$n, a$arm, full),
      PE_SECONDARY_MARK, .fmt_n(a$n, exact_counts)),
      Events = .fmt_n(a$events, exact_counts),
      `Weighted estimate (95% CI)` = hide(.pct_ci(effect$risks$risk, effect$risks$lo, effect$risks$hi)), Note = note,
      check.names = FALSE),
    data.frame(Measure = c("Risk difference (percentage points)", "Risk ratio"), Patients = "", Events = "",
      `Weighted estimate (95% CI)` = c(hide(.pp_ci(effect$rd$estimate, effect$rd$lo, effect$rd$hi)),
        hide(.fmt_est(effect$rr$estimate, effect$rr$lo, effect$rr$hi))), Note = note, check.names = FALSE)
  )
  if (dur) {
    out$Patients[1:2] <- out_followed(effect, exact_counts, full)[["Followed this duration"]]
    if (!exact_counts && !is.null(effect$deaths)) {
      hide_ev <- .events_hidden(a$events, NA, effect$deaths)$arm & !.sup_small(a$events, PE_SMALL_CELL_MAX)
      out$Events[1:2][hide_ev] <- PE_SECONDARY_MARK
    }
  }
  out
}
.small_effect_note <- function(dur) sprintf("Not shown: fewer than 11 patients with or without the outcome in %s.",
  if (dur) "one of the groups" else "the intervention or comparison group")

#' Title and plain-language reading of the pathway B risk table
#'
#' Steve (2026-12-21): the Risks tab should say what it shows and how to read
#' it. Numbers are those of the table; when the table hides them (small
#' cells), the notes explain the measures without numbers.
#' @param results a pathway B `pe_results`
#' @param lib from [lib_load()]
#' @param exact_counts as for [out_effect()]
#' @return a list: `title` (character(1)), `notes` (character)
#' @keywords internal
out_effect_text <- function(results, lib, exact_counts = FALSE) {
  lib <- lib_for_study(results$study, lib)
  study <- results$study
  e <- results$effect
  outcome <- .text_label(lib[[study$outcome$variable]]$label)
  treat <- .text_label(.strategy_label(study))
  w <- .tte_words(study)
  title <- if (w$active || w$disch) sprintf("Risk of %s: %s %s vs %s", outcome, w$treat, w$when, w$control) else
    sprintf("Risk of %s: %s within %s of admission vs no %s", outcome, treat, .n_days(study$strategies$grace_days), treat)
  covs <- setdiff(as.character(unlist(study$covariates)), study$outcome$variable)
  cov_txt <- if (length(covs)) .fmt_list(vapply(covs, function(v) .text_label(lib[[v]]$label), "")) else "no covariates"
  a <- e$arms
  small <- is.null(e$risks) || (!exact_counts && any(.sup_small(c(a$events, a$n - a$events), PE_SMALL_CELL_MAX)))
  notes <- c(
    sprintf("Patients and Events are the raw counts: how many patients were in each group and how many had %s.", outcome),
    sprintf(paste("Weighted estimate: the two groups differ at admission, so each patient is weighted to make the groups alike on %s.",
      "The weighted risk is the share expected to have %s if everyone had been in that group."), cov_txt, outcome)
  )
  if (!small) {
    rc <- 100 * e$risks$risk[1]; rt <- 100 * e$risks$risk[2]
    rd <- 100 * e$rd$estimate; rr <- e$rr$estimate
    notes <- c(notes,
      if (w$active) sprintf("Here, %.1f%% would have %s if everyone received %s, and %.1f%% if everyone received %s.", rc, outcome, w$control, rt, w$treat) else
        sprintf("Here, %.1f%% would have %s if no one received %s, and %.1f%% if everyone did.", rc, outcome, treat, rt),
      sprintf("Risk difference: %.1f %s patients with %s per 100 %s (95%% CI %+.1f to %+.1f percentage points).%s",
        abs(rd), if (rd < 0) "fewer" else "more", outcome, if (w$active) sprintf("given %s instead of %s", w$treat, w$control) else "treated", 100 * e$rd$lo, 100 * e$rd$hi,
        if (e$rd$lo <= 0 && e$rd$hi >= 0) " The interval includes 0, so no difference is still plausible." else
          " The interval does not include 0."),
      sprintf("Risk ratio: %.2f means the risk with %s is %.0f%% %s, relative to %s (95%% CI %.2f to %.2f).%s",
        rr, treat, abs(100 * (rr - 1)), if (rr < 1) "lower" else "higher", if (w$active) w$control else "no treatment", e$rr$lo, e$rr$hi,
        if (e$rr$lo <= 1 && e$rr$hi >= 1) " The interval includes 1, so no difference is still plausible." else
          " The interval does not include 1.")
    )
  } else {
    notes <- c(notes,
      if (w$active) sprintf("Risk difference: how many more (+) or fewer (\u2212) patients per 100 have the outcome with %s than with %s.", w$treat, w$control) else
        "Risk difference: how many more (+) or fewer (\u2212) patients per 100 have the outcome with treatment.",
      if (w$active) sprintf("Risk ratio: the risk with %s divided by the risk with %s; below 1 means lower risk with %s.", w$treat, w$control, w$treat) else
        "Risk ratio: the risk with treatment divided by the risk without it; below 1 means lower risk with treatment.")
  }
  notes <- c(notes,
    paste("The 95% confidence interval (CI) is the range of results compatible with the data; with few events it is wide.",
      "Weighting balances only the covariates chosen; differences the data don't record, such as illness severity, can remain."))
  list(title = title, notes = notes)
}

#' Weighted Table 1 for export (percentages and medians only, no counts)
#' @param t1w `pe_results$table1_weighted`
#' @param groups the intervention and comparison group names
#' @param exact_counts FALSE hides any weighted percentage or median whose
#'   cell has 1 to 10 patients (unweighted), since it gives the count back
#' @return a data.frame: Characteristic, one column per group, SMD after weighting
#' @keywords internal
out_table1_weighted <- function(t1w, groups, exact_counts = FALSE) {
  if (is.null(t1w)) return(data.frame(Note = "No weighted table: the weights were not estimated."))
  d <- t1w$data
  cell <- ifelse(d$level == "",
    ifelse(is.na(d$median), "", sprintf("%s [%s, %s]", signif(d$median, 4), signif(d$q1, 4), signif(d$q3, 4))),
    ifelse(is.na(d$pct), "", sprintf("%.1f%%", d$pct)))
  if (!exact_counts) {
    cell <- unname(ifelse(.sup_small(d$n_raw, PE_SMALL_CELL_MAX), sprintf("<%d", PE_SMALL_CELL_MAX + 1L), cell))
  }
  d$row <- ifelse(d$level == "" | d$level == "Yes", d$label, paste0("    ", d$level))
  groups <- c("Overall", groups)
  rows <- lapply(unique(d$variable), function(v) {
    i <- d$variable == v
    dv <- d[i, ]
    cv <- cell[i]
    cat_var <- !all(dv$level %in% c("", "Yes"))
    body <- do.call(rbind, lapply(unique(dv$row), function(r) {
      vals <- lapply(groups, function(g) { k <- which(dv$row == r & dv$group == g); if (length(k)) cv[k] else "" })
      data.frame(Characteristic = r, stats::setNames(vals, groups), `SMD after weighting` = "", check.names = FALSE)
    }))
    head <- if (cat_var) data.frame(Characteristic = dv$label[1], stats::setNames(as.list(rep("", length(groups))), groups),
      `SMD after weighting` = "", check.names = FALSE)
    out <- rbind(head, body)
    out$`SMD after weighting`[1] <- if (is.na(dv$smd[1])) "" else sprintf("%.2f", dv$smd[1])
    out
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Balance table for export
#' @param balance `pe_results$balance`
#' @keywords internal
out_balance <- function(balance) {
  if (is.null(balance)) return(data.frame(Note = "No balance table: the weights were not estimated."))
  data.frame(Characteristic = balance$label, `SMD before weighting` = sprintf("%.3f", balance$smd_before),
    `SMD after weighting` = sprintf("%.3f", balance$smd_after), check.names = FALSE)
}

#' Pathway B sensitivity table for export
#' @param sens `pe_results$sensitivity` (pathway B)
#' @param exact_counts TRUE to skip suppression
#' @param duration TRUE for a duration comparison: its groups are the shorter
#'   and the longer course
#' @keywords internal
out_sensitivity_tte <- function(sens, exact_counts = FALSE, full = NULL, duration = FALSE) {
  n <- .fmt_n(sens$n, exact_counts)
  ev <- .fmt_n(sens$events, exact_counts)
  if (!exact_counts) {
    main <- which(sens$analysis == "Main")[1]
    small <- function(x) .sup_small(x, PE_SMALL_CELL_MAX)
    d_n <- small(abs(sens$n - sens$n[main])); d_e <- small(abs(sens$events - sens$events[main]))
    n[(d_n | .near_all(sens$n, full)) & n != "<11"] <- PE_SECONDARY_MARK
    ev[(d_n | d_e) & ev != "<11"] <- PE_SECONDARY_MARK
  }
  hide <- !exact_counts & .sup_small(sens$min_cell, PE_SMALL_CELL_MAX)
  out <- data.frame(Analysis = sens$analysis, Cohort = sens$description, Patients = n, Events = ev,
    `Risk, comparison group` = ifelse(hide, "", .pct(sens$risk_control)),
    `Risk, intervention group` = ifelse(hide, "", .pct(sens$risk_treated)),
    `Risk difference, points (95% CI)` = ifelse(hide, "", .pp_ci(sens$rd, sens$rd_lo, sens$rd_hi)),
    `Risk ratio (95% CI)` = ifelse(hide, "", .fmt_est(sens$rr, sens$rr_lo, sens$rr_hi)),
    Note = ifelse(hide, .small_effect_note(duration), sens$note),
    check.names = FALSE)
  if (duration) names(out)[5:6] <- c("Risk, shorter course", "Risk, longer course")
  out
}
