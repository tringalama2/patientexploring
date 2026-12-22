# Feasibility checks before a result is shown (design spec 6, screen 7;
# dev spec 7). Thresholds: PE_MIN_EVENTS, PE_MIN_EXPOSED (hard fails) and
# PE_MIN_EPV (soft fail), from Fourati et al. 2026 p.11 and Peduzzi et al.
# 1996. Messages quote thresholds, never small counts, because they go into
# exports.

.feas_row <- function(check, value, threshold, status, message) {
  tibble::tibble(check = check, value = as.numeric(value), threshold = as.numeric(threshold),
    status = status, message = message)
}

#' Feasibility checks before a result is shown (both pathways)
#' @param df from [build_analytic()]`$data`
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @param model optional `pe_model` (for the degrees of freedom)
#' @param iptw optional `pe_iptw` from [an_iptw()] (pathway B: overlap,
#'   weights, balance and effective sample size checks)
#' @return a tibble: `check`, `value`, `threshold`, `status` (pass /
#'   soft_fail / hard_fail), `message`
#' @keywords internal
feas_check <- function(df, study, lib, model = NULL, iptw = NULL) {
  lib <- lib_for_study(study, lib)
  p <- an_prepare(df, study, lib)
  d <- p$df
  y <- d[[p$outcome]]
  out <- list()
  # first orders too early to count have their own check (.early_start_check)
  known <- if (is.null(d[["started_early"]])) rep(TRUE, nrow(d)) else !d[["started_early"]]
  miss <- if (any(known)) mean(is.na(y[known])) else 0
  # a lab outcome has its own check below
  if (!isTRUE(lib[[p$outcome]]$may_be_unmeasured)) out$outcome_missing <- .feas_row("outcome_missing", round(100 * miss, 1), 5,
    if (miss > 0.05) "soft_fail" else "pass",
    if (miss > 0.05) "More than 5% of patients have no recorded outcome; they are left out of the model." else
      "Outcome recorded for at least 95% of patients.")
  # A lab outcome is missing when nobody measured it, which is rarely by
  # chance (plan M8 task 11): its own limits, in each group and between them.
  if (isTRUE(lib[[p$outcome]]$may_be_unmeasured) && nrow(d)) {
    g <- if (is.null(d$.group)) rep("all", nrow(d)) else as.character(d$.group)
    share <- tapply(is.na(y[known]), g[known], mean)[setdiff(unique(g), "Unknown")]
    share <- share[!is.na(share)]
    worst <- if (length(share)) max(share) else miss
    gap <- if (length(share) > 1L) 100 * diff(range(share)) else 0
    bad <- c(
      if (worst > PE_MAX_UNMEASURED) sprintf("More than %d%% of %s have no usable lab result for the outcome; they are left out.",
        as.integer(100 * PE_MAX_UNMEASURED), if (length(share) > 1L) "at least one group" else "patients"),
      if (gap > PE_MAX_UNMEASURED_GAP) sprintf("The groups differ by more than %d percentage points in how many have a usable result, which can bias the comparison.",
        as.integer(PE_MAX_UNMEASURED_GAP)))
    out$unmeasured <- .feas_row("unmeasured", round(100 * worst), 100 * PE_MAX_UNMEASURED, if (length(bad)) "soft_fail" else "pass",
      if (length(bad)) paste(c(bad, "Compare the main result with the second analysis, which counts them as not having the outcome."), collapse = " ") else
        sprintf("At least %d%% of every group has a usable lab result for the outcome.", 100L - as.integer(100 * PE_MAX_UNMEASURED)))
  }
  binary <- p$outcome_kind == "binary"
  ok <- !is.na(y)
  if (binary) {
    ev <- sum(y[ok]); nonev <- sum(!y[ok])
    out$events <- .feas_row("events", ev, PE_MIN_EVENTS,
      if (ev < PE_MIN_EVENTS) "hard_fail" else "pass",
      if (ev < PE_MIN_EVENTS) sprintf("Fewer than %d patients had the outcome; at least %d are needed for a reliable estimate.",
        PE_MIN_EVENTS, PE_MIN_EVENTS) else sprintf("At least %d patients had the outcome.", PE_MIN_EVENTS))
  }
  if (p$exposure_kind != "continuous") {
    tab <- table(d$.group)
    tab <- tab[names(tab) != "Unknown"]
    # Every group, the comparison group too: its size limits every estimate,
    # and with a natural order it need not be the largest.
    small <- if (length(tab) > 1L) min(tab) else Inf
    out$exposed <- .feas_row("exposed", if (is.finite(small)) small else 0, PE_MIN_EXPOSED,
      if (!is.finite(small) || small < PE_MIN_EXPOSED) "hard_fail" else "pass",
      if (!is.finite(small) || small < PE_MIN_EXPOSED) {
        sprintf("At least one exposure group has fewer than %d patients; each needs %d or more.", PE_MIN_EXPOSED, PE_MIN_EXPOSED)
      } else {
        sprintf("Every exposure group has at least %d patients.", PE_MIN_EXPOSED)
      })
    if (binary) {
      bad <- names(tab)[vapply(names(tab), function(g) {
        yy <- y[ok & d$.group == g]
        length(yy) > 0 && (all(yy) || !any(yy))
      }, TRUE)]
      out$separation <- .feas_row("separation", length(bad), 0, if (length(bad)) "soft_fail" else "pass",
        if (length(bad)) sprintf("Estimates for %s are unstable: in that group either no one or everyone had the outcome.",
          paste(bad, collapse = ", ")) else "Every exposure group has patients with and without the outcome.")
    }
  }
  if (binary) {
    dfree <- model$df_adjusted %||% .feas_df(p)
    epv <- min(ev, nonev) / max(dfree, 1)
    out$epv <- .feas_row("epv", round(epv, 1), PE_MIN_EPV, if (epv < PE_MIN_EPV) "soft_fail" else "pass",
      if (epv < PE_MIN_EPV) sprintf("There are fewer than %d outcome events per covariate; consider fewer covariates.",
        PE_MIN_EPV) else sprintf("At least %d outcome events per covariate.", PE_MIN_EPV))
  }
  if (!is.null(iptw)) out <- c(out, .feas_iptw(iptw, study, lib))
  do.call(rbind, unname(out))
}

# Pathway B checks after weighting (plan M5 call 7; Fourati 2026 p.11):
# no overlap is a hard fail; extreme weights, imbalance after weighting and
# a low effective sample size are soft fails.
.feas_iptw <- function(fit, study, lib) {
  out <- list()
  if (length(fit$constant)) {
    lab <- vapply(fit$constant, function(v) lib[[v]]$label %||% v, "")
    out$constant <- .feas_row("constant", length(lab), 0, "soft_fail",
      sprintf("%s had the same value for every patient, so %s left out of the model.",
        .fmt_list(lab), if (length(lab) == 1L) "it was" else "they were"))
  }
  if (length(fit$merged)) {
    txt <- vapply(names(fit$merged), function(v) sprintf("%s (%s)", lib[[v]]$label %||% v,
      paste0("\u201c", fit$merged[[v]], "\u201d", collapse = ", ")), "")
    out$small_groups <- .feas_row("small_groups", length(unlist(fit$merged)), PE_MIN_LEVEL_PER_ARM, "pass",
      sprintf("Categories with fewer than %d patients in either group were combined into \u201c%s\u201d for the treatment model: %s.",
        PE_MIN_LEVEL_PER_ARM, PE_SMALL_GROUP_LABEL, paste(txt, collapse = "; ")))
  }
  ps <- fit$w$ps
  g <- fit$data$.treat == 1L
  # Any patient whose estimated chance of treatment is (near) 0 or 1 has no
  # counterpart in the other group (positivity violation), even when the two
  # groups' overall ranges overlap.
  certain <- sum(ps < PE_PS_EPS | ps > 1 - PE_PS_EPS)
  overlap <- any(g) && any(!g) && max(ps[g]) > min(ps[!g]) && max(ps[!g]) > min(ps[g]) && certain == 0
  out$overlap <- .feas_row("overlap", as.numeric(overlap), 1, if (overlap) "pass" else "hard_fail",
    if (overlap) "The intervention and comparison groups overlap in their chance of treatment." else {
      why <- .one_sided(fit, lib)
      paste("Some patients were certain to get, or certain not to get, the treatment given their covariates, so the",
        "intervention and comparison groups can't be compared fairly.",
        if (length(why)) paste(c(why, "Untick these on the Covariates screen, or narrow the cohort."), collapse = " ") else
          "No single covariate explains this; a combination does. Try removing covariates one at a time, or narrow the cohort.")
    })
  w <- fit$w$weights
  mw <- max(w)
  out$max_weight <- .feas_row("max_weight", round(mw, 1), PE_MAX_STAB_WEIGHT,
    if (mw > PE_MAX_STAB_WEIGHT) "soft_fail" else "pass",
    if (mw > PE_MAX_STAB_WEIGHT) sprintf("Some patients get a weight over %d, so a few patients drive the result; check the weight plot.",
      as.integer(PE_MAX_STAB_WEIGHT)) else sprintf("No weight is over %d.", as.integer(PE_MAX_STAB_WEIGHT)))
  if (overlap) {
    bal <- an_balance(fit, study, lib)$table
    worst <- if (nrow(bal)) max(bal$smd_after) else 0
    out$balance <- .feas_row("balance", round(worst, 3), PE_MAX_SMD, if (worst > PE_MAX_SMD) "soft_fail" else "pass",
      if (worst > PE_MAX_SMD) sprintf("After weighting, at least one covariate still differs between the intervention and comparison groups (standardized difference over %.2f).",
        PE_MAX_SMD) else sprintf("After weighting, every covariate is balanced (standardized difference under %.2f).", PE_MAX_SMD))
  }
  ess <- vapply(c(TRUE, FALSE), function(k) {
    ww <- w[g == k]
    if (!length(ww)) return(0)
    (sum(ww)^2 / sum(ww^2)) / length(ww)
  }, 0)
  low <- min(ess)
  out$ess <- .feas_row("ess", round(100 * low, 1), 100 * PE_ESS_MIN_SHARE, if (low < PE_ESS_MIN_SHARE) "soft_fail" else "pass",
    if (low < PE_ESS_MIN_SHARE) sprintf("Weighting leaves the intervention or comparison group with the information of fewer than %d%% of its patients; the estimate is less precise than the counts suggest.",
      as.integer(100 * PE_ESS_MIN_SHARE)) else sprintf("The intervention and comparison groups each keep the information of at least %d%% of its patients after weighting.",
      as.integer(100 * PE_ESS_MIN_SHARE)))
  out
}

# Degrees of freedom of the adjusted model without fitting it.
.feas_df <- function(p) {
  d <- p$df
  k <- if (p$exposure_kind == "continuous") 1 else max(nlevels(droplevels(d$.group)) - 1, 1)
  for (v in p$covariates) {
    k <- k + if (p$kinds[[v]] == "categorical") max(length(unique(d[[v]])) - 1, 1) else 1
  }
  k
}

#' TRUE when no feasibility check is a hard fail
#' @param f from [feas_check()]
#' @keywords internal
pe_feasible <- function(f) !any(f$status == "hard_fail")
