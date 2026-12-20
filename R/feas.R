# Feasibility checks before a result is shown (design spec 6, screen 7;
# dev spec 7). Thresholds: PE_MIN_EVENTS, PE_MIN_EXPOSED (hard fails) and
# PE_MIN_EPV (soft fail), from Fourati et al. 2026 p.11 and Peduzzi et al.
# 1996. Messages quote thresholds, never small counts, because they go into
# exports.

.feas_row <- function(check, value, threshold, status, message) {
  tibble::tibble(check = check, value = as.numeric(value), threshold = as.numeric(threshold),
    status = status, message = message)
}

#' Feasibility checks for a pathway A analysis
#' @param df from [build_analytic()]`$data`
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @param model optional `pe_model` (for the degrees of freedom)
#' @return a tibble: `check`, `value`, `threshold`, `status` (pass /
#'   soft_fail / hard_fail), `message`
#' @keywords internal
feas_check <- function(df, study, lib, model = NULL) {
  p <- an_prepare(df, study, lib)
  d <- p$df
  y <- d[[p$outcome]]
  out <- list()
  miss <- if (nrow(d)) mean(is.na(y)) else 0
  out$outcome_missing <- .feas_row("outcome_missing", round(100 * miss, 1), 5,
    if (miss > 0.05) "soft_fail" else "pass",
    if (miss > 0.05) "More than 5% of patients have no recorded outcome; they are left out of the model." else
      "Outcome recorded for at least 95% of patients.")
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
    small <- min(tab[-1], Inf)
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
      if (epv < PE_MIN_EPV) sprintf("There are fewer than %d outcome events per adjustment variable; consider fewer covariates.",
        PE_MIN_EPV) else sprintf("At least %d outcome events per adjustment variable.", PE_MIN_EPV))
  }
  do.call(rbind, unname(out))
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
