# Timing rules: what may be measured when, relative to time zero (T0).
# Pure functions shared by the library check, the study validator and (later)
# the screens, so the rule and its explanation can't drift apart
# (dev spec 5.2; design spec 6, screens 2 to 6).

#' Allowed range of T0 for a study
#'
#' T0 must fall in the enrollment window, and every patient needs full
#' follow-up, so the end moves back by the outcome's horizon (design 4.1).
#' @param horizon_days days of follow-up the outcome needs after T0
#' @return a Date vector of length 2
#' @keywords internal
timing_t0_bounds <- function(horizon_days = 0L) {
  stopifnot(length(horizon_days) == 1L, !is.na(horizon_days), horizon_days >= 0)
  c(PE_ENROLL_START, PE_DATA_END - as.integer(horizon_days))
}

#' Check a library variable against the timing rule of a role
#'
#' Windows are `"at_t0"` (known at admission), `"index_stay"` (admission
#' through discharge), or `list(start, end)` in days relative to T0.
#' Covariates and pathway A exposures must be known by T0 and within the
#' lookback (dev spec 4.5: 365 days, Preen 2006); outcomes must come after T0
#' (dev spec 5.2).
#' @param var a library entry (needs `label` and `window`)
#' @param role `"covariate"`, `"exposure_a"`, `"describe"` (Table 1 only) or
#'   `"outcome"`
#' @param lookback covariate lookback in days
#' @return `NULL` when allowed, otherwise a plain-language reason
#' @keywords internal
timing_check <- function(var, role, lookback = PE_LOOKBACK_DAYS) {
  role <- match.arg(role, c("covariate", "exposure_a", "describe", "outcome"))
  w <- var$window
  label <- var$label %||% var$id
  at_t0 <- identical(w, "at_t0")
  stay <- identical(w, "index_stay")
  if (!at_t0 && !stay && !(is.list(w) && all(c("start", "end") %in% names(w)))) {
    stop("unknown window for ", var$id)
  }
  if (role == "outcome") {
    if (stay || (!at_t0 && w$start > 0)) return(NULL)
    return(sprintf("%s is known at admission, so it can't be an outcome.", label))
  }
  if (at_t0) return(NULL)
  if (stay || w$end > 0) {
    return(sprintf("%s is measured after admission, so it can't describe patients at admission.", label))
  }
  if (w$start < -lookback) {
    return(sprintf("%s looks back further than the %d-day lookback.", label, as.integer(lookback)))
  }
  NULL
}

#' Check a pathway B strategy's grace period and new-user washout
#'
#' The strategy must start in `[0, grace_days]` after T0, and the patient
#' must have had none in `[-new_user_days, -1]` (dev spec 4.5 and 5.2;
#' Hernan & Robins 2016 on grace periods, Ray 2003 on new users).
#' @param grace_days days after T0 a strategy may start and still count
#' @param new_user_days days before T0 with no use allowed
#' @return `NULL` when allowed, otherwise a plain-language reason
#' @keywords internal
timing_check_strategy <- function(grace_days, new_user_days) {
  whole <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x) && x == round(x)
  if (!whole(grace_days) || grace_days < 0 || grace_days > PE_GRACE_MAX) {
    return(sprintf("The grace period must be a whole number of days from 0 to %d.", PE_GRACE_MAX))
  }
  if (!whole(new_user_days) || new_user_days < 1 || new_user_days > PE_LOOKBACK_DAYS * 5) {
    return(sprintf("The new-user washout must be a whole number of days from 1 to %d.", PE_LOOKBACK_DAYS * 5))
  }
  NULL
}

#' Days of follow-up after T0 a variable needs
#' @param var a library entry
#' @return integer: 0 for the index stay, otherwise the window end
#' @keywords internal
timing_horizon <- function(var) {
  w <- var$window
  if (identical(w, "index_stay") || identical(w, "at_t0")) return(0L)
  as.integer(w$end)
}
