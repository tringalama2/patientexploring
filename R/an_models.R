# Regression models for pathway A (design spec 7.3, dev spec 7):
# logistic regression for a binary outcome (odds ratios) and linear
# regression on log(LOS) (ratio of geometric means). Wald 95% CIs; with
# the all-admissions unit, cluster-robust SEs by patient
# (sandwich::vcovCL), since one patient's admissions are not independent.

.an_design <- function(p) {
  d <- p$df
  # covariates: categorical -> factor, reference = largest group, or the
  # first level of a natural order (library `levels`)
  for (v in p$covariates[p$kinds[p$covariates] == "categorical"]) {
    tab <- table(d[[v]])
    lv <- if (length(tab)) names(tab)[order(-tab, names(tab))] else character(0)
    nat <- intersect(as.character(unlist(p$levels[[v]])), lv)
    d[[v]] <- factor(d[[v]], levels = c(nat, setdiff(lv, nat)))
  }
  d
}

.an_exposure_term <- function(p, lib) {
  if (p$exposure_kind == "continuous") {
    per <- lib[[p$exposure]]$per
    size <- as.numeric(per$size %||% 1)
    list(term = sprintf("I(`%s` / %s)", p$exposure, size), labels = per$label %||% "per unit")
  } else {
    list(term = ".group", labels = paste(p$groups[-1], "vs", p$groups[1]))
  }
}

.an_fit <- function(formula, data, family, cluster) {
  warn <- character(0)
  fit <- withCallingHandlers(
    if (is.null(family)) stats::lm(formula, data = data) else stats::glm(formula, family = family, data = data),
    warning = function(w) {
      warn <<- c(warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  vc <- if (cluster) sandwich::vcovCL(fit, cluster = data$patient_id) else stats::vcov(fit)
  ct <- lmtest::coeftest(fit, vcov. = vc)
  list(fit = fit, ct = ct, warnings = warn)
}

.an_rows <- function(f, term, suffix) {
  ct <- f$ct
  # the exposure is the first term after the intercept (continuous) or the
  # .group dummies (groups)
  rows <- if (startsWith(term, "I(")) 2L else grep("^\\.group", rownames(ct))
  est <- ct[rows, 1]; se <- ct[rows, 2]
  out <- tibble::tibble(exp(est), exp(est - 1.959964 * se), exp(est + 1.959964 * se), ct[rows, 4])
  names(out) <- paste0(c("estimate", "conf_low", "conf_high", "p"), "_", suffix)
  out
}

.an_model <- function(df, study, lib, family) {
  p <- an_prepare(df, study, lib)
  d <- .an_design(p)
  y <- p$outcome
  n0 <- nrow(d)
  keep <- !is.na(d[[y]]) & stats::complete.cases(d[p$covariates])
  if (p$exposure_kind == "continuous") keep <- keep & !is.na(d[[p$exposure]])
  n_los_excluded <- 0
  if (is.null(family)) {
    n_los_excluded <- sum(is.na(d[[y]]) | (d[[y]] <= 0))
    keep <- keep & !is.na(d[[y]]) & d[[y]] > 0
  }
  d <- d[keep, , drop = FALSE]
  res <- list(
    outcome = y, exposure = p$exposure, covariates = p$covariates,
    model = if (is.null(family)) "linear regression on log(length of stay)" else "logistic regression",
    measure = if (is.null(family)) "Ratio of geometric means" else "Odds ratio",
    n_used = nrow(d), n_dropped = n0 - nrow(d), n_los_excluded = n_los_excluded,
    se_type = if (identical(study$unit, "all_admissions")) "cluster (patient)" else "model",
    table = NULL, p_trend = NA_real_, warnings = character(0), reason = NULL
  )
  if (!is.null(family)) {
    ev <- sum(d[[y]])
    if (ev == 0 || ev == nrow(d)) {
      res$reason <- if (ev == 0) "No patients had the outcome, so no model can be fitted." else
        "Every patient had the outcome, so no model can be fitted."
      return(structure(res, class = "pe_model"))
    }
  }
  if (p$exposure_kind != "continuous") d$.group <- droplevels(d$.group)
  if (p$exposure_kind != "continuous" && nlevels(d$.group) < 2) {
    res$reason <- "Only one exposure group is left after removing missing values."
    return(structure(res, class = "pe_model"))
  }
  ex <- .an_exposure_term(p, lib)
  if (p$exposure_kind != "continuous") ex$labels <- paste(levels(d$.group)[-1], "vs", levels(d$.group)[1])
  lhs <- if (is.null(family)) sprintf("log(`%s`)", y) else sprintf("`%s`", y)
  cl <- identical(study$unit, "all_admissions")
  f_un <- stats::as.formula(paste(lhs, "~", ex$term))
  covs <- if (length(p$covariates)) paste(sprintf("`%s`", p$covariates), collapse = " + ")
  f_adj <- stats::as.formula(paste(lhs, "~", paste(c(ex$term, covs), collapse = " + ")))
  un <- .an_fit(f_un, d, family, cl)
  adj <- .an_fit(f_adj, d, family, cl)
  res$table <- .an_cbind(tibble::tibble(term = p$exposure, label = ex$labels),
    .an_rows(un, ex$term, "unadj"), .an_rows(adj, ex$term, "adj"))
  res$table$min_cell <- .an_min_cells(d, p, y, binary = !is.null(family))
  res$df_adjusted <- length(stats::coef(adj$fit)) - 1L
  res$warnings <- unique(c(un$warnings, adj$warnings))
  if (p$exposure == "admission_year") {
    tr <- .an_fit(stats::as.formula(paste(lhs, "~", paste(c("as.numeric(admission_year)", covs), collapse = " + "))),
      d, family, cl)
    res$p_trend <- unname(tr$ct["as.numeric(admission_year)", 4])
  }
  if (is.null(family) && isTRUE(study$report$mean_difference)) {
    res$mean_difference <- .an_mean_difference(d, y, ex$term, covs, cl, ex$labels, res$table$min_cell)
  }
  structure(res, class = "pe_model")
}

# The difference in average length of stay, in days (plan M6, opt-in): a
# linear model on the days themselves, in the same stays as the main model.
# LOS is skewed, so its spread differs between groups: robust (HC1) standard
# errors, or clustered by patient when a patient can appear more than once.
.an_mean_difference <- function(d, y, term, covs, cluster, labels, min_cell) {
  one <- function(rhs, suffix) {
    fit <- stats::lm(stats::as.formula(paste(sprintf("`%s` ~", y), rhs)), data = d)
    vc <- if (cluster) sandwich::vcovCL(fit, cluster = d$patient_id) else
      suppressWarnings(sandwich::vcovHC(fit, type = "HC1")) # warns when a covariate level has a single stay
    ct <- lmtest::coeftest(fit, vcov. = vc)
    rows <- if (startsWith(term, "I(")) 2L else grep("^\\.group", rownames(ct))
    est <- ct[rows, 1]; se <- ct[rows, 2]
    out <- tibble::tibble(est, est - 1.959964 * se, est + 1.959964 * se, ct[rows, 4])
    names(out) <- paste0(c("estimate", "conf_low", "conf_high", "p"), "_", suffix)
    out
  }
  .an_cbind(tibble::tibble(label = labels), one(term, "unadj"), one(paste(c(term, covs), collapse = " + "), "adj"),
    tibble::tibble(min_cell = min_cell))
}

# Smallest cell behind each exposure estimate (final review, finding 1): for
# a binary outcome the events and non-events in the level and in the
# reference group; for LOS the size of the level and the reference group.
# Estimates resting on a cell of 1 to 10 can be inverted to recover it, so
# the export hides them; a 0 cell means the estimate is not finite.
.an_min_cells <- function(d, p, y, binary) {
  cells <- function(idx) if (binary) c(sum(d[[y]][idx]), sum(!d[[y]][idx])) else sum(idx)
  if (p$exposure_kind == "continuous") return(min(cells(rep(TRUE, nrow(d)))))
  lv <- levels(d$.group)
  ref <- cells(d$.group == lv[1])
  unname(vapply(lv[-1], function(l) min(c(ref, cells(d$.group == l))), 0))
}

.an_cbind <- function(...) tibble::as_tibble(do.call(cbind, list(...)))

#' Logistic regression for a binary outcome
#' @param df from [build_analytic()]`$data`
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @return a `pe_model` list: `table` (term, label, estimate/conf_low/
#'   conf_high/p for `_unadj` and `_adj`), `n_used`, `n_dropped`,
#'   `p_trend`, `se_type`, `warnings`, and `reason` when no model was fitted
#' @keywords internal
an_logistic <- function(df, study, lib) .an_model(df, study, lib, stats::binomial())

#' Linear regression on log(LOS), as ratios of geometric means
#' @inheritParams an_logistic
#' @return a `pe_model`; `n_los_excluded` counts stays with LOS 0 or missing
#' @keywords internal
an_los <- function(df, study, lib) .an_model(df, study, lib, NULL)

#' The study's model, chosen by outcome kind
#' @inheritParams an_logistic
#' @keywords internal
an_model <- function(df, study, lib) {
  if (identical(lib[[study$outcome$variable]]$kind, "binary")) an_logistic(df, study, lib) else an_los(df, study, lib)
}
