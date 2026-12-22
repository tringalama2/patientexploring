# Pathway B analysis (design spec 7.2 to 7.4, dev spec 7; plan M5 task 2):
# inverse probability of treatment weights with stabilized weights for the
# ATE (WeightIt), balance before and after weighting (cobalt), and the
# weighted risk in each arm with the risk difference and risk ratio
# (WeightIt::glm_weightit, whose M-estimation SEs account for the weights
# having been estimated, then marginaleffects). This follows WeightIt's
# "Estimating Effects After Weighting" vignette (v2.2.0). Absolute risks come
# first, as Fourati et al. 2026 recommend.

# Complete cases for the propensity score and outcome models: categorical
# NA is already "Unknown" (an_prepare); continuous NA and missing outcomes
# drop the unit, and the count is kept.
.iptw_data <- function(p) {
  d <- p$df
  need <- c(p$covariates[p$kinds[p$covariates] != "categorical"], p$outcome)
  ok <- stats::complete.cases(d[, need, drop = FALSE])
  d <- d[ok, , drop = FALSE]
  d$.treat <- as.integer(d$.group == p$groups[2])
  for (v in p$covariates[p$kinds[p$covariates] == "binary"]) d[[v]] <- as.integer(d[[v]] %in% TRUE)
  list(data = d, dropped = sum(!ok))
}

# Combine each unordered categorical covariate's categories that have fewer
# than PE_MIN_LEVEL_PER_ARM units in either group (Steve, 2026-12-21). Uses
# group sizes only, never the outcome. Returns the data and what was merged.
.merge_small_groups <- function(d, p, lib) {
  merged <- list()
  for (v in p$covariates[p$kinds[p$covariates] == "categorical"]) {
    if (isTRUE(lib[[v]]$ordered)) next
    tab <- table(factor(d[[v]]), d$.treat)
    small <- rownames(tab)[apply(tab, 1, min) < PE_MIN_LEVEL_PER_ARM]
    if (!length(small)) next
    d[[v]][d[[v]] %in% small] <- PE_SMALL_GROUP_LABEL
    merged[[v]] <- small
  }
  list(data = d, merged = merged)
}

# Covariate categories with no units in one group: the reason a propensity
# score reaches 0 or 1. Returns one sentence per covariate, or character(0).
.one_sided <- function(fit, lib) {
  d <- fit$data
  p <- fit$prep
  out <- character(0)
  for (v in p$covariates[p$kinds[p$covariates] %in% c("categorical", "binary")]) {
    x <- d[[v]]
    if (p$kinds[[v]] == "binary") x <- ifelse(x %in% 1L, "Yes", "No")
    tab <- table(factor(x), d$.treat)
    if (ncol(tab) < 2L) next
    none_t <- rownames(tab)[tab[, "1"] == 0]
    none_c <- rownames(tab)[tab[, "0"] == 0]
    lab <- lib[[v]]$label %||% v
    q <- function(l) {
      one <- vapply(l, function(x) {
        if (x == PE_SMALL_GROUP_LABEL && !is.null(fit$merged[[v]])) {
          sprintf("\u201c%s\u201d (%s)", x, paste(fit$merged[[v]], collapse = ", "))
        } else sprintf("\u201c%s\u201d", x)
      }, "")
      paste(one, collapse = ", ")
    }
    if (length(none_t)) out <- c(out, sprintf("%s: everyone recorded as %s was in the comparison group.", lab, q(none_t)))
    if (length(none_c)) out <- c(out, sprintf("%s: everyone recorded as %s was in the intervention group.", lab, q(none_c)))
  }
  out
}

.ps_formula <- function(p) {
  rhs <- if (length(p$covariates)) paste(sprintf("`%s`", p$covariates), collapse = " + ") else "1"
  stats::as.formula(paste(".treat ~", rhs))
}

#' Propensity-score weights for a pathway B study
#' @param df from [build_analytic()]`$data`
#' @param study a pathway B `pe_study`
#' @param lib from [lib_load()]
#' @return a `pe_iptw` list: `w` (a `weightit` object), `data` (the units
#'   used, with `.group` and `.treat`), `prep` (from [an_prepare()]),
#'   `dropped` (units left out for missing values), `warnings` (from the
#'   propensity model, e.g. fitted probabilities of 0 or 1), `constant`
#'   (covariates left out because every unit had the same value), `merged`
#'   (named list: covariate -> its categories combined into
#'   PE_SMALL_GROUP_LABEL)
#' @keywords internal
an_iptw <- function(df, study, lib) {
  p <- an_prepare(df, study, lib)
  x <- .iptw_data(p)
  # A covariate with one value for every unit (insurance when the export has
  # no coverage file) can't enter the model and broke the balance table
  # (2026-12-21); it is left out and reported.
  merged <- .merge_small_groups(x$data, p, lib)
  x$data <- merged$data
  constant <- p$covariates[vapply(p$covariates, function(v) length(unique(x$data[[v]])) < 2L, TRUE)]
  p$covariates <- setdiff(p$covariates, constant)
  warns <- character(0)
  w <- withCallingHandlers(
    WeightIt::weightit(.ps_formula(p), data = x$data, method = "glm", estimand = "ATE", stabilize = TRUE),
    warning = function(cnd) {
      warns <<- c(warns, class(cnd)[1])
      invokeRestart("muffleWarning")
    }
  )
  structure(list(w = w, data = x$data, prep = p, dropped = x$dropped, warnings = unique(warns),
    constant = constant, merged = merged$merged), class = "pe_iptw")
}

#' Covariate balance before and after weighting
#' @param fit from [an_iptw()]
#' @inheritParams an_iptw
#' @return a list: `table` (tibble: variable, label, smd_before,
#'   smd_after; absolute standardized mean differences, one row per
#'   covariate, the largest over its levels) and `love` (a ggplot)
#' @keywords internal
an_balance <- function(fit, study, lib) {
  p <- fit$prep
  bt <- cobalt::bal.tab(fit$w, un = TRUE, binary = "std", continuous = "std", s.d.denom = "pooled")$Balance
  # cobalt names the propensity-score row "prop.score", or "prop.score_<value>"
  # when the score takes only two values (one binary covariate).
  bt <- bt[!startsWith(rownames(bt), "prop.score"), , drop = FALSE]
  owner <- vapply(rownames(bt), function(r) {
    hit <- p$covariates[r == p$covariates | startsWith(r, paste0(p$covariates, "_"))]
    if (length(hit)) hit[which.max(nchar(hit))] else r
  }, "")
  tab <- do.call(rbind, lapply(unique(owner), function(v) {
    i <- owner == v
    tibble::tibble(variable = v, label = p$labels[[v]] %||% v,
      smd_before = max(abs(bt$Diff.Un[i]), na.rm = TRUE), smd_after = max(abs(bt$Diff.Adj[i]), na.rm = TRUE))
  }))
  love <- ggplot2::ggplot(
    rbind(
      data.frame(label = tab$label, smd = tab$smd_before, when = "Before weighting"),
      data.frame(label = tab$label, smd = tab$smd_after, when = "After weighting")
    ),
    ggplot2::aes(x = smd, y = stats::reorder(label, smd), shape = when)
  ) +
    ggplot2::geom_vline(xintercept = PE_MAX_SMD, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_point(size = 2.5) +
    ggplot2::scale_shape_manual(values = c("Before weighting" = 1, "After weighting" = 16), name = NULL) +
    ggplot2::labs(x = "Absolute standardized mean difference", y = NULL) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(legend.position = "bottom")
  list(table = tab, love = love)
}

#' Weighted risk in each arm, risk difference and risk ratio
#' @param fit from [an_iptw()]
#' @inheritParams an_iptw
#' @return a list: `risks` (tibble: arm, risk, lo, hi; proportions),
#'   `rd` and `rr` (one-row tibbles: estimate, lo, hi, p), `n` (units used)
#' @keywords internal
an_iptw_effect <- function(fit, study, lib) {
  p <- fit$prep
  d <- fit$data
  d$.y <- as.integer(d[[p$outcome]] %in% TRUE)
  m <- withCallingHandlers(
    WeightIt::glm_weightit(.y ~ .treat, data = d, family = stats::quasibinomial(), weightit = fit$w),
    warning = function(cnd) invokeRestart("muffleWarning")
  )
  # Risks on the logit scale, back-transformed, so the interval stays in
  # [0, 1]; with only the arm in the model this is each arm's weighted risk.
  pr <- marginaleffects::avg_predictions(m, variables = ".treat", type = "link", transform = stats::plogis)
  pr <- pr[order(pr$.treat), ]
  rd <- marginaleffects::avg_comparisons(m, variables = ".treat")
  rr <- marginaleffects::avg_comparisons(m, variables = ".treat", comparison = "lnratioavg", transform = "exp")
  one <- function(x) tibble::tibble(estimate = x$estimate[1], lo = x$conf.low[1], hi = x$conf.high[1], p = x$p.value[1])
  list(
    risks = tibble::tibble(arm = p$groups, risk = pr$estimate, lo = pr$conf.low, hi = pr$conf.high),
    rd = one(rd), rr = tibble::tibble(estimate = rr$estimate[1], lo = rr$conf.low[1], hi = rr$conf.high[1], p = NA_real_),
    n = nrow(d)
  )
}

.wquant <- function(x, w, probs) {
  ok <- !is.na(x) & !is.na(w)
  x <- x[ok]; w <- w[ok]
  if (!length(x)) return(rep(NA_real_, length(probs)))
  o <- order(x)
  cw <- cumsum(w[o]) / sum(w)
  vapply(probs, function(q) x[o][which(cw >= q)[1]], 0)
}

#' Table 1 after weighting (pathway B)
#'
#' Percentages and weighted medians by arm, with the SMD after weighting.
#' Weighted counts are pseudo-counts, so the table carries none (plan M5
#' call 6); export suppression applies to the unweighted table.
#' @param fit from [an_iptw()]
#' @inheritParams an_iptw
#' @return a list: `data` (variable, label, level, group, pct, median, q1,
#'   q3, smd) and `gt` (a gtsummary `tbl_svysummary`, or NULL)
#' @keywords internal
an_table1_weighted <- function(fit, study, lib) {
  p <- fit$prep
  d <- fit$data
  w <- fit$w$weights
  vars <- c(p$covariates, p$describe)
  bal <- an_balance(fit, study, lib)$table
  groups <- c("Overall", p$groups)
  rows <- lapply(vars, function(v) {
    kind <- p$kinds[[v]]
    x <- d[[v]]
    one <- function(gn) {
      i <- if (gn == "Overall") rep(TRUE, nrow(d)) else d$.group == gn
      if (kind == "continuous") {
        q <- .wquant(x[i], w[i], c(0.5, 0.25, 0.75))
        return(tibble::tibble(level = "", group = gn, pct = NA_real_, median = q[1], q1 = q[2], q3 = q[3],
          n_raw = sum(i & !is.na(x))))
      }
      if (kind == "binary") {
        # the smaller of yes and no: either one of 1 to 10 gives the other away
        return(tibble::tibble(level = "Yes", group = gn, pct = 100 * sum(w[i] * (x[i] %in% TRUE)) / sum(w[i]),
          median = NA_real_, q1 = NA_real_, q3 = NA_real_,
          n_raw = { y <- sum(x[i] %in% TRUE); nn <- sum(!(x[i] %in% TRUE)); if (y == 0 || nn == 0) max(y, nn) else min(y, nn) }))
      }
      lv <- names(sort(table(x), decreasing = TRUE))
      lv <- c(setdiff(lv, "Unknown"), intersect("Unknown", lv))
      tibble::tibble(level = lv, group = gn,
        pct = vapply(lv, function(l) 100 * sum(w[i] * (x[i] == l)) / sum(w[i]), 0),
        median = NA_real_, q1 = NA_real_, q3 = NA_real_,
        n_raw = vapply(lv, function(l) sum(x[i] == l, na.rm = TRUE), 0, USE.NAMES = FALSE))
    }
    out <- do.call(rbind, lapply(groups, one))
    smd <- bal$smd_after[bal$variable == v]
    tibble::add_column(out, variable = v, label = p$labels[[v]], .before = 1) |>
      tibble::add_column(smd = if (length(smd)) smd else NA_real_)
  })
  data <- .name_unknown_rows(do.call(rbind, rows), p$unknown)
  gt <- tryCatch({
    dd <- d[, c(vars, ".group"), drop = FALSE]
    for (v in vars) if (p$kinds[[v]] == "categorical") dd[[v]] <- .name_unknown(dd[[v]], p$unknown[[v]])
    dd$.w <- w
    des <- survey::svydesign(ids = ~1, weights = ~.w, data = dd)
    gtsummary::tbl_svysummary(des, by = ".group", include = gtsummary::all_of(vars),
      label = as.list(stats::setNames(p$labels[vars], vars)),
      statistic = list(gtsummary::all_categorical() ~ "{p}%", gtsummary::all_continuous() ~ "{median} ({p25}, {p75})"),
      missing = "no") |>
      # The standardized difference after weighting (the balance table's),
      # which the app's weighted Table 1 lacked (Steve, 2026-12-21).
      gtsummary::modify_table_body(function(b) {
        b$smd <- ifelse(b$row_type == "label", sprintf("%.2f", bal$smd_after[match(b$variable, bal$variable)]), NA)
        b$smd[b$smd == "NA"] <- NA
        b
      }) |>
      gtsummary::modify_header(smd = "**SMD after weighting**")
  }, error = function(e) NULL)
  list(data = data, gt = gt)
}

#' Weight and propensity-score overlap plots (pathway B diagnostics)
#' @param fit from [an_iptw()]
#' @return a list of ggplots: `weights` (density of stabilized weights by
#'   arm) and `overlap` (propensity-score density by arm)
#' @keywords internal
an_weight_plots <- function(fit) {
  d <- data.frame(group = fit$data$.group, w = fit$w$weights, ps = fit$w$ps)
  base <- ggplot2::theme_minimal(base_size = 11)
  # Densities, not histograms: a histogram bar can hold 1 to 10 patients,
  # which export suppression would have to hide (plan M5 constraint).
  list(
    weights = ggplot2::ggplot(d, ggplot2::aes(x = w, fill = group)) +
      ggplot2::geom_density(alpha = 0.5, colour = NA) +
      ggplot2::labs(x = "Stabilized weight", y = "Density", fill = NULL) + base +
      ggplot2::theme(legend.position = "bottom"),
    overlap = ggplot2::ggplot(d, ggplot2::aes(x = ps, fill = group)) +
      ggplot2::geom_density(alpha = 0.5, colour = NA) +
      ggplot2::scale_x_continuous(limits = c(0, 1)) +
      ggplot2::labs(x = "Propensity score (chance of treatment)", y = "Density", fill = NULL) + base +
      ggplot2::theme(legend.position = "bottom")
  )
}
