# Table 1 by exposure group (design spec 7.2, dev spec 7): n (%), median
# [IQR], missingness and SMD. `data` is the exportable long form that
# out_suppress() works on; `gt` is the on-screen/Word table.

.t1_rows <- function(x, kind, g_name) {
  miss <- sum(is.na(x))
  base <- function(level, n, pct, med = NA_real_, q1 = NA_real_, q3 = NA_real_) {
    tibble::tibble(level = level, group = g_name, n = as.numeric(n), pct = pct,
      median = med, q1 = q1, q3 = q3, missing = as.numeric(miss))
  }
  if (kind == "continuous") {
    q <- if (all(is.na(x))) rep(NA_real_, 3) else stats::quantile(x, c(0.5, 0.25, 0.75), na.rm = TRUE, names = FALSE)
    out <- base("", sum(!is.na(x)), NA_real_, q[1], q[2], q[3])
    out$denom <- NA_real_
    return(out)
  }
  if (kind == "binary") {
    n <- sum(x %in% TRUE)
    d <- sum(!is.na(x))
    out <- base("Yes", n, if (d) 100 * n / d else NA_real_)
    out$denom <- as.numeric(d)
    return(out)
  }
  NULL # categorical handled by caller (needs the overall level set)
}

.t1_smd <- function(x, g) {
  ok <- !is.na(x) & !is.na(g)
  g <- droplevels(g[ok]); x <- x[ok]
  if (nlevels(g) < 2) return(NA_real_)
  if (is.logical(x)) x <- factor(x, c(FALSE, TRUE))
  r <- tryCatch(smd::smd(x, g, gref = 1)$estimate, error = function(e) NA_real_)
  if (all(is.na(r))) NA_real_ else max(abs(r), na.rm = TRUE)
}

# p for trend of a yes/no row across admission years (plan M6, opt-in): the
# Cochran-Armitage test; when a patient can appear more than once, a logistic
# trend with standard errors clustered by patient instead.
.t1_trend <- function(x, d, study) {
  ok <- !is.na(x) & !is.na(d$admission_year) & d$admission_year != "Unknown"
  x <- x[ok]
  yr <- as.numeric(as.character(d$admission_year[ok]))
  if (length(unique(yr)) < 3 || length(unique(x)) < 2) return(NA_real_)
  if (identical(study$unit, "all_admissions")) {
    f <- .an_fit(x ~ yr, data.frame(x = x, yr = yr, patient_id = d$patient_id[ok]), stats::binomial(), TRUE)
    return(unname(f$ct["yr", 4]))
  }
  n <- table(yr)
  suppressWarnings(stats::prop.trend.test(as.vector(tapply(x, yr, sum)), as.vector(n), as.numeric(names(n)))$p.value)
}

#' Table 1
#' @param df from [build_analytic()]`$data`
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @return a `pe_table1` list: `data` (variable, label, level, group, n,
#'   pct, median, q1, q3, missing, smd, p_trend), `trend` (p for trend asked for), `gt` (gtsummary; NULL for an
#'   empty cohort), `groups`,
#'   `n_by_group` (named: Overall and each group), `smd_max`
#' @keywords internal
an_table1 <- function(df, study, lib) {
  p <- an_prepare(df, study, lib)
  d <- p$df
  vars <- c(p$covariates, p$describe, p$outcome)
  groups <- c("Overall", p$groups)
  idx <- lapply(groups, function(gn) if (gn == "Overall") rep(TRUE, nrow(d)) else d$.group %in% gn)
  names(idx) <- groups

  trend <- isTRUE(study$report$trend) && identical(p$exposure, "admission_year")
  rows <- lapply(vars, function(v) {
    kind <- p$kinds[[v]]
    x <- d[[v]]
    out <- if (kind == "categorical") {
      lv <- names(sort(table(x), decreasing = TRUE))
      nat <- intersect(as.character(unlist(p$levels[[v]])), lv)
      lv <- c(nat, setdiff(lv, c(nat, "Unknown")), intersect("Unknown", lv))
      do.call(rbind, lapply(groups, function(gn) {
        xs <- x[idx[[gn]]]
        n <- vapply(lv, function(l) sum(xs == l), 0)
        tibble::tibble(level = lv, group = gn, n = as.numeric(n),
          pct = if (length(xs)) 100 * n / length(xs) else NA_real_,
          median = NA_real_, q1 = NA_real_, q3 = NA_real_, missing = 0, denom = NA_real_)
      }))
    } else {
      do.call(rbind, lapply(groups, function(gn) .t1_rows(x[idx[[gn]]], kind, gn)))
    }
    smd <- if (length(p$groups) && v != p$outcome) .t1_smd(x, d$.group) else NA_real_
    tibble::add_column(out, variable = v, label = p$labels[[v]], .before = 1) |>
      tibble::add_column(smd = smd, p_trend = if (trend && kind == "binary") .t1_trend(x, d, study) else NA_real_)
  })
  data <- .name_unknown_rows(do.call(rbind, rows), p$unknown)
  structure(list(
    data = data, gt = .t1_gt(p, vars, data, trend), trend = trend, groups = p$groups,
    n_by_group = vapply(idx, sum, 0),
    smd_max = if (all(is.na(data$smd))) NA_real_ else max(data$smd, na.rm = TRUE)
  ), class = "pe_table1")
}

.t1_gt <- function(p, vars, data, trend = FALSE) {
  d <- p$df[c(vars, if (length(p$groups)) ".group")]
  if (!nrow(d)) return(NULL) # empty cohort: the flow explains why
  for (v in vars[lengths(p$levels[vars]) > 0]) d[[v]] <- factor(d[[v]], .level_order(d[[v]], p$levels[[v]]))
  for (v in vars[vars %in% names(p$unknown)]) if (p$kinds[[v]] == "categorical") d[[v]] <- .name_unknown(d[[v]], p$unknown[[v]])
  type <- lapply(vars, function(v) {
    stats::as.formula(sprintf("`%s` ~ '%s'", v, c(continuous = "continuous", binary = "dichotomous",
      categorical = "categorical")[[p$kinds[[v]]]]))
  })
  label <- lapply(vars, function(v) stats::as.formula(sprintf("`%s` ~ %s", v, deparse(p$labels[[v]]))))
  tb <- gtsummary::tbl_summary(
    d, by = if (length(p$groups)) ".group", type = type, label = label, missing = "ifany",
    missing_text = "Missing",
    statistic = list(gtsummary::all_continuous() ~ "{median} [{p25}, {p75}]")
  )
  if (length(p$groups)) {
    tb <- gtsummary::add_overall(tb)
    smd <- unique(data[c("variable", "smd")])
    tb <- gtsummary::modify_table_body(tb, function(b) {
      b$smd <- ifelse(b$row_type == "label", sprintf("%.2f", smd$smd[match(b$variable, smd$variable)]), NA)
      b$smd[b$smd == "NA"] <- NA
      b
    })
    tb <- gtsummary::modify_header(tb, smd = "**SMD**")
    if (trend) {
      tr <- unique(data[c("variable", "p_trend")])
      tb <- gtsummary::modify_table_body(tb, function(b) {
        b$p_trend <- ifelse(b$row_type == "label", .fmt_p(tr$p_trend[match(b$variable, tr$variable)]), NA)
        b$p_trend[b$p_trend == ""] <- NA
        b
      })
      tb <- gtsummary::modify_header(tb, p_trend = "**p for trend**")
    }
  }
  tb
}
