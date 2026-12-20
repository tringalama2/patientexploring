# Export-ready tables (dev spec 8): plain data frames of formatted text,
# small cells suppressed unless the resident turned that off. Used by the
# Word file and the CSV bundle alike, so both always agree.

.fmt_est <- function(e, lo, hi) ifelse(is.na(e), "", sprintf("%.2f (%.2f to %.2f)", e, lo, hi))
.fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
.fmt_n <- function(n, exact) {
  ifelse(is.na(n), "", ifelse(!exact & n >= 1 & n <= PE_SMALL_CELL_MAX, sprintf("<%d", PE_SMALL_CELL_MAX + 1L),
    format(n, big.mark = ",", trim = TRUE, scientific = FALSE)))
}

#' Table 1 as a wide text table for export
#' @param t1 a `pe_table1`
#' @param exact_counts TRUE to skip suppression
#' @return a data.frame: Characteristic, one column per group, SMD
#' @keywords internal
out_table1 <- function(t1, exact_counts = FALSE) {
  d <- t1$data
  d <- if (exact_counts) {
    d$n <- format(d$n, trim = TRUE, scientific = FALSE); d$missing <- format(d$missing, trim = TRUE); d
  } else out_suppress(d)
  cell <- ifelse(d$level == "",
    ifelse(is.na(d$median), "", sprintf("%s [%s, %s]", signif(d$median, 4), signif(d$q1, 4), signif(d$q3, 4))),
    ifelse(is.na(d$pct), d$n, sprintf("%s (%.1f%%)", d$n, d$pct)))
  d$row <- ifelse(d$level == "" | d$level == "Yes", d$label, paste0("    ", d$level))
  groups <- c("Overall", t1$groups)
  vars <- unique(d$variable)
  rows <- lapply(vars, function(v) {
    dv <- d[d$variable == v, ]
    cat_var <- !all(dv$level %in% c("", "Yes"))
    lv <- unique(dv$row)
    body <- do.call(rbind, lapply(lv, function(r) {
      vals <- lapply(groups, function(g) {
        k <- which(dv$row == r & dv$group == g); if (length(k)) cell[d$variable == v][k] else ""
      })
      data.frame(Characteristic = r, stats::setNames(vals, groups), SMD = "", check.names = FALSE)
    }))
    smd <- unique(dv$smd)
    head <- if (cat_var) data.frame(Characteristic = dv$label[1], stats::setNames(as.list(rep("", length(groups))), groups),
      SMD = "", check.names = FALSE)
    out <- rbind(head, body)
    out$SMD[1] <- if (is.na(smd[1])) "" else sprintf("%.2f", smd[1])
    out
  })
  out <- do.call(rbind, rows)
  if (!length(t1$groups)) out$SMD <- NULL
  rownames(out) <- NULL
  out
}

#' Regression table for export
#' @param model a `pe_model`
#' @return a data.frame
#' @keywords internal
out_regression <- function(model) {
  t <- model$table
  if (is.null(t)) return(data.frame(Note = model$reason %||% "No model was fitted."))
  m <- model$measure %||% "Estimate"
  out <- data.frame(t$label,
    .fmt_est(t$estimate_unadj, t$conf_low_unadj, t$conf_high_unadj), .fmt_p(t$p_unadj),
    .fmt_est(t$estimate_adj, t$conf_low_adj, t$conf_high_adj), .fmt_p(t$p_adj))
  names(out) <- c("Comparison", paste("Unadjusted", m, "(95% CI)"), "p", paste("Adjusted", m, "(95% CI)"), "p (adjusted)")
  out
}

#' Sensitivity table for export
#' @param sens `pe_results$sensitivity`
#' @param exact_counts TRUE to skip suppression
#' @keywords internal
out_sensitivity <- function(sens, exact_counts = FALSE) {
  data.frame(Analysis = sens$analysis, `Cohort rule` = sens$rule, Comparison = ifelse(is.na(sens$label), "", sens$label),
    Admissions = .fmt_n(sens$n, exact_counts), Events = .fmt_n(sens$events, exact_counts),
    `Adjusted estimate (95% CI)` = .fmt_est(sens$estimate, sens$conf_low, sens$conf_high), Note = sens$note,
    check.names = FALSE)
}

#' Flow table for export
#' @param flow `pe_results$flow`
#' @param exact_counts TRUE to skip suppression
#' @keywords internal
out_flow_table <- function(flow, exact_counts = FALSE) {
  f <- if (exact_counts) flow else out_suppress_flow(flow)
  data.frame(Step = f$step, Admissions = .fmt_n(f$n_units, TRUE), Patients = .fmt_n(f$n_patients, TRUE),
    check.names = FALSE) |>
    (\(x) { x$Admissions[is.na(f$n_units)] <- "<11"; x$Patients[is.na(f$n_patients)] <- "<11"; x })()
}
