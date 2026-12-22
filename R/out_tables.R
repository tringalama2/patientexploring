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
  # p for trend (plan M6): withheld when a cell of 1 to 10 sits behind it,
  # since the test can be inverted to recover it.
  if (isTRUE(t1$trend)) rows <- lapply(seq_along(vars), function(i) {
    raw <- t1$data[t1$data$variable == vars[i] & t1$data$group != "Overall", ]
    pt <- raw$p_trend[1]
    small <- !exact_counts && any(.sup_small(c(raw$n, raw$denom - raw$n), PE_SMALL_CELL_MAX), na.rm = TRUE)
    out <- rows[[i]]
    out$`p for trend` <- ""
    out$`p for trend`[1] <- if (is.na(pt)) "" else if (small) PE_SECONDARY_MARK else .fmt_p(pt)
    out
  })
  nrow_n <- data.frame(Characteristic = "N", stats::setNames(as.list(.fmt_n(t1$n_by_group[groups], exact_counts)), groups),
    SMD = "", check.names = FALSE)
  if (isTRUE(t1$trend)) nrow_n$`p for trend` <- ""
  out <- do.call(rbind, c(list(nrow_n), rows))
  if (!length(t1$groups)) out$SMD <- NULL
  rownames(out) <- NULL
  out
}

# Why an estimate is withheld (final review, findings 1 and 5): a 0 cell
# makes it infinite or zero; a cell of 1 to 10 lets it be inverted.
.est_note <- function(min_cell, exact_counts) {
  ifelse(is.na(min_cell), "",
    ifelse(min_cell == 0, "Not estimated: no patients with (or without) the outcome in this group or the comparison group.",
      ifelse(!exact_counts & .sup_small(min_cell, PE_SMALL_CELL_MAX),
        "Not shown: fewer than 11 patients with or without the outcome in this group or the comparison group.", "")))
}

#' Regression table for export
#' @param model a `pe_model`
#' @param exact_counts TRUE to show estimates resting on small cells (screen)
#' @return a data.frame
#' @keywords internal
out_regression <- function(model, exact_counts = FALSE) {
  t <- model$table
  if (is.null(t)) return(data.frame(Note = model$reason %||% "No model was fitted."))
  m <- model$measure %||% "Estimate"
  note <- .est_note(if ("min_cell" %in% names(t)) t$min_cell else rep(NA_real_, nrow(t)), exact_counts)
  keep <- note == ""
  out <- data.frame(t$label,
    ifelse(keep, .fmt_est(t$estimate_unadj, t$conf_low_unadj, t$conf_high_unadj), ""), ifelse(keep, .fmt_p(t$p_unadj), ""),
    ifelse(keep, .fmt_est(t$estimate_adj, t$conf_low_adj, t$conf_high_adj), ""), ifelse(keep, .fmt_p(t$p_adj), ""), note)
  names(out) <- c("Comparison", paste("Unadjusted", m, "(95% CI)"), "p", paste("Adjusted", m, "(95% CI)"), "p (adjusted)", "Note")
  # The mean difference in days (plan M6): its own lines, so both measures
  # move to the first column.
  md <- model$mean_difference
  if (!is.null(md)) {
    md <- out_regression(list(table = md, measure = m), exact_counts)
    md$Comparison <- paste("Difference in means, days:", md$Comparison)
    out$Comparison <- paste0(m, ": ", out$Comparison)
    out <- rbind(out, md)
    names(out)[c(2, 4)] <- c("Unadjusted estimate (95% CI)", "Adjusted estimate (95% CI)")
  }
  out
}

# TRUE where an analysed count is 1 to 10 below Table 1's overall N.
.near_all <- function(n, full) .near_full(n, rep("Overall", length(n)), full)

#' Sensitivity table for export
#' @param sens `pe_results$sensitivity`
#' @param exact_counts TRUE to skip suppression
#' @param full Table 1's N per group, as in [out_suppress_groups()]
#' @keywords internal
out_sensitivity <- function(sens, exact_counts = FALSE, full = NULL) {
  adm <- .fmt_n(sens$n, exact_counts)
  ev <- .fmt_n(sens$events, exact_counts)
  if (!exact_counts) {
    # nested cohorts: a difference of 1 to 10 from the main row, or
    # non-events of 1 to 10, would reveal a small count (final review, finding 4)
    main <- which(sens$analysis == "Main")[1]
    small <- function(x) .sup_small(x, PE_SMALL_CELL_MAX)
    d_n <- small(abs(sens$n - sens$n[main])); d_e <- small(abs(sens$events - sens$events[main]))
    adm[(d_n | .near_all(sens$n, full)) & adm != "<11"] <- PE_SECONDARY_MARK
    ev[(d_n | d_e | small(sens$n - sens$events)) & adm != "<11" & ev != "<11"] <- PE_SECONDARY_MARK
  }
  note <- .est_note(if ("min_cell" %in% names(sens)) sens$min_cell else rep(NA_real_, nrow(sens)), exact_counts)
  out <- data.frame(Analysis = sens$analysis, `Diagnosis rule` = sens$rule, Comparison = ifelse(is.na(sens$label), "", sens$label),
    Admissions = adm, Events = ev,
    `Adjusted estimate (95% CI)` = ifelse(note == "", .fmt_est(sens$estimate, sens$conf_low, sens$conf_high), ""),
    Note = ifelse(note == "", sens$note, note), check.names = FALSE)
  # more than the diagnosis rule varies when a lab or a readmission is the outcome
  if (any(sens$rule %in% c(PE_SENS_GAPS, PE_SENS_POSITION))) names(out)[2] <- "What was analysed"
  out
}

#' Flow table for export
#' @param flow `pe_results$flow`
#' @param exact_counts TRUE to skip suppression
#' @param groups `pe_results$flow_groups`
#' @param full Table 1's N per group, as in [out_suppress_groups()]
#' @keywords internal
out_flow_table <- function(flow, exact_counts = FALSE, groups = NULL, full = NULL) {
  f <- if (exact_counts) flow else out_suppress_flow(flow, full = full[["Overall"]])
  reason <- gsub("\n", "; ", if ("reason" %in% names(f)) f$reason else rep("", nrow(f)), fixed = TRUE)
  out <- data.frame(Step = f$step, Admissions = .fmt_n(f$n_units, TRUE), Patients = .fmt_n(f$n_patients, TRUE),
    `Reason excluded at this step` = reason, check.names = FALSE) |>
    (\(x) { x$Admissions[is.na(f$n_units)] <- "<11"; x$Patients[is.na(f$n_patients)] <- "<11"; x })()
  g <- if (exact_counts) groups else out_suppress_groups(groups, utils::tail(f$n_units, 1), full = full)
  if (!is.null(g) && nrow(g) > 1) {
    adm <- .fmt_n(g$n, TRUE)
    adm[is.na(g$n)] <- ifelse(.flow_hidden(g)[is.na(g$n)] == "secondary", PE_SECONDARY_MARK, "<11")
    out <- rbind(out, data.frame(Step = paste(g$group, "(analysed)"), Admissions = adm, Patients = "",
      `Reason excluded at this step` = "", check.names = FALSE))
  }
  out
}

#' Supplement table of the definitions built in the app, for export
#' @param defs `pe_results$definitions`
#' @inheritParams out_sensitivity
#' @return a data.frame, or NULL when the study has none
#' @keywords internal
out_definitions <- function(defs, exact_counts = FALSE) {
  if (is.null(defs) || !nrow(defs)) return(NULL)
  n <- .fmt_n(defs$patients, exact_counts)
  out <- data.frame(Definition = defs$name, `Used as` = defs$use, Meaning = defs$definition,
    `Drugs matched in the download` = ifelse(is.na(defs$drugs), "", defs$drugs),
    `Patients with a matching order` = n, check.names = FALSE)
  if ("lab" %in% defs[["kind"]]) names(out)[4:5] <- c("Drugs or labs matched in the download", "Patients with a matching order or usable result")
  out
}
