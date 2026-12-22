# The Word file and the export bundle (design spec 7.6; dev spec 8). Every
# table goes through out_table1()/out_regression()/... so the Word file and
# the CSVs carry the same (suppressed) numbers.

PE_EXACT_WARNING <- "Contains exact counts under 11. Check your IRB's small-cell rules before sharing."

.ft <- function(df) {
  ft <- flextable::flextable(df)
  ft <- flextable::fontsize(ft, size = 9, part = "all")
  flextable::autofit(ft)
}

#' Write the results as a Word document
#' @param results a `pe_results`
#' @param path the .docx to write
#' @param exact_counts TRUE to skip small-cell suppression (adds a warning line)
#' @return `path`, invisibly
#' @keywords internal
out_word <- function(results, path, exact_counts = FALSE) {
  if (identical(results$study$pathway, "tte")) return(.out_word_tte(results, path, exact_counts))
  doc <- officer::read_docx()
  par <- function(d, txt, style = "Normal") officer::body_add_par(d, txt, style = style)
  if (exact_counts) doc <- par(doc, PE_EXACT_WARNING)
  doc <- par(doc, if (nzchar(results$study$title %||% "")) results$study$title else "Study results", "heading 1")
  doc <- par(doc, "Methods", "heading 2")
  for (p in strsplit(results$methods, "\n\n", fixed = TRUE)[[1]]) doc <- par(doc, trimws(p))
  doc <- .word_items(doc, results, exact_counts)
  notes <- results$feasibility[results$feasibility$status != "pass", ]
  doc <- par(doc, "Checks and cautions", "heading 2")
  if (nrow(notes)) for (m in notes$message) doc <- par(doc, paste("-", m)) else doc <- par(doc, "All feasibility checks passed.")
  if (length(results$warnings)) {
    doc <- par(doc, "- The model reported a fitting problem, so estimates may be unstable. Consider fewer covariates.")
  }
  draft <- results$codesets$title[results$codesets$draft]
  if (length(draft)) doc <- par(doc, paste("Uses unreviewed code sets (DRAFT):", paste(draft, collapse = "; ")))
  print(doc, target = path)
  invisible(path)
}

# The year trend's p value, withheld like Table 1's: with a cell of 1 to 10
# behind it, the test can be inverted.
.trend_note <- function(model, exact_counts) {
  if (is.null(model$p_trend) || is.na(model$p_trend)) return(NULL)
  if (!exact_counts && any(.sup_small(model$table$min_cell, PE_SMALL_CELL_MAX), na.rm = TRUE)) return(NULL)
  sprintf("p for linear trend across admission years: %s", .fmt_p(model$p_trend))
}

# Every numbered table and figure, in the order of out_result_items(), title
# above and footnotes beneath; the supplement (eTables, eFigures) last.
.word_items <- function(doc, results, exact_counts) {
  par <- function(d, txt, style = "Normal") officer::body_add_par(d, txt, style = style)
  items <- out_result_items(results, lib_load(), exact_counts)
  full <- results$table1$n_by_group
  fl <- if (exact_counts) results$flow else out_suppress_flow(results$flow, full = full[["Overall"]])
  fg <- if (exact_counts) results$flow_groups else out_suppress_groups(results$flow_groups, utils::tail(fl$n_units, 1), full = full)
  flow_gg <- out_flow(fl, fg)
  dur <- .is_duration(results$study)
  results$plots <- .export_plots(results, exact_counts)
  tte <- identical(results$study$pathway, "tte")
  m <- results$model
  extra <- list(
    table1 = if (!exact_counts) PE_SECONDARY_NOTE,
    flow = if (any(.flow_hidden(fg) == "secondary")) PE_SECONDARY_NOTE,
    followed = if (dur && any(out_followed(results$effect, exact_counts, full) == PE_SECONDARY_MARK)) PE_SECONDARY_NOTE,
    sensitivity = if (!exact_counts && (any(.near_all(results$sensitivity$n, full)) || (dur && any(.out_sens(results, FALSE, full)$Events == PE_SECONDARY_MARK)))) PE_SECONDARY_NOTE,
    effect = if (dur && any(out_effect(results$effect, exact_counts, full) == PE_SECONDARY_MARK)) PE_SECONDARY_NOTE else if (tte && !dur && !exact_counts && any(.near_full(results$effect$arms$n, results$effect$arms$arm, full))) PE_SECONDARY_NOTE,
    regression = c(
      .trend_note(m, exact_counts),
      if (identical(m$se_type, "cluster (patient)")) "Standard errors are clustered by patient."))
  supp_started <- FALSE
  for (it in items) {
    if (it$supplement && !supp_started) {
      doc <- par(doc, "Supplement", "heading 1")
      supp_started <- TRUE
    }
    content <- switch(it$key,
      flow = list(gg = flow_gg, h = attr(flow_gg, "height_in")),
      table1 = out_table1(results$table1, exact_counts),
      table1w = out_table1_weighted(results$table1_weighted, results$table1$groups, exact_counts),
      love = if (!is.null(results$plots$love)) list(gg = results$plots$love, h = 0.6 + 0.3 * max(nrow(results$balance %||% data.frame()), 4)),
      effect = out_effect(results$effect, exact_counts, full),
      regression = out_regression(results$model, exact_counts),
      risk_curve = if (!is.null(results$plots$risk_curve)) list(gg = results$plots$risk_curve, h = 3.8),
      followed = out_followed(results$effect, exact_counts, full),
      sensitivity = if (tte) .out_sens(results, exact_counts, full) else out_sensitivity(results$sensitivity, exact_counts, full),
      protocol = results$protocol,
      definitions = out_definitions(results$definitions, exact_counts),
      balance = out_balance(results$balance),
      overlap = if (!is.null(results$plots$overlap)) list(gg = results$plots$overlap, h = 3.5),
      weights = if (!is.null(results$plots$weights)) list(gg = results$plots$weights, h = 3.5))
    if (is.null(content) || (is.data.frame(content) && !nrow(content))) next
    doc <- par(doc, .item_heading(it), "heading 2")
    doc <- if (is.data.frame(content)) flextable::body_add_flextable(doc, .ft(content)) else
      officer::body_add_gg(doc, content$gg, width = PE_FLOW_WIDTH_IN, height = content$h)
    for (n in c(it$notes, extra[[it$key]])) doc <- par(doc, n)
  }
  doc
}

.bundle_check <- function(df, name) {
  bad <- intersect(names(df), c("patient_id", "encounter_id", "unit_id", "t0", "hospital_admission_id"))
  dates <- names(df)[vapply(df, inherits, TRUE, c("Date", "POSIXt"))]
  if (length(bad) || length(dates)) {
    stop(sprintf("Refusing to export %s: it has patient-level columns (%s).", name,
      paste(c(bad, dates), collapse = ", ")), call. = FALSE)
  }
  df
}

#' Write the export bundle: Word file, CSVs, study file, SQL and versions
#' @param results a `pe_results`
#' @param dir folder to write into (created if needed)
#' @param exact_counts TRUE to skip small-cell suppression
#' @return the paths written, invisibly
#' @keywords internal
out_bundle <- function(results, dir, exact_counts = FALSE) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  tte <- identical(results$study$pathway, "tte")
  full <- results$table1$n_by_group
  dur <- .is_duration(results$study)
  tabs <- if (dur) {
    list(
      table1 = out_table1(results$table1, exact_counts),
      effect = out_effect(results$effect, exact_counts, full),
      followed = out_followed(results$effect, exact_counts, full),
      protocol = results$protocol,
      flow = out_flow_table(results$flow, exact_counts, results$flow_groups, full),
      sensitivity = .out_sens(results, exact_counts, full),
      feasibility = results$feasibility[c("check", "status", "message")]
    )
  } else if (tte) {
    list(
      table1 = out_table1(results$table1, exact_counts),
      table1_weighted = out_table1_weighted(results$table1_weighted, results$table1$groups, exact_counts),
      balance = out_balance(results$balance),
      effect = out_effect(results$effect, exact_counts, full),
      protocol = results$protocol,
      flow = out_flow_table(results$flow, exact_counts, results$flow_groups, full),
      sensitivity = out_sensitivity_tte(results$sensitivity, exact_counts, full),
      feasibility = results$feasibility[c("check", "status", "message")]
    )
  } else {
    list(
      table1 = out_table1(results$table1, exact_counts),
      regression = out_regression(results$model, exact_counts),
      flow = out_flow_table(results$flow, exact_counts, results$flow_groups, full),
      sensitivity = out_sensitivity(results$sensitivity, exact_counts, full),
      feasibility = results$feasibility[c("check", "status", "message")]
    )
  }
  tabs$definitions <- out_definitions(results$definitions, exact_counts)
  for (n in names(tabs)) .bundle_check(tabs[[n]], n)
  paths <- character(0)
  for (n in names(tabs)) {
    f <- file.path(dir, paste0(n, ".csv"))
    utils::write.csv(tabs[[n]], f, row.names = FALSE, na = "")
    if (exact_counts) writeLines(c(paste("#", PE_EXACT_WARNING), readLines(f)), f)
    paths <- c(paths, f)
  }
  plots <- .export_plots(results, exact_counts)
  for (n in names(plots)) {
    f <- file.path(dir, paste0(n, ".png"))
    ggplot2::ggsave(f, plots[[n]], width = 6.5, height = 4.5, dpi = 300, bg = "white")
    paths <- c(paths, f)
  }
  paths <- c(paths, out_word(results, file.path(dir, "results.docx"), exact_counts))
  paths <- c(paths, study_write(results$study, file.path(dir, "study.json")))
  sqlf <- file.path(dir, "study.sql")
  writeLines(paste0("-- ", names(results$sql), "\n", unname(results$sql), ";\n"), sqlf)
  pk <- c("duckdb", "gtsummary", "smd", "sandwich", "lmtest", "officer", "flextable", "ggplot2",
    if (tte) c("WeightIt", "cobalt", "marginaleffects", "survey"))
  versions <- list(
    app = .pe_version(), r = paste(R.version$major, R.version$minor, sep = "."),
    packages = as.list(stats::setNames(vapply(pk, function(p) as.character(utils::packageVersion(p)), ""), pk)),
    codesets = lapply(seq_len(nrow(results$codesets)), function(i) as.list(results$codesets[i, ])),
    exact_counts = exact_counts
  )
  vf <- file.path(dir, "versions.json")
  writeLines(jsonlite::toJSON(versions, auto_unbox = TRUE, pretty = TRUE), vf)
  invisible(c(paths, sqlf, vf))
}

# Pathway B Word file: protocol first, then the weighted results with
# absolute risks before relative measures (Fourati et al. 2026).
.out_word_tte <- function(results, path, exact_counts) {
  doc <- officer::read_docx()
  par <- function(d, txt, style = "Normal") officer::body_add_par(d, txt, style = style)
  tab <- function(d, df) flextable::body_add_flextable(d, .ft(df))
  if (exact_counts) doc <- par(doc, PE_EXACT_WARNING)
  doc <- par(doc, if (nzchar(results$study$title %||% "")) results$study$title else "Study results", "heading 1")
  doc <- par(doc, "Methods", "heading 2")
  for (p in strsplit(results$methods, "\n\n", fixed = TRUE)[[1]]) doc <- par(doc, trimws(p))
  doc <- .word_items(doc, results, exact_counts)
  notes <- results$feasibility[results$feasibility$status != "pass", ]
  doc <- par(doc, "Checks and cautions", "heading 2")
  if (nrow(notes)) for (m in notes$message) doc <- par(doc, paste("-", m)) else doc <- par(doc, "All feasibility checks passed.")
  if (length(results$warnings)) {
    doc <- par(doc, "- The propensity score model reported a fitting problem (some patients were almost certain to be treated or not), so the weights may be unstable.")
  }
  draft <- results$codesets$title[results$codesets$draft]
  if (length(draft)) doc <- par(doc, paste("Uses unreviewed code sets (DRAFT):", paste(draft, collapse = "; ")))
  print(doc, target = path)
  invisible(path)
}
