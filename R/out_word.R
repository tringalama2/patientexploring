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
  doc <- par(doc, "Cohort flow", "heading 2")
  fl <- if (exact_counts) results$flow else out_suppress_flow(results$flow)
  doc <- officer::body_add_gg(doc, out_flow(fl), width = 6.5, height = 0.8 + 0.9 * nrow(fl))
  doc <- par(doc, "Table 1. Characteristics by exposure group", "heading 2")
  doc <- flextable::body_add_flextable(doc, .ft(out_table1(results$table1, exact_counts)))
  if (!exact_counts) doc <- par(doc, PE_SECONDARY_NOTE)
  doc <- par(doc, "Table 2. Association with the outcome", "heading 2")
  doc <- flextable::body_add_flextable(doc, .ft(out_regression(results$model, exact_counts)))
  if (!is.null(results$model$p_trend) && !is.na(results$model$p_trend)) {
    doc <- par(doc, sprintf("p for linear trend across admission years: %s", .fmt_p(results$model$p_trend)))
  }
  if (identical(results$model$se_type, "cluster (patient)")) doc <- par(doc, "Standard errors are clustered by patient.")
  doc <- par(doc, "Sensitivity analysis: the other diagnosis rule", "heading 2")
  doc <- flextable::body_add_flextable(doc, .ft(out_sensitivity(results$sensitivity, exact_counts)))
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
  tabs <- if (tte) {
    list(
      table1 = out_table1(results$table1, exact_counts),
      table1_weighted = out_table1_weighted(results$table1_weighted, results$table1$groups, exact_counts),
      balance = out_balance(results$balance),
      effect = out_effect(results$effect, exact_counts),
      protocol = results$protocol,
      flow = out_flow_table(results$flow, exact_counts),
      sensitivity = out_sensitivity_tte(results$sensitivity, exact_counts),
      feasibility = results$feasibility[c("check", "status", "message")]
    )
  } else {
    list(
      table1 = out_table1(results$table1, exact_counts),
      regression = out_regression(results$model, exact_counts),
      flow = out_flow_table(results$flow, exact_counts),
      sensitivity = out_sensitivity(results$sensitivity, exact_counts),
      feasibility = results$feasibility[c("check", "status", "message")]
    )
  }
  for (n in names(tabs)) .bundle_check(tabs[[n]], n)
  paths <- character(0)
  for (n in names(tabs)) {
    f <- file.path(dir, paste0(n, ".csv"))
    utils::write.csv(tabs[[n]], f, row.names = FALSE, na = "")
    if (exact_counts) writeLines(c(paste("#", PE_EXACT_WARNING), readLines(f)), f)
    paths <- c(paths, f)
  }
  for (n in names(results$plots %||% list())) {
    f <- file.path(dir, paste0(n, ".png"))
    ggplot2::ggsave(f, results$plots[[n]], width = 6.5, height = 4.5, dpi = 300, bg = "white")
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
  doc <- par(doc, "Protocol: target trial and emulation", "heading 2")
  doc <- tab(doc, results$protocol)
  doc <- par(doc, "Cohort flow", "heading 2")
  fl <- if (exact_counts) results$flow else out_suppress_flow(results$flow)
  doc <- officer::body_add_gg(doc, out_flow(fl), width = 6.5, height = 0.8 + 0.9 * nrow(fl))
  doc <- par(doc, "Table 1. Characteristics by strategy, before weighting", "heading 2")
  doc <- tab(doc, out_table1(results$table1, exact_counts))
  if (!exact_counts) doc <- par(doc, PE_SECONDARY_NOTE)
  doc <- par(doc, "Table 1b. Characteristics by strategy, after weighting (percentages and medians only)", "heading 2")
  doc <- tab(doc, out_table1_weighted(results$table1_weighted, results$table1$groups, exact_counts))
  tx <- out_effect_text(results, lib_load(), exact_counts)
  doc <- par(doc, paste("Table 2.", tx$title), "heading 2")
  doc <- tab(doc, out_effect(results$effect, exact_counts))
  for (n in tx$notes) doc <- par(doc, n)
  if (!is.null(results$plots$love)) {
    doc <- par(doc, "Covariate balance before and after weighting", "heading 2")
    doc <- officer::body_add_gg(doc, results$plots$love, width = 6.5, height = 0.6 + 0.3 * max(nrow(results$balance), 4))
    doc <- par(doc, "Diagnostics: propensity score overlap and weights", "heading 2")
    doc <- officer::body_add_gg(doc, results$plots$overlap, width = 6.5, height = 3.5)
    doc <- officer::body_add_gg(doc, results$plots$weights, width = 6.5, height = 3.5)
  }
  doc <- par(doc, "Sensitivity analyses", "heading 2")
  doc <- tab(doc, out_sensitivity_tte(results$sensitivity, exact_counts))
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
