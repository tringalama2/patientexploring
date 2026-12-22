# Numbered, titled results in the order a paper presents them (Steve,
# 2026-12-21). Conventions, following AMA style (11th ed.) and the TARGET
# statement for target trial emulation (2025):
# - tables and figures are numbered separately, in the order a reader meets
#   them, each with a short descriptive title in title case; table titles go
#   above the table and footnotes beneath it; figure legends go beneath the
#   figure;
# - pathway B follows TARGET items 8, 9, 12-13 and 14: flow, baseline
#   characteristics before and after weighting, outcomes (absolute risks
#   first, then the risk difference and ratio), sensitivity analyses;
# - diagnostics of the weights and the protocol table go in the supplement
#   (eTable/eFigure numbering, as JAMA journals do).
# The screen and the Word export both read this list, so their numbering
# always agrees.

# What the second analyses of plan M8 part 2 are for, when the study has them.
.extra_sens_notes <- function(rows) {
  c(if (PE_SENS_GAPS %in% rows) help_text("results.gaps"), if (PE_SENS_POSITION %in% rows) help_text("results.position"))
}

#' The numbered results of a study
#' @param results a `pe_results`
#' @param lib from [lib_load()]
#' @param exact_counts as for the export tables
#' @return a list of items, each a list: `key` (which output), `label`
#'   (e.g. "Table 1"), `title`, `notes` (character, shown beneath), `short`
#'   (tab name), `supplement` (logical)
#' @keywords internal
out_result_items <- function(results, lib, exact_counts = FALSE) {
  lib <- lib_for_study(results$study, lib)
  study <- results$study
  tte <- identical(study$pathway, "tte")
  tc <- function(x) tools::toTitleCase(x)
  item <- function(key, label, title, notes = character(0), short = label, supplement = FALSE) {
    list(key = key, label = label, title = title, notes = notes, short = short, supplement = supplement)
  }
  hidden <- if (!exact_counts) sprintf("Counts of 1 to %d are shown as <%d.", PE_SMALL_CELL_MAX, PE_SMALL_CELL_MAX + 1L) else character(0)
  flow <- item("flow", "Figure 1", "Selection of the Study Cohort",
    c(paste("Boxes on the left give the admissions and patients remaining after each eligibility step; boxes on the right",
      "give the admissions excluded at that step and why. The analysed admissions are split by",
      if (tte) "treatment strategy." else "exposure group, when the exposure has groups."), hidden), short = "Figure 1: Flow")
  smd_note <- "SMD, standardized mean difference; an absolute SMD under 0.10 indicates that the groups are similar on that characteristic."
  # Definitions the investigator built (plan M8), last in the supplement
  defs <- function(n) if (NROW(results$definitions)) list(item("definitions", sprintf("eTable %d", n), "Definitions Built for This Study",
    c("These definitions were made in the app for this study and are not signed off by the PatientExploring Build Team.",
      if (any(!is.na(results$definitions$drugs))) "Drugs and patients are those in the whole download, at any time; drugs ordered for few patients are not named.", hidden),
    supplement = TRUE))
  if (!tte) {
    expo <- .text_label(lib[[study$exposure$variable]]$label)
    outc <- .text_label(lib[[study$outcome$variable]]$label)
    trend <- if (isTRUE(results$table1$trend)) paste0("p for trend across admission years, for yes/no rows only: ",
      if (identical(study$unit, "all_admissions")) "logistic regression on year with standard errors clustered by patient." else "the Cochran-Armitage test.",
      if (!exact_counts) " Withheld where a count of 1 to 10 lies behind it.")
    days <- if (!is.null(results$model$mean_difference)) paste("Differences in means are in days, from a linear model of length of stay.",
      "Length of stay is skewed, so a few long stays can move a mean; the ratio of geometric means is less affected.")
    return(c(list(
      flow,
      item("table1", "Table 1", sprintf("Characteristics of Patients by %s", tc(expo)),
        c("Values are No. (%) for categories and median [IQR] for numbers.", smd_note, trend, hidden), short = "Table 1: Characteristics"),
      item("regression", "Table 2", sprintf("Association of %s With %s", tc(expo), tc(outc)),
        c("Unadjusted and adjusted estimates with 95% CIs; the adjusted model includes the covariates listed in the methods.",
          days, "CI, confidence interval."), short = "Table 2: Association"),
      item("sensitivity", "Table 3", if (length(.extra_sens_notes(results$sensitivity$rule))) "Sensitivity Analyses" else "Sensitivity Analysis Using the Other Diagnosis Rule",
        c(if (.exposure_follows_rule(study, lib)) help_text("results.no_other_rule") else help_text("results.sensitivity"),
          .extra_sens_notes(results$sensitivity$rule)),
        short = "Table 3: Sensitivity")
    ), defs(1L)))
  }
  if (.is_duration(study)) return(.duration_items(results, lib, exact_counts, item, flow, smd_note, hidden, defs))
  tx <- out_effect_text(results, lib, exact_counts)
  outc <- .text_label(lib[[study$outcome$variable]]$label)
  known <- any(startsWith(results$sensitivity$description %||% "", "Only patients with medication history"))
  c(list(
    flow,
    item("table1", "Table 1", "Baseline Characteristics of Patients by Treatment Strategy, Before Weighting",
      c("Values are No. (%) for categories and median [IQR] for numbers.", smd_note, hidden), short = "Table 1: Baseline"),
    item("table1w", "Table 2", "Baseline Characteristics of Patients by Treatment Strategy, After Weighting",
      c("Values are weighted percentages and weighted medians [IQR], from stabilized inverse probability of treatment weights; weighted counts are not whole patients, so none are shown.",
        smd_note), short = "Table 2: Weighted"),
    item("love", "Figure 2", "Covariate Balance Before and After Weighting",
      c("Absolute standardized mean difference of each covariate before (open circles) and after (filled circles) weighting (a love plot). The dashed line marks 0.10; points to its left indicate adequate balance."),
      short = "Figure 2: Balance"),
    item("effect", "Table 3", sprintf("Risk of %s by Treatment Strategy", tc(outc)),
      c(tx$notes, "CI, confidence interval."), short = "Table 3: Outcomes"),
    item("sensitivity", "Table 4", "Sensitivity Analyses",
      c(if (known) help_text("results.washout_known"), if (.tz_discharge(study)) "The main analysis repeated with the other diagnosis rule." else
        "The main analysis repeated with the other diagnosis rule, and excluding patients who died within the grace period.",
        .extra_sens_notes(results$sensitivity$description), hidden),
      short = "Table 4: Sensitivity"),
    item("protocol", "eTable 1", "Protocol of the Target Trial and Its Emulation", supplement = TRUE),
    item("balance", "eTable 2", "Standardized Mean Differences Before and After Weighting",
      help_text("results.tte_balance"), supplement = TRUE),
    item("overlap", "eFigure 1", "Distribution of Propensity Scores by Treatment Strategy",
      "Overlap of the two curves shows that patients in each group have counterparts in the other with a similar chance of treatment.",
      supplement = TRUE),
    item("weights", "eFigure 2", "Distribution of Stabilized Weights by Treatment Strategy",
      sprintf("Weights far above %d mean that a few patients drive the result.", as.integer(PE_MAX_STAB_WEIGHT)), supplement = TRUE)
  ), defs(3L))
}

# "Table 1. Title" as one heading line.
.item_heading <- function(it) paste0(it$label, ". ", it$title)
