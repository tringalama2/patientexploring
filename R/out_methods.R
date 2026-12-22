# Auto-written methods paragraph for pathway A (design spec 7.5; dev spec
# 8). Association wording only: test-out-methods.R scans the text for a
# banned list of causal words.

.fmt_date <- function(d) sprintf("%s %d, %s", month.name[as.integer(format(d, "%m"))], as.integer(format(d, "%d")), format(d, "%Y"))
.fmt_list <- function(x) {
  x <- as.character(x)
  if (length(x) <= 1) return(paste(x, collapse = ""))
  if (length(x) == 2) return(paste(x, collapse = " and "))
  paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
}
# A library label for use mid-sentence: units dropped, first letter lower
# case unless the first word is a name or an acronym.
.text_label <- function(x) {
  x <- trimws(sub("\\s*\\([^)]*\\)\\s*$", "", x))
  first <- sub("\\s.*", "", x)
  keep <- first %in% c("Charlson", "Elixhauser", "Hospital", "Medicare", "Medi-Cal") || grepl("^[A-Z0-9-]{2,}$", first)
  if (keep) x else paste0(tolower(substr(x, 1, 1)), substring(x, 2))
}

# Table-1-only variables: described, never in a model.
.describe_sentence <- function(study, lib, covs) {
  d <- setdiff(as.character(unlist(study$describe)), c(covs, study$exposure$variable, study$outcome$variable))
  if (!length(d)) return("")
  elix <- intersect(d, elix_condition_ids(lib))
  parts <- c(
    if (length(elix) == length(elix_condition_ids(lib))) "the 38 AHRQ Elixhauser conditions" else
      if (length(elix)) vapply(elix, function(v) .text_label(lib[[v]]$label), ""),
    vapply(setdiff(d, elix), function(v) .text_label(lib[[v]]$label), "")
  )
  sprintf("Table 1 also describes %s, which were not adjusted for. ", .fmt_list(parts))
}

# Who the exposed are compared with (plan M6): the rest of the qualifying
# admissions, never a group the investigator picked.
.comparison_sentence <- function(study, lib) {
  v <- lib[[study$exposure$variable]]
  if (!identical(v$kind, "binary")) return("")
  paste0(" Admissions with the exposure were compared with all other qualifying admissions",
    if (isTRUE(v$unknown_ok)) ", except those whose exposure was not known." else ".")
}

# Definitions that decided who was in the study (plan M8 part 2).
.eligibility_sentence <- function(study, lib) {
  one <- function(ids, words) {
    if (!length(ids)) return("")
    v <- lib[ids]
    unk <- vapply(v, function(e) isTRUE(e$unknown_ok), TRUE)
    paste0(sprintf(" Admissions %s %s were %s", words[1], .fmt_list(sprintf("\u201c%s\u201d", vapply(v, `[[`, "", "label"))), words[2]),
      if (any(unk)) "; admissions where this could not be worked out (for example, not measured) were left out and counted separately" else "", ".")
  }
  e <- study$eligibility
  paste0(one(as.character(unlist(e$require_vars)), c("without", "excluded")), one(as.character(unlist(e$exclude_vars)), c("with", "excluded")))
}

# What happened to patients whose lab outcome was never measured, and the
# other way a readmission's diagnosis was counted.
# `gaps`: whether that analysis was run, which it is only when someone had no
# usable result.
.gaps_sentence <- function(study, ov, gaps = TRUE) paste0(
  if (isTRUE(ov$marks_early)) paste("Patients whose results showed that the change came before counting for the outcome started were left out,",
    "because it could not be a new event. ") else "",
  if (isTRUE(ov$may_be_unmeasured) && gaps) paste("Patients without a usable laboratory result for the outcome were left out of the main analysis,",
    "and a second analysis counted them as not having the outcome. ") else "",
  if (!is.null(.any_position(study))) "Another analysis counted readmissions with the diagnosis in any position, present on admission. " else "")

# How lab results were read and chosen, once for all lab definitions, so a
# reader could rebuild them; and the kidney injury definition, which is ours.
.lab_methods_sentence <- function(study, lib) {
  ids <- .with_parts(study, .study_and_eligibility_vars(study))
  t <- vapply(ids, function(id) lib[[id]]$template %||% "", "")
  aki <- "aki_kdigo" %in% t
  baseline <- aki || any(t == "lab_baseline") || any(vapply(ids, function(id) identical(lib[[id]]$params$rule$type, "change"), TRUE))
  covs <- setdiff(as.character(unlist(c(study$covariates, study$describe))), study$outcome$variable)
  covs <- .with_parts(study, covs)
  own <- any(vapply(covs, function(id) identical(lib[[id]]$template, "lab_baseline"), TRUE))
  if (!aki && !any(startsWith(t, "lab_"))) return("")
  paste0(
    if (aki) sprintf(paste(" Acute kidney injury followed the creatinine part of the KDIGO 2012 definition: a rise of at least %s mg/dL within 48 hours,",
      "or a result at least %s times one from the previous %d days or, in the first %d days of the stay, %s times the baseline;",
      "without collection times, 48 hours was taken as 2 calendar days, and urine output was not available."),
      PE_AKI_RISE, PE_AKI_RATIO, PE_AKI_DAYS, PE_AKI_DAYS, PE_AKI_RATIO) else "",
    " Laboratory results recorded as text or in another unit were not used, and a result reported only as below or above a limit was used only where it settled the rule.",
    if (baseline) sprintf(" The baseline was the latest result from %d days before admission through the admission day (the first one of that day).", PE_LOOKBACK_DAYS) else "",
    if (baseline && identical(study$pathway, "tte")) " A result of the admission day collected after the first treatment order was skipped." else "",
    if (own) " Patients whose baseline result was missing or did not settle a definition formed a category of their own, \u201cNot measured\u201d or \u201cNot known\u201d." else "")
}

#' Write the methods paragraph (pathway A association wording; pathway B
#' conditional causal wording)
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @param results optional list with `model` (a `pe_model`)
#' @return character(1), Markdown
#' @keywords internal
out_methods <- function(study, lib, results = list()) {
  lib <- lib_for_study(study, lib)
  cs <- .codesets_for(study)
  tte <- identical(study$pathway, "tte")
  e <- study$eligibility
  ov <- lib[[study$outcome$variable]]
  disch <- identical(ov$anchor %||% "t0", "discharge")
  bounds <- timing_t0_bounds(if (disch) 0L else .study_horizon(study, ov))
  h <- timing_horizon(ov)
  idx <- cs[cs$id == e$index_codeset, ]
  rule_main <- if (identical(e$dx_position, "principal")) "as the principal diagnosis" else "coded and present on admission"
  rule_other <- if (identical(e$dx_position, "principal")) "coded and present on admission in any position" else "as the principal diagnosis"
  covs <- setdiff(as.character(unlist(study$covariates)), c(study$exposure$variable, study$outcome$variable))
  cov_labels <- vapply(covs, function(v) .text_label(lib[[v]]$label), "")
  vars <- .study_vars(study)
  used_cs <- intersect(.study_codesets(study, lib), cs$id)
  drafts <- cs$title[cs$id %in% used_cs & cs$draft & cs$kind != "table" & !startsWith(cs$role, "custom")]
  notes <- cs$methods_note[cs$id %in% used_cs & nzchar(cs$methods_note)]
  uses <- function(prefix) any(startsWith(vars, prefix))
  comorb <- c(
    if (uses("elix_")) "the AHRQ Elixhauser Comorbidity Software Refined for ICD-10-CM (version 2025.1)",
    if (uses("charlson_")) "the Quan 2005 ICD-10 coding of the Charlson comorbidities",
    if (uses("hfrs_")) "the Hospital Frailty Risk Score (Gilbert 2018)"
  )
  m <- results$model
  model_text <- if (identical(ov$kind, "binary")) "logistic regression" else "linear regression of log-transformed length of stay"
  measure_text <- if (identical(ov$kind, "binary")) "odds ratios" else "ratios of geometric means"
  vals <- list(
    unit_sentence = if (identical(study$unit, "all_admissions")) {
      "The unit of analysis was the hospital admission; patients could contribute more than one admission."
    } else {
      "The unit of analysis was each patient's first qualifying hospital admission in the study period."
    },
    poa_sentence = paste0(
      " A code counted as present on admission unless its present-on-admission indicator was N (not present);",
      " codes marked unknown, clinically undetermined, exempt or with no indicator counted.",
      if (tte && identical(e$dx_position, "principal")) " The principal diagnosis also had to be present on admission by this rule." else ""),
    cohort_sentence = sprintf("We included %s with an ICD-10-CM code from %s %s.",
      if (isTRUE(e$include_observation)) "inpatient admissions and observation stays" else "inpatient admissions",
      if (identical(idx$role, "custom")) sprintf("the custom code set \u201c%s\u201d", idx$title) else
        sprintf("the %s code set (%s, version %d)", idx$title, idx$id, idx$version),
      rule_main),
    age_sentence = sprintf("Patients were aged %d%s at admission. ", as.integer(e$age_min %||% 0L),
      if (is.null(e$age_max)) " years or older" else sprintf(" to %d years", as.integer(e$age_max))),
    t0_min = .fmt_date(bounds[1]), t0_max = .fmt_date(bounds[2]),
    followup_text = if (h == 0) "follow-up through the end of the hospital stay" else
      sprintf("at least %d days of follow-up after %s", h, if (disch) "discharge" else if (.is_duration(study)) "treatment started" else "admission"),
    exclusion_sentence = paste0(
      if (length(unlist(e$exclusions))) {
        sprintf(" Admissions with a present-on-admission code from %s were excluded.",
          .fmt_list(cs$title[cs$id %in% unlist(e$exclusions)]))
      } else "",
      if (identical(e$admission_types, "nonelective"))
        " Elective admissions were excluded; admissions with no recorded or recognized admission type were kept." else "",
      switch(e$icu_admission %||% "any",
        icu_only = " Only admissions whose admitting unit was an intensive care unit (ICU) were included.",
        no_icu = " Admissions whose admitting unit was an intensive care unit (ICU) were excluded.",
        ""),
      .eligibility_sentence(study, lib),
      if (!is.null(ov$at_risk$methods)) paste0(" ", ov$at_risk$methods) else ""
    ),
    exposure_text = if (!tte) .text_label(lib[[study$exposure$variable]]$label) else "",
    comparison_sentence = if (tte) "" else .comparison_sentence(study, lib),
    outcome_text = .text_label(ov$label),
    covariate_sentence = if (length(covs)) sprintf("Adjusted models included %s. ", .fmt_list(cov_labels)) else
      "No covariates were chosen, so adjusted and unadjusted estimates are the same. ",
    describe_sentence = .describe_sentence(study, lib, covs),
    comorbidity_sentence = if (length(comorb)) {
      paste0(sprintf("Comorbidities were identified with %s, using secondary diagnoses on the index stay (not its principal diagnosis) and diagnoses recorded in the %d days before admission.",
        .fmt_list(comorb), PE_LOOKBACK_DAYS),
        if (uses("elix_")) " Elixhauser measures followed AHRQ's present-on-admission rules, which require some conditions to be present on admission and count chronic conditions regardless." else "",
        if (uses("charlson_") || uses("hfrs_")) " For the other scores, index-stay diagnoses counted only when present on admission." else "")
    } else "",
    codeset_sentence = paste0(if (length(notes)) paste0(" ", paste(notes, collapse = " ")) else "", .custom_sentence(study, used_cs), .lab_methods_sentence(study, lib)),
    model_text = model_text, measure_text = measure_text,
    se_text = if (identical(study$unit, "all_admissions")) ", with standard errors clustered by patient" else "",
    missing_sentence = if (!identical(ov$kind, "binary")) "Stays with a recorded length of zero or no recorded length were left out of the model. " else
      "Admissions with an unknown outcome were left out of the models. ",
    gaps_sentence = .gaps_sentence(study, ov, gaps = results$gaps %||%
      (is.null(results$sensitivity) || PE_SENS_GAPS %in% results$sensitivity$description)),
    trend_sentence = paste0(
      if (identical(study$exposure$variable, "admission_year")) paste0(
        "A test for linear trend entered admission year as a continuous term. ",
        if (isTRUE(study$report$trend)) paste("Trends in yes/no characteristics across admission years were tested with",
          if (identical(study$unit, "all_admissions")) "logistic regression with standard errors clustered by patient. " else "the Cochran-Armitage test. ")),
      if (!identical(ov$kind, "binary") && isTRUE(study$report$mean_difference)) sprintf(
        "We also report the difference in mean length of stay in days, from a linear regression with %s standard errors. ",
        if (identical(study$unit, "all_admissions")) "patient-clustered" else "robust (HC1)") else ""),
    sensitivity_rule = rule_other,
    sensitivity_sentence = if (.exposure_follows_rule(study, lib)) {
      paste("We did not repeat the analysis with the other diagnosis rule, because the exposure is itself defined by the principal diagnosis",
        "and shares codes with the qualifying diagnosis.")
    } else {
      sprintf("As a sensitivity analysis, we repeated the analysis in admissions with the qualifying diagnosis %s.", rule_other)
    },
    draft_sentence = if (length(drafts)) sprintf("Code sets not yet signed off by the PatientExploring Build Team: %s. ", paste(drafts, collapse = "; ")) else "",
    r_version = paste(R.version$major, R.version$minor, sep = "."),
    app_version = .pe_version()
  )
  if (tte) {
    st <- study$strategies
    tset <- cs[cs$id == st$treat, ]
    set_ref <- function(x) if (startsWith(x$role, "custom")) sprintf("custom \u201c%s\u201d", x$title) else sprintf("%s, version %d", x$id, x$version)
    vals$treat_text <- .text_label(.strategy_label(study))
    vals$treat_set <- set_ref(tset)
    vals$grace_days <- as.integer(st$grace_days)
    vals$grace_text <- .n_days(st$grace_days)
    vals$treat_source_sentence <- sprintf(paste("Treatment was identified from inpatient medication orders (orders, not administrations) for the",
      "admission that matched the %s code set, by the order's start date; a patient counted as treated when an order for %s",
      "was set to start within the grace period, and orders cancelled before their start date did not count."),
      vals$treat_set, vals$treat_text)
    vals$prior_verb <- "ordered in any setting and running"
    vals$new_user_days <- as.integer(st$new_user_days)
    w <- .tte_words(study)
    vals$strategy_sentences <- if (!w$active && !w$disch) {
      # M5b wording, unchanged
      sprintf(paste("We compared two strategies: %1$s within %2$s of admission (time zero), and no %1$s in that period. %3$s",
        "Patients first treated after day %4$d remained in the comparison group (intention to treat).",
        "To emulate a trial of new users, we excluded patients with %1$s %5$s in the %6$d days before admission."),
        vals$treat_text, vals$grace_text, vals$treat_source_sentence, vals$grace_days, vals$prior_verb, vals$new_user_days)
    } else {
      csets <- paste0(vals$treat_set, if (w$active) {
        paste0(" and ", set_ref(cs[cs$id == st$control, ]))
      } else "")
      paste0(
        sprintf("We compared two strategies: %s %s, and %s%s.", w$treat, w$when, w$control,
          if (w$active) sprintf(" %s (an active comparator)", w$when) else sprintf(" %s", w$when)),
        if (w$disch) paste(" Time zero was the discharge date, when the treatment choice is complete and follow-up for the outcome begins;",
          "patients who died in hospital or were discharged to hospice were not eligible.") else " Time zero was the admission date.",
        if (w$active) sprintf(" Patients who received neither treatment were not eligible, and patients with orders for both counted as %s.", w$treat) else "",
        sprintf(paste(" Treatment was identified from medication orders for the admission (orders, not administrations)%s that matched the %s code set%s,",
          "by the order's start date%s; orders cancelled before their start date did not count."),
          if (w$disch) ", including discharge prescriptions," else "", csets, if (w$active) "s" else "",
          if (w$disch) " or the date it was ordered, during the stay" else ", within the grace period"),
        if (!w$disch) sprintf(" Patients first treated after day %d were classified by intention to treat.", vals$grace_days) else "",
        sprintf(" To emulate a trial of new users, we excluded patients with %s %s in the %d days before admission.",
          if (w$active) "either treatment" else w$treat, vals$prior_verb, vals$new_user_days),
        if (w$disch) " Covariates were measured as of admission, so nothing that happened during the stay was adjusted for." else ""
      )
    }
    vals$grace_sens_sentence <- paste0(
      if (!w$disch) paste("Patients who died within the grace period without treatment remained in the comparison group; because they had",
        "little chance to be treated, a sensitivity analysis excluded everyone who died within the grace period. A second sensitivity analysis") else
        "A sensitivity analysis",
      "")
    vals$ps_sentence <- if (length(covs)) {
      sprintf("The propensity score model (logistic regression of treatment) included %s. ", .fmt_list(cov_labels))
    } else {
      "No covariates were chosen, so the propensity score model had no covariates and the weights are 1. "
    }
    fit_merged <- results$merged %||% list()
    fit_constant <- results$constant %||% character(0)
    vals$ps_sentence <- paste0(vals$ps_sentence,
      if (length(fit_merged)) sprintf(
        "In the propensity score model, categories with fewer than %d patients in either group were combined (%s). ",
        PE_MIN_LEVEL_PER_ARM, paste(vapply(names(fit_merged), function(v)
          sprintf("%s: %s", .text_label(lib[[v]]$label), paste(fit_merged[[v]], collapse = ", ")), ""), collapse = "; ")) else "",
      if (length(fit_constant)) sprintf("%s had the same value for every patient and was left out of the model. ",
        .fmt_list(vapply(fit_constant, function(v) lib[[v]]$label, ""))) else "")
    vals$missing_sentence <- paste0("Admissions with an unknown outcome or a missing continuous covariate were left out. ",
      if (any(startsWith(results$sensitivity$description %||% "", "Only patients with medication history"))) sprintf(paste(
        "For some patients the data did not cover the %d-day washout, so new use could not be confirmed;",
        "they were kept in the main analysis, and a sensitivity analysis left them out. "), vals$new_user_days) else "")
    vals$weightit_version <- as.character(utils::packageVersion("WeightIt"))
    vals$me_version <- as.character(utils::packageVersion("marginaleffects"))
  }
  if (.is_duration(study)) {
    vals <- utils::modifyList(vals, .duration_methods(study, results, vals$treat_set))
    vals$ps_sentence <- sub("propensity score model", "weight models", sub("so the propensity score model had no covariates and the weights are 1",
      "so the weights depend only on the day", sub("The propensity score model (logistic regression of treatment)", "The weight models", vals$ps_sentence, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    vals$ps_sentence <- sub("patients in either group", "patients", vals$ps_sentence, fixed = TRUE)
  }
  txt <- paste(readLines(.lib_file("text", "methods", if (.is_duration(study)) "tte_duration.md" else if (tte) "tte.md" else "association.md"), warn = FALSE), collapse = "\n")
  .fill(txt, vals)
}

#' Words pathway A text must never use (dev spec 8)
#' @keywords internal
PE_BANNED_CAUSAL <- c("effect", "effects", "caused", "causes", "impact", "led to", "reduced", "increased the risk")
