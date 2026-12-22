# One call from a study to every output (plan M3 task 9; pathway B: M5). The
# screens (milestone 4) call this. Results hold aggregates only: the
# analytic rows never leave this function.

# TRUE when the exposure is, or is combined from, a principal-diagnosis
# definition that shares codes with the qualifying diagnosis.
.exposure_follows_rule <- function(study, lib) {
  if (is.null(study$exposure$variable)) return(FALSE)
  sets <- study_custom_codesets(study)
  get <- function(id) .normalize_codeset(sets[[id]] %||% lib_codeset(id))
  any(vapply(.with_parts(study, study$exposure$variable), function(id) identical(lib[[id]]$template, "dx_flag_principal") &&
    .codes_overlap(get(lib[[id]]$params$codeset), get(study$eligibility$index_codeset)), TRUE))
}
.codes_overlap <- function(a, b) {
  hit <- function(x, y) any(vapply(y$code[y$match == "prefix"], function(p) any(startsWith(x$code, p)), TRUE))
  any(a$code %in% b$code) || hit(a, b) || hit(b, a)
}

.other_rule <- function(study) {
  s <- study
  s$eligibility$dx_position <- if (identical(study$eligibility$dx_position, "principal")) "poa_any" else "principal"
  s
}

# The same study with cause-specific readmissions counted in any diagnosis
# position (present on admission), not only the principal one; NULL when the
# outcome holds none (plan M8 task 10).
.any_position <- function(study) {
  hit <- FALSE
  parts <- .with_parts(study, study$outcome$variable)
  study$custom_variables <- lapply(study$custom_variables, function(v) {
    if (v$id %in% parts && identical(v$what, "readmit")) {
      hit <<- TRUE
      v$rule <- list(type = "any", position = "poa_any")
    }
    v
  })
  if (hit) study
}
PE_SENS_POSITION <- "Readmission diagnosis in any position, present on admission"

# Outcomes nobody measured are left out of the main analysis; the second
# analysis counts them as "no" (Steve, 2026-12-22; design section 6, rule 4).
.gaps_as_no <- function(b, study, lib) {
  y <- b$data[[study$outcome$variable]]
  if (!isTRUE(lib[[study$outcome$variable]]$may_be_unmeasured) || !anyNA(y)) return(NULL)
  # someone who already had it before counting started isn't a gap
  early <- b$data[["started_early"]] %||% rep(FALSE, length(y))
  if (!anyNA(y[!early])) return(NULL)
  b$data[[study$outcome$variable]] <- ifelse(early, NA, y %in% TRUE)
  b
}
PE_SENS_GAPS <- "Patients without a usable lab result counted as not having the outcome"

.analyse <- function(con, study, lib, b = build_analytic(con, study, lib)) {
  raw <- b
  feas <- rbind(feas_check(b$data, study, lib), b$checks)
  model <- if (pe_feasible(feas)) an_model(b$data, study, lib) else NULL
  if (!is.null(model$table)) feas <- rbind(feas_check(b$data, study, lib, model), b$checks)
  y <- b$data[[study$outcome$variable]]
  # last flow step: admissions with a usable outcome and complete covariates
  # (plan decisions 5 and 8; final review, finding 6)
  covs <- setdiff(as.character(unlist(study$covariates)), c(study$exposure$variable, study$outcome$variable))
  covs <- covs[!vapply(covs, function(v) isTRUE(lib[[v]]$unknown_ok), TRUE)] # unknown is a category there
  ok <- !is.na(y) & (if (length(covs)) stats::complete.cases(b$data[covs]) else TRUE)
  if (!is.logical(y)) ok <- ok & !is.na(y) & y > 0
  step <- tibble::tibble(step_order = max(b$flow$step_order) + 1L,
    step = if (is.logical(y)) "Outcome recorded (analysed)" else "Outcome recorded, length of stay over 0 (analysed)",
    n_units = as.double(sum(ok)), n_patients = as.double(length(unique(b$data$patient_id[ok]))),
    reason = if (is.logical(y)) "Outcome or a covariate not recorded" else "Outcome or a covariate not recorded, or length of stay 0")
  b$flow <- .flow_with_early(b, study, lib)
  step$step_order <- max(b$flow$step_order) + 1L
  b$flow <- rbind(b$flow, step[names(b$flow)])
  # the analysed admissions by exposure group, for the foot of the flow diagram
  groups <- NULL
  if (sum(ok)) {
    p <- an_prepare(b$data[ok, , drop = FALSE], study, lib)
    if (!is.null(p$df$.group)) {
      lab <- .text_label(lib[[study$exposure$variable]]$label)
      groups <- tibble::tibble(group = paste0(lab, ": ", p$groups),
        n = vapply(p$groups, function(g) as.double(sum(p$df$.group == g)), 0))
    }
  }
  list(build = b, raw = raw, feasibility = feas, model = model, groups = groups,
    n = sum(ok), events = if (is.logical(y)) sum(y[ok]) else NA_real_)
}

# The flow with a step of its own for outcomes that came too early to count:
# a first order, or a lab change or kidney injury that was already there.
.flow_with_early <- function(b, study, lib) {
  early <- b$data[["started_early"]]
  if (is.null(early) || !any(early)) return(b$flow)
  ov <- lib[[study$outcome$variable]]
  day <- ov$params$from_day
  lab <- isTRUE(ov$marks_early)
  step <- tibble::tibble(step_order = max(b$flow$step_order) + 1L,
    step = if (lab) "Outcome not already met when counting started" else sprintf("Outcome drug not ordered before day %d", day),
    n_units = as.double(sum(!early)), n_patients = as.double(length(unique(b$data$patient_id[!early]))),
    reason = if (lab) "Had already met the outcome definition when counting started, so it wasn't a new event" else
      sprintf("First ordered before day %d, too early to count as the outcome", day))
  rbind(b$flow, step[names(b$flow)])
}

.sens_rows <- function(a, analysis, rule) {
  t <- a$model$table
  if (is.null(t)) {
    return(tibble::tibble(analysis = analysis, rule = rule, label = NA_character_, n = a$n, events = a$events,
      estimate = NA_real_, conf_low = NA_real_, conf_high = NA_real_, min_cell = NA_real_,
      note = a$model$reason %||% "Not run: a feasibility check failed."))
  }
  tibble::tibble(analysis = analysis, rule = rule, label = t$label, n = a$n, events = a$events,
    estimate = t$estimate_adj, conf_low = t$conf_low_adj, conf_high = t$conf_high_adj, min_cell = t$min_cell, note = "")
}

#' Run a study (pathway A or B)
#' @param con a connection from [pe_build_db()]
#' @param study a valid `pe_study`
#' @param lib from [lib_load()]
#' @param reps resamples behind the intervals of a duration comparison
#' @param progress called with the share done (duration comparisons), or NULL
#' @return a `pe_results` list: `study`, `flow`, `table1`, `model`,
#'   `feasibility`, `methods`, `sensitivity`, `codesets` (id, title, version,
#'   draft), `sql` (the compiled study, no data), `warnings`
#' @keywords internal
pe_run_study <- function(con, study, lib = lib_load(), reps = PE_CCW_REPS, progress = NULL) {
  lib <- lib_for_study(study, lib)
  if (.is_duration(study)) return(.run_duration(con, study, lib, reps, progress))
  if (identical(study$pathway, "tte")) return(.run_tte(con, study, lib))
  main <- .analyse(con, study, lib)
  other <- .other_rule(study)
  # An exposure defined by the principal diagnosis changes meaning under the
  # other rule when it is part of the qualifying condition: patients whose
  # stay was for something else would join the comparison group (plan M8).
  sens <- if (!.exposure_follows_rule(study, lib)) .analyse(con, other, lib)
  gaps <- .gaps_as_no(main$raw, study, lib)
  sens_gaps <- if (!is.null(gaps)) .analyse(con, study, lib, gaps)
  any_pos <- .any_position(study)
  sens_pos <- if (!is.null(any_pos)) .analyse(con, any_pos, lib)
  rule_text <- function(s) if (identical(s$eligibility$dx_position, "principal")) "Principal diagnosis" else "Coded and present on admission"
  cs <- .codesets_for(study)
  used <- .study_codesets(study, lib)
  structure(list(
    study = study,
    flow = main$build$flow,
    flow_groups = main$groups,
    table1 = an_table1(main$build$data, study, lib),
    model = main$model %||% list(table = NULL, reason = "Not run: a feasibility check failed."),
    feasibility = main$feasibility,
    methods = out_methods(study, lib, list(model = main$model, gaps = !is.null(gaps))),
    sensitivity = rbind(.sens_rows(main, "Main", rule_text(study)), if (!is.null(sens)) .sens_rows(sens, "Sensitivity", rule_text(other)),
      if (!is.null(sens_gaps)) .sens_rows(sens_gaps, "Sensitivity", PE_SENS_GAPS),
      if (!is.null(sens_pos)) .sens_rows(sens_pos, "Sensitivity", PE_SENS_POSITION)),
    codesets = cs[cs$id %in% used, c("id", "title", "version", "draft")],
    sql = main$build$sql,
    definitions = study_definitions_table(con, study),
    warnings = unique(c(main$model$warnings, character(0)))
  ), class = "pe_results")
}

# ---- Pathway B (plan M5 task 4) -------------------------------------------

# One pathway B analysis: arms, weights, checks and effect. `drop_grace_deaths`
# is the grace-period sensitivity analysis Steve chose (2026-12-20): drop
# everyone who died in [T0, T0 + grace].
.analyse_tte <- function(b, study, lib, drop_grace_deaths = FALSE, known_washout = FALSE) {
  d <- b$data
  if (known_washout) d <- d[d$washout_covered %in% TRUE, , drop = FALSE]
  if (drop_grace_deaths) d <- d[!(d$died_in_grace %in% TRUE), , drop = FALSE]
  feas <- rbind(feas_check(d, study, lib), b$checks)
  fit <- NULL
  if (pe_feasible(feas)) {
    fit <- tryCatch(an_iptw(d, study, lib), error = function(e) NULL)
    feas <- if (is.null(fit)) {
      rbind(feas, .feas_row("weights", 0, 1, "hard_fail",
        "The chance of treatment could not be estimated from these covariates; try fewer or different ones."))
    } else {
      rbind(feas_check(d, study, lib, iptw = fit), b$checks)
    }
  }
  used <- if (!is.null(fit)) fit$data else an_prepare(d, study, lib)$df
  y <- used[[study$outcome$variable]] %in% TRUE
  arms <- tibble::tibble(arm = levels(used$.group),
    n = vapply(levels(used$.group), function(g) sum(used$.group == g), 0),
    events = vapply(levels(used$.group), function(g) sum(y[used$.group == g]), 0))
  # A group with no events (or no non-events) gives a falsely precise risk of
  # 0 (or 1): no estimate, with a plain reason (M5 final review).
  if (!is.null(fit) && any(arms$events == 0 | arms$events == arms$n)) {
    feas <- rbind(feas, .feas_row("zero_events", 0, 1, "hard_fail",
      "The intervention or comparison group has no patients with the outcome (or no patients without it), so risks can't be compared."))
  }
  eff <- NULL
  if (!is.null(fit) && pe_feasible(feas)) {
    eff <- tryCatch(an_iptw_effect(fit, study, lib), error = function(e) NULL)
    if (is.null(eff)) {
      feas <- rbind(feas, .feas_row("effect", 0, 1, "hard_fail",
        "The risks could not be estimated from the weighted data; try fewer or different covariates."))
    }
  }
  list(data = d, fit = fit, feasibility = feas, effect = eff, arms = arms, n = nrow(used), events = sum(y))
}

.sens_tte_row <- function(a, analysis, description) {
  e <- a$effect
  if (is.null(e)) {
    return(tibble::tibble(analysis = analysis, description = description, n = a$n, events = a$events,
      risk_control = NA_real_, risk_treated = NA_real_, rd = NA_real_, rd_lo = NA_real_, rd_hi = NA_real_,
      rr = NA_real_, rr_lo = NA_real_, rr_hi = NA_real_, min_cell = min(a$arms$events, a$arms$n - a$arms$events),
      note = "Not run: a feasibility check failed."))
  }
  tibble::tibble(analysis = analysis, description = description, n = a$n, events = a$events,
    risk_control = e$risks$risk[1], risk_treated = e$risks$risk[2],
    rd = e$rd$estimate, rd_lo = e$rd$lo, rd_hi = e$rd$hi, rr = e$rr$estimate, rr_lo = e$rr$lo, rr_hi = e$rr$hi,
    min_cell = min(a$arms$events, a$arms$n - a$arms$events), note = "")
}

.run_tte <- function(con, study, lib) {
  b <- build_analytic(con, study, lib)
  main <- .analyse_tte(b, study, lib)
  other <- .other_rule(study)
  sens_rule <- tryCatch(.analyse_tte(build_analytic(con, other, lib), other, lib), error = function(e) NULL) %||%
    list(effect = NULL, n = NA_real_, events = NA_real_, arms = tibble::tibble(arm = NA_character_, n = NA_real_, events = NA_real_))
  # Time zero at discharge has no grace period (everyone was alive at
  # discharge), so that sensitivity analysis is left out (plan M7).
  sens_grace <- if (!.tz_discharge(study)) .analyse_tte(b, study, lib, drop_grace_deaths = TRUE)
  # Patients whose washout the download can't confirm (plan M8 task 4b)
  sens_known <- if (nrow(b$data) && any(!(b$data$washout_covered %in% TRUE))) .analyse_tte(b, study, lib, known_washout = TRUE)
  gaps <- .gaps_as_no(b, study, lib)
  sens_gaps <- if (!is.null(gaps)) .analyse_tte(gaps, study, lib)
  any_pos <- .any_position(study)
  sens_pos <- if (!is.null(any_pos)) .analyse_tte(build_analytic(con, any_pos, lib), any_pos, lib)
  rule_text <- function(s) if (identical(s$eligibility$dx_position, "principal")) "Principal diagnosis" else "Coded and present on admission"
  step <- tibble::tibble(step_order = max(b$flow$step_order) + 1L,
    step = "Outcome and covariates recorded (analysed)",
    n_units = as.double(main$n), n_patients = as.double(main$n), reason = "Outcome or a covariate not recorded")
  flow <- .flow_with_early(b, study, lib)
  step$step_order <- max(flow$step_order) + 1L
  flow <- rbind(flow, step[names(flow)])
  cs <- .codesets_for(study)
  used <- .study_codesets(study, lib)
  fit <- main$fit
  bal <- if (!is.null(fit)) tryCatch(an_balance(fit, study, lib), error = function(e) NULL)
  effect <- main$effect
  if (!is.null(effect)) effect$arms <- main$arms
  results <- list(
    study = study,
    flow = flow,
    flow_groups = if (!all(is.na(main$arms$arm))) tibble::tibble(
      group = paste0(c("Comparison", "Intervention")[seq_len(nrow(main$arms))], ": ", main$arms$arm), n = as.double(main$arms$n)),
    table1 = an_table1(main$data, study, lib),
    table1_weighted = if (!is.null(fit)) tryCatch(an_table1_weighted(fit, study, lib), error = function(e) NULL),
    balance = bal$table,
    effect = effect %||% list(risks = NULL, reason = "Not run: a feasibility check failed.", arms = main$arms),
    plots = if (!is.null(fit)) c(list(love = bal$love), tryCatch(an_weight_plots(fit), error = function(e) list())) else list(),
    model = NULL,
    feasibility = main$feasibility,
    sensitivity = rbind(
      .sens_tte_row(main, "Main", paste(rule_text(study), "cohort")),
      .sens_tte_row(sens_rule, "Sensitivity", paste(rule_text(other), "cohort")),
      if (!is.null(sens_grace)) .sens_tte_row(sens_grace, "Sensitivity", sprintf("Excluding deaths in the %d-day grace period", as.integer(study$strategies$grace_days))),
      if (!is.null(sens_known)) .sens_tte_row(sens_known, "Sensitivity",
        sprintf("Only patients with medication history covering the %d-day washout", as.integer(study$strategies$new_user_days))),
      if (!is.null(sens_gaps)) .sens_tte_row(sens_gaps, "Sensitivity", PE_SENS_GAPS),
      if (!is.null(sens_pos)) .sens_tte_row(sens_pos, "Sensitivity", PE_SENS_POSITION)
    ),
    protocol = out_protocol_table(study, lib),
    codesets = cs[cs$id %in% used, c("id", "title", "version", "draft")],
    definitions = study_definitions_table(con, study),
    sql = b$sql,
    warnings = if (!is.null(fit)) fit$warnings else character(0),
    merged = if (!is.null(fit)) fit$merged else list(),
    constant = if (!is.null(fit)) fit$constant else character(0)
  )
  results$methods <- out_methods(study, lib, results)
  structure(results, class = "pe_results")
}
