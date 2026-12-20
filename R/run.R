# One call from a study to every pathway A output (plan M3 task 9). The
# screens (milestone 4) call this. Results hold aggregates only: the
# analytic rows never leave this function.

.other_rule <- function(study) {
  s <- study
  s$eligibility$dx_position <- if (identical(study$eligibility$dx_position, "principal")) "poa_any" else "principal"
  s
}

.analyse <- function(con, study, lib) {
  b <- build_analytic(con, study, lib)
  feas <- feas_check(b$data, study, lib)
  model <- if (pe_feasible(feas)) an_model(b$data, study, lib) else NULL
  if (!is.null(model$table)) feas <- feas_check(b$data, study, lib, model)
  y <- b$data[[study$outcome$variable]]
  # last flow step: admissions with a usable outcome and complete covariates
  # (plan decisions 5 and 8; final review, finding 6)
  covs <- setdiff(as.character(unlist(study$covariates)), c(study$exposure$variable, study$outcome$variable))
  ok <- !is.na(y) & stats::complete.cases(b$data[covs])
  if (!is.logical(y)) ok <- ok & !is.na(y) & y > 0
  step <- tibble::tibble(step_order = max(b$flow$step_order) + 1L,
    step = if (is.logical(y)) "Outcome recorded (analysed)" else "Outcome recorded, length of stay over 0 (analysed)",
    n_units = as.double(sum(ok)), n_patients = as.double(length(unique(b$data$patient_id[ok]))))
  b$flow <- rbind(b$flow, step[names(b$flow)])
  list(build = b, feasibility = feas, model = model,
    n = sum(ok), events = if (is.logical(y)) sum(y[ok]) else NA_real_)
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

#' Run a pathway A study
#' @param con a connection from [pe_build_db()]
#' @param study a valid `pe_study`
#' @param lib from [lib_load()]
#' @return a `pe_results` list: `study`, `flow`, `table1`, `model`,
#'   `feasibility`, `methods`, `sensitivity`, `codesets` (id, title, version,
#'   draft), `sql` (the compiled study, no data), `warnings`
#' @keywords internal
pe_run_study <- function(con, study, lib = lib_load()) {
  main <- .analyse(con, study, lib)
  other <- .other_rule(study)
  sens <- .analyse(con, other, lib)
  rule_text <- function(s) if (identical(s$eligibility$dx_position, "principal")) "Principal diagnosis" else "Coded and present on admission"
  cs <- .codesets_for(study)
  used <- .study_codesets(study, lib)
  structure(list(
    study = study,
    flow = main$build$flow,
    table1 = an_table1(main$build$data, study, lib),
    model = main$model %||% list(table = NULL, reason = "Not run: a feasibility check failed."),
    feasibility = main$feasibility,
    methods = out_methods(study, lib, list(model = main$model)),
    sensitivity = rbind(.sens_rows(main, "Main", rule_text(study)), .sens_rows(sens, "Sensitivity", rule_text(other))),
    codesets = cs[cs$id %in% used, c("id", "title", "version", "draft")],
    sql = main$build$sql,
    warnings = unique(c(main$model$warnings, character(0)))
  ), class = "pe_results")
}
