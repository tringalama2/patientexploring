# The builder's logic, apart from the screen (plan M8 task 5): turn one
# definition into a study, describe it in words, and preview what it matches.
#
# A definition ("def") is a list: `role` (exposure_a, outcome, covariate,
# eligibility, treat or control), `title`, `what` (dx, med, lab, readmit or
# combine), `rows` (codes: code, match; medications: field, value, match,
# include; labs: field, value, label), `rule` (labs), `parts` (combine: ids of
# saved definitions), `when`, `from_day`, `days`, `keep_only` (save it without
# using it yet), and `edit` (the id of the saved definition it replaces, or
# NULL).

.is_treatment_role <- function(role) role %in% c("treat", "control")

#' Save a definition into a study, in place when editing
#' @param study a `pe_study`
#' @param def a definition (see above)
#' @return the study; `attr(, "new_id")` is the variable's id, or the code
#'   set's for a treatment
#' @keywords internal
study_with_definition <- function(study, def) {
  tr <- .is_treatment_role(def$role)
  vs <- study$custom_variables %||% list()
  # Deleted on another screen while it was open here: save it as a new one.
  ids <- vapply(if (tr) study$custom_codesets %||% list() else vs, `[[`, "", "id")
  if (!is.null(def$edit) && !def$edit %in% ids) def$edit <- NULL
  old <- if (is.null(def$edit)) NULL else if (tr) def$edit else
    Filter(function(v) identical(v$id, def$edit), vs)[[1]]$set
  combine <- identical(def$what, "combine")
  add_set <- function(s) switch(def$what, med = study_add_custom_medset(s, def$title, def$rows),
    lab = study_add_custom_labset(s, def$title, def$rows), study_add_custom_codeset(s, def$title, def$rows))
  s <- if (combine) study else add_set(study)
  set <- if (!combine) attr(s, "new_id")
  # A definition edited from or to a combined one leaves its old set behind.
  if (combine && !is.null(old)) {
    s$custom_codesets <- Filter(function(x) !identical(x$id, old), s$custom_codesets)
    if (!length(s$custom_codesets)) s$custom_codesets <- NULL
    old <- NULL
  }
  if (!is.null(old)) { # keep the old id, so every use of it follows the edit
    n <- length(s$custom_codesets)
    new <- s$custom_codesets[[n]]
    new$id <- old
    s$custom_codesets <- s$custom_codesets[-n]
    s$custom_codesets[[match(old, vapply(s$custom_codesets, `[[`, "", "id"))]] <- new
    set <- old
  }
  if (tr) {
    if (is.null(def$edit)) s$strategies[[def$role]] <- set # an edit keeps its uses
    attr(s, "new_id") <- set
    return(s)
  }
  s <- study_add_custom_variable(s, c(def[c("title", "what", "when")], list(set = set, from_day = def$from_day, days = def$days, rule = def$rule, parts = def$parts)))
  id <- attr(s, "new_id")
  if (!is.null(def$edit)) {
    n <- length(s$custom_variables)
    new <- s$custom_variables[[n]]
    new$id <- id <- def$edit
    s$custom_variables <- s$custom_variables[-n]
    s$custom_variables[[match(id, vapply(s$custom_variables, `[[`, "", "id"))]] <- new
  } else if (!isTRUE(def$keep_only)) {
    # A combined definition takes the place of its parts, which would
    # otherwise be required, or adjusted for, on their own as well.
    parts <- as.character(unlist(def$parts))
    without <- function(x) Filter(function(i) !i %in% parts, x %||% list())
    if (def$role == "covariate") {
      s$covariates <- c(without(s$covariates), list(id))
    } else if (def$role == "eligibility") {
      # a combination of definitions that were all left out is left out too
      k <- if (length(parts) && all(parts %in% unlist(s$eligibility$exclude_vars))) "exclude_vars" else "require_vars"
      for (b in c("require_vars", "exclude_vars")) if (length(s$eligibility[[b]])) s$eligibility[[b]] <- without(s$eligibility[[b]])
      s$eligibility[[k]] <- c(s$eligibility[[k]], list(id))
    } else {
      s[[if (def$role == "outcome") "outcome" else "exposure"]]$variable <- id
    }
  }
  attr(s, "new_id") <- id
  s
}

#' The saved definitions that belong on a screen
#' @return a named character vector: title -> id
#' @keywords internal
study_definitions <- function(study, role) {
  if (.is_treatment_role(role)) {
    x <- Filter(function(cs) identical(.set_kind(cs), "medication") && !any(vapply(study$custom_variables %||% list(),
      function(v) identical(v$set, cs$id), TRUE)), study$custom_codesets %||% list())
  } else {
    # what is known at admission can also decide who is in the study
    want <- if (identical(role, "eligibility")) "covariate" else role
    x <- Filter(function(v) want %in% .cv_roles(v, study), study$custom_variables %||% list())
  }
  stats::setNames(vapply(x, `[[`, "", "id"), vapply(x, `[[`, "", "title"))
}

#' Read a saved definition back into the builder
#' @keywords internal
study_definition <- function(study, id, role) {
  tr <- .is_treatment_role(role)
  v <- if (tr) list(title = names(which(study_definitions(study, role) == id)), what = "med", set = id) else
    Filter(function(v) identical(v$id, id), study$custom_variables)[[1]]
  c(v[intersect(names(v), c("title", "what", "when", "from_day", "days", "rule", "parts"))],
    list(role = role, rows = if (!is.null(v$set)) study_custom_codesets(study)[[v$set]], edit = id))
}

#' Delete a saved definition, its uses, and its code set if nothing else uses it
#' @keywords internal
study_drop_definition <- function(study, id, role) {
  if (.is_treatment_role(role)) {
    if (identical(study$strategies$treat, id)) study$strategies$treat <- NULL
    if (identical(study$strategies$control, id)) study$strategies$control <- "none"
    set <- id
  } else {
    set <- Filter(function(v) identical(v$id, id), study$custom_variables)[[1]]$set
    study <- study_drop_custom_variable(study, id)
  }
  if (!is.null(set) && !length(.set_uses(study, set))) study <- study_drop_custom_codeset(study, set)
  study
}

# What is still missing before a definition can be previewed or saved; NULL
# when nothing is.
.def_missing <- function(def) {
  d <- def$rows
  if (identical(def$what, "combine")) {
    if (length(unique(unlist(def$parts))) < 2L) return("Tick at least two saved definitions to combine.")
  } else if (is.null(d) || !nrow(d)) {
    return(switch(def$what, med = "Include at least one class or drug first.", lab = "Add at least one lab first.", "Add at least one code first."))
  } else if (identical(def$what, "lab")) {
    if (sum(d$field == "unit") != 1L) return("Choose the unit to use.")
    if (!isTRUE(is.finite(def$rule$value %||% NA)) || (identical(def$rule$op, "between") && !isTRUE(is.finite(def$rule$value2 %||% NA)))) {
      return("Enter the number to compare the result with.")
    }
  }
  if (!nzchar(trimws(def$title %||% ""))) return("Give it a name; it appears in the tables and the methods.")
  if (!.is_treatment_role(def$role) && is.null(def$when)) return("Choose when it counts.")
  NULL
}

#' One definition in a sentence, the same words on screen and in the exports
#' @param v a custom variable
#' @param study the `pe_study` it is in
#' @param set_words FALSE to leave out the list of codes or drugs
#' @keywords internal
cv_sentence <- function(v, study, set_words = TRUE) {
  df <- if (!is.null(v$set)) study_custom_codesets(study)[[v$set]]
  what <- if (!set_words) "in this list" else if (!is.null(df)) .set_words(df)
  t <- sprintf("\u201c%s\u201d", v$title)
  if (identical(v$what, "combine")) {
    parts <- vapply(.cv_parts(v), function(id) sprintf("\u201c%s\u201d", .cv_get(study, id)$title), "")
    return(sprintf("%s means %s of these: %s.", t, if (identical(v$when, "all")) "all" else "at least one", .fmt_list(parts)))
  }
  if (identical(v$what, "lab")) return(.lab_sentence(v, df, t, what))
  switch(paste0(v$what, ".", v$when),
    dx.baseline = sprintf("%s means a diagnosis present on admission, or recorded in the %d days before admission: %s.", t, PE_LOOKBACK_DAYS, what),
    dx.principal = sprintf("%s means the principal diagnosis of the study admission was one of: %s. Admissions with no principal diagnosis recorded count as no.", t, what),
    dx.complication = sprintf("%s means a diagnosis marked as not present on admission during the study admission: %s. Codes with a blank or unknown mark don't count.", t, what),
    readmit.after_discharge = sprintf(paste("%s means another inpatient admission to a CHS hospital within %d days of discharge",
      if (identical(v$rule$position, "poa_any")) "with a diagnosis, in any position and present on admission, from: %s." else
        "whose principal diagnosis was one of: %s. Admissions with no principal diagnosis recorded don't count."), t, as.integer(v$days), what),
    med.active_t0 = sprintf(paste("%s means an outpatient prescription that started before admission and was still running at admission",
      "(one with no stop date counts for %d days): %s."), t, PE_LOOKBACK_DAYS, what),
    med.baseline = sprintf("%s means any order, inpatient or outpatient, that started in the %d days before admission: %s.", t, PE_LOOKBACK_DAYS, what),
    med.stay_after = sprintf(paste("%s means a first inpatient order that started on day %d after admission or later, during the stay: %s.",
      "Patients whose first order came before that day were left out."), t, as.integer(v$from_day), what),
    med.within = sprintf(paste("%s means a first order, inpatient or outpatient, that started from day %d to day %d after admission: %s.",
      "Patients whose first order came before day %d were left out."), t, as.integer(v$from_day), as.integer(v$days), what, as.integer(v$from_day)))
}

.lab_sentence <- function(v, df, t, what) {
  change <- identical(v$rule$type, "change")
  which_one <- sprintf("the %s result", v$rule$stat %||% "latest")
  if (identical(v$when, "baseline")) {
    return(sprintf(paste("%s means the latest result from %d days before admission through the admission day %s (the first result of the admission day,",
      "when there were several): %s."), t, PE_LOOKBACK_DAYS, .lab_rule_words(v$rule, df), what))
  }
  when <- if (identical(v$when, "stay_after")) sprintf("from day %d after admission to discharge", as.integer(v$from_day)) else
    sprintf("from day %d to day %d after admission", as.integer(v$from_day), as.integer(v$days))
  paste0(sprintf("%s means %s %s %s: %s.", t, which_one, when, .lab_rule_words(v$rule, df), what),
    if (change) sprintf(" The baseline was the latest result from %d days before admission through the admission day.", PE_LOOKBACK_DAYS) else "")
}

#' A code list in words
#' @keywords internal
codeset_words <- function(df) {
  paste0(icd_dot(df$code), ifelse(df$match == "prefix", " (and its subcodes)", ""), collapse = ", ")
}

# The definition's own sentence and data limits, for the screen.
.def_words <- function(study, def) {
  s <- study_with_definition(study, def)
  id <- attr(s, "new_id")
  if (.is_treatment_role(def$role)) {
    return(list(sentence = sprintf("\u201c%s\u201d means an order for: %s.", def$title, medset_words(study_custom_codesets(s)[[id]])),
      limit = help_text("builder.limit_treatment")))
  }
  v <- .cv_get(s, id)
  list(sentence = cv_sentence(v, s), limit = .cv_entry(v, s)$caveat)
}

#' Preview a definition: matched drugs and overall counts
#'
#' Never an outcome count by group (M8 design, rule 7): the counts are for the
#' whole cohort, and a treatment's preview shows group sizes only.
#' @param con a connection from [pe_build_db()]
#' @param study the study being edited
#' @param def a definition
#' @param lib from [lib_load()]
#' @return a list: `lines` (character), `drugs` (tibble or NULL)
#' @keywords internal
builder_preview <- function(con, study, def, lib = lib_load()) {
  fmt <- function(n) format(n, big.mark = ",")
  med <- identical(def$what, "med")
  p <- if (med) med_preview(con, .normalize_codeset(def$rows))
  lab <- if (identical(def$what, "lab")) lab_preview(con, def$rows)
  drugs <- p$drugs
  if (length(p$near)) attr(drugs, "near") <- p$near
  lines <- if (med) sprintf("%s patients in this download have a matching order at any time.", fmt(p$patients)) else if (!is.null(lab)) c(
    sprintf("%s patients in this download have a usable result at any time%s.", fmt(lab$patients),
      if (length(lab$labs)) paste0(", under the names: ", paste(utils::head(lab$labs, 10L), collapse = "; ")) else ""),
    if (lab$other_unit) sprintf("%s results are in another unit and are not used.", fmt(lab$other_unit)),
    if (lab$text) sprintf("%s results are text, not numbers, and are not used.", fmt(lab$text)))
  s <- study_with_definition(study, def)
  id <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  if (is.null(s$eligibility$index_codeset)) return(list(lines = lines, drugs = drugs))
  tr <- .is_treatment_role(def$role)
  if (tr && is.null(s$strategies$treat)) return(list(lines = lines, drugs = drugs))
  s$covariates <- list()
  s$describe <- list()
  # count everyone the definition could keep or leave out
  for (k in c("require_vars", "exclude_vars")) if (length(s$eligibility[[k]])) s$eligibility[[k]] <- Filter(function(x) !identical(x, id), s$eligibility[[k]])
  if (!identical(def$role, "outcome")) s$outcome$variable <- if (tr && .tz_discharge(s)) "readmit_30d" else if (tr && .is_duration(s)) "death_30d" else "inhospital_death"
  if (!tr) {
    # count the definition in the cohort before any treatment rule
    s["strategies"] <- list(NULL)
    s["analysis"] <- list(NULL)
    s$pathway <- "association"
    s$unit <- if (identical(study$pathway, "tte")) "index_admission" else study$unit
    s$time_zero$anchor <- "admission_date"
    s$exposure$variable <- "admission_year"
    if (identical(def$role, "exposure_a")) s$exposure$variable <- id else if (def$role %in% c("covariate", "eligibility")) s$covariates <- list(id) else s$outcome$variable <- id
  }
  v <- study_validate(s, lib)
  if (!v$ok) return(list(lines = c(lines, v$errors), drugs = drugs))
  b <- build_analytic(con, s, lib)
  if (tr) {
    lines <- c(lines, sprintf("In your study: %s patients in the intervention group (%s) and %s in the comparison group (%s).",
      fmt(sum(b$data$treated %in% TRUE)), .strategy_label(s), fmt(sum(!b$data$treated %in% TRUE)), .control_label(s)),
      b$checks$message[b$checks$check != "washout_history"])
  } else {
    x <- b$data[[id]]
    unit <- if (identical(s$unit, "all_admissions")) "admissions" else "patients"
    early <- if (identical(def$role, "outcome")) b$data[["started_early"]] %in% TRUE
    if (!length(early)) early <- rep(FALSE, length(x))
    unknown <- sum(is.na(x) & !early)
    lines <- c(lines, sprintf("In your study: %s of %s %s are \u201cyes\u201d.", fmt(sum(x %in% TRUE)), fmt(length(x)), unit),
      if (any(early)) sprintf("%s already had it before counting starts, so they would leave the study: it isn't new.", fmt(sum(early))),
      if (unknown) sprintf("For %s it is not known or not measured.", fmt(unknown)))
  }
  list(lines = lines, drugs = drugs)
}
