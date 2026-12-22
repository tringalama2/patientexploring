# Custom variables (M8 design sections 5 and 6): treatments, outcomes and
# covariates an investigator builds in the app. A custom variable is a library
# entry that lives in the study file: what (diagnosis or medication), which
# custom code set, and when it counts. lib_for_study() turns each one into an
# ordinary library entry, so compile, Table 1, the models and the outputs
# treat it like a shipped variable, and its window comes from `when`, never
# from the file, so a hand-edited study can't move it across time zero.

PE_CUSTOM_VAR_RE <- "^custom_var_[0-9]+$"
PE_CUSTOM_GROUP <- "Your own definitions"

# One row per kind of definition: the roles it may play, its window and its
# SQL template. `days` and `from_day` say which numbers it needs.
.cv_rules <- function() {
  list(
    dx.baseline = list(kind = "icd10", roles = c("covariate", "exposure_a"), template = "dx_flag_baseline",
      label = "On admission, or in the year before"),
    dx.principal = list(kind = "icd10", roles = c("exposure_a", "describe"), template = "dx_flag_principal",
      label = "The principal diagnosis of the study admission"),
    dx.complication = list(kind = "icd10", roles = "outcome", template = "dx_complication",
      label = "Arose during the stay (a complication)"),
    med.active_t0 = list(kind = "medication", roles = c("covariate", "exposure_a"), template = "med_active_t0",
      label = "Taking it at admission (an outpatient prescription still running)"),
    med.baseline = list(kind = "medication", roles = c("covariate", "exposure_a"), template = "med_lookback",
      label = "Any order in the year before admission"),
    med.stay_after = list(kind = "medication", roles = "outcome", template = "med_start_after", from_day = TRUE,
      label = "First ordered during the stay"),
    med.within = list(kind = "medication", roles = "outcome", template = "med_start_after", from_day = TRUE, days = TRUE,
      label = "First ordered within a number of days of admission")
  )
}
.cv_rule <- function(v) .cv_rules()[[paste0(v$what %||% "", ".", v$when %||% "")]]

#' The choices of "when" a role allows
#' @param what `"dx"` or `"med"`
#' @param role `"covariate"`, `"exposure_a"`, `"describe"` or `"outcome"`
#' @return a named character vector: label -> `when`
#' @keywords internal
cv_windows <- function(what, role) {
  r <- .cv_rules()
  r <- r[startsWith(names(r), paste0(what, ".")) & vapply(r, function(x) role %in% x$roles, TRUE)]
  stats::setNames(sub("^[a-z]+\\.", "", names(r)), vapply(r, `[[`, "", "label"))
}

# The library entry of one custom variable.
.cv_entry <- function(v) {
  r <- .cv_rule(v)
  med <- identical(v$what, "med")
  key <- paste0(v$what, ".", v$when)
  window <- switch(key,
    dx.baseline = , med.active_t0 = list(start = -PE_LOOKBACK_DAYS, end = 0L),
    med.baseline = list(start = -PE_LOOKBACK_DAYS, end = -1L),
    dx.principal = "at_t0",
    dx.complication = , med.stay_after = "index_stay",
    med.within = list(start = as.integer(v$from_day), end = as.integer(v$days)))
  caveat <- switch(key,
    dx.principal = help_text("builder.limit_no_principal"),
    dx.complication = help_text("builder.limit_complication"),
    med.active_t0 = , med.baseline = help_text("builder.limit_med_history"),
    med.stay_after = , med.within = help_text("builder.limit_med_orders"),
    NULL)
  list(
    id = v$id, label = .custom_label(v$title), kind = "binary", roles = r$roles, window = window, template = r$template,
    group = PE_CUSTOM_GROUP, caveat = caveat, version = 1L, custom = TRUE,
    params = c(list(codeset = v$set), if (isTRUE(r$from_day)) list(from_day = as.integer(v$from_day)),
      if (isTRUE(r$days)) list(days = as.integer(v$days))),
    # A baseline medication that isn't found is "not known", not "no", when
    # the download doesn't cover the year before (design section 6, rule 9).
    needs = if (med && !"outcome" %in% r$roles) "reach",
    unknown_ok = med && !"outcome" %in% r$roles,
    why_not_covariate = if (identical(key, "dx.principal"))
      "About 3 in 10 admissions have no principal diagnosis recorded, and all of them would count as \u201cno\u201d.",
    # Medication outcomes are new starts: anyone already taking the drug at
    # admission can't have the outcome (rule 2).
    at_risk = if (med && "outcome" %in% r$roles) list(template = "med_on_at_t0",
      label = sprintf("Not already taking it at admission (%s)", v$title),
      excluded = sprintf("Already taking it at admission (%s)", v$title),
      methods = sprintf("Patients with an outpatient prescription running at admission for a drug in \u201c%s\u201d were excluded because they could not newly start it.", v$title))
  )
}

#' The shipped library plus a study's custom variables
#'
#' Safe to call more than once on the same library. A custom variable that is
#' broken is left out here and reported by [study_validate()].
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @return a `pe_library`
#' @keywords internal
lib_for_study <- function(study, lib = lib_load()) {
  old <- vapply(lib, function(e) isTRUE(e$custom), TRUE)
  if (any(old)) lib <- structure(unclass(lib)[!old], class = "pe_library")
  for (v in study$custom_variables %||% list()) {
    if (length(.cv_problems(v, study)) || !is.null(lib[[v$id]])) next
    lib[[v$id]] <- .cv_entry(v)
  }
  lib
}

#' Add a custom variable to a study
#' @param study a `pe_study`
#' @param v a list: `title`, `what`, `when`, `set` (a code set in the
#'   study), and `from_day` / `days` where the kind of definition needs them
#' @return the study, with the new id as `attr(, "new_id")`
#' @keywords internal
study_add_custom_variable <- function(study, v) {
  ids <- vapply(study$custom_variables %||% list(), function(x) x$id %||% "", "")
  n <- 1L
  while (paste0("custom_var_", n) %in% ids) n <- n + 1L
  r <- .cv_rule(v)
  new <- list(id = paste0("custom_var_", n), title = trimws(v$title %||% ""), what = v$what, set = v$set, when = v$when,
    rule = list(type = "any"))
  if (isTRUE(r$from_day)) new$from_day <- as.integer(v$from_day %||% 1L)
  if (isTRUE(r$days)) new$days <- as.integer(v$days)
  study$custom_variables <- c(study$custom_variables %||% list(), list(new))
  attr(study, "new_id") <- new$id
  study
}

#' Remove a custom variable and every use of it
#' @keywords internal
study_drop_custom_variable <- function(study, id) {
  study$custom_variables <- Filter(function(v) !identical(v$id, id), study$custom_variables)
  if (!length(study$custom_variables)) study$custom_variables <- NULL
  for (k in c("exposure", "outcome")) if (identical(study[[k]]$variable, id)) study[[k]]["variable"] <- list(NULL)
  for (k in c("covariates", "describe")) study[[k]] <- Filter(function(x) !identical(x, id), study[[k]])
  study
}

# Where a custom code set is used, in words; character(0) when it isn't.
.set_uses <- function(study, id) {
  e <- study$eligibility
  c(
    if (identical(e$index_codeset, id)) "the qualifying diagnosis",
    if (id %in% unlist(e$exclusions)) "an exclusion",
    if (id %in% unlist(e$also_required)) "a required diagnosis",
    if (identical(study$strategies$treat, id)) "the treatment",
    if (identical(study$strategies$control, id)) "the comparison treatment",
    vapply(Filter(function(v) identical(v$set, id), study$custom_variables %||% list()),
      function(v) sprintf("\u201c%s\u201d", v$title), "")
  )
}

#' Remove a custom code set, unless something still uses it
#' @return the study; an error of class `pe_set_in_use` when it is in use
#' @keywords internal
study_drop_custom_codeset <- function(study, id) {
  used <- .set_uses(study, id)
  if (length(used)) {
    stop(structure(class = c("pe_set_in_use", "error", "condition"),
      list(message = sprintf("This code set is still used by %s. Change that first.", .fmt_list(used)), call = NULL)))
  }
  study$custom_codesets <- Filter(function(x) !identical(x$id, id), study$custom_codesets)
  if (!length(study$custom_codesets)) study$custom_codesets <- NULL
  study
}

# Plain-language problems with one custom variable.
.cv_problems <- function(v, study) {
  if (!is.list(v)) return("A definition you built can't be read.")
  name <- if (is.character(v$title) && length(v$title) == 1L && nzchar(trimws(v$title))) sprintf("\u201c%s\u201d", v$title) else "A definition you built"
  if (!.is_id(v$id) || !grepl(PE_CUSTOM_VAR_RE, v$id)) return(sprintf("%s has an id the app didn't make.", name))
  if (!is.character(v$title) || length(v$title) != 1L || !nzchar(trimws(v$title))) return("A definition you built has no name.")
  if (!.is_id(v$what) || !.is_id(v$when) || is.null(r <- .cv_rule(v))) return(sprintf("%s has no rule the app knows for when it counts.", name))
  err <- character(0)
  sets <- study$custom_codesets %||% list()
  i <- match(v$set %||% "", vapply(sets, function(x) as.character(x$id %||% ""), ""))
  if (is.na(i)) {
    err <- c(err, sprintf("%s uses a code set that isn't in this study.", name))
  } else if (!identical(.set_kind(sets[[i]]), r$kind)) {
    err <- c(err, sprintf("%s needs a %s code set.", name, if (r$kind == "medication") "medication" else "diagnosis"))
  }
  whole <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x) && x == round(x)
  if (isTRUE(r$from_day) && (!whole(v$from_day) || v$from_day < 1 || v$from_day > PE_LOOKBACK_DAYS)) {
    err <- c(err, sprintf("%s must start counting on a whole day from 1 to %d after admission.", name, PE_LOOKBACK_DAYS))
  } else if (isTRUE(r$days) && (!whole(v$days) || v$days < v$from_day || v$days > PE_LOOKBACK_DAYS)) {
    err <- c(err, sprintf("%s must stop counting on a whole day from the day it starts to day %d.", name, PE_LOOKBACK_DAYS))
  }
  err
}

.custom_var_problems <- function(study) {
  vs <- study$custom_variables %||% list()
  err <- unlist(lapply(vs, .cv_problems, study = study))
  if (anyDuplicated(vapply(vs, function(v) as.character(v$id %||% ""), ""))) err <- c(err, "Two of the definitions you built have the same id.")
  err
}

# Shape check for a custom variable read from disk.
.cv_shape_ok <- function(v) {
  is.list(v) && .is_id(v$id) && is.character(v$title) && length(v$title) == 1L && .is_id(v$what) && .is_id(v$when) && .is_id(v$set) &&
    .is_opt_num(v$from_day) && .is_opt_num(v$days)
}
