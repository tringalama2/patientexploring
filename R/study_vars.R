# Custom variables (M8 design sections 5 and 6): treatments, outcomes and
# covariates an investigator builds in the app. A custom variable is a library
# entry that lives in the study file: what (diagnosis, medication, lab,
# readmission, or other definitions combined), which custom code set, when it
# counts, and for a lab the rule its result must meet. lib_for_study() turns each one into an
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
      label = "First ordered within a number of days of admission"),
    lab.baseline = list(kind = "lab", roles = c("covariate", "exposure_a"), template = "lab_baseline",
      label = "At admission (the latest result from the year before through the admission day)"),
    lab.stay_after = list(kind = "lab", roles = "outcome", template = "lab_outcome", from_day = TRUE,
      label = "During the stay"),
    lab.within = list(kind = "lab", roles = "outcome", template = "lab_outcome", from_day = TRUE, days = TRUE,
      label = "Within a number of days of admission"),
    readmit.after_discharge = list(kind = "icd10", roles = "outcome", template = "readmit_cause", days = TRUE,
      label = "Within a number of days of discharge"),
    # roles come from the parts (.cv_roles())
    combine.any = list(roles = c("covariate", "exposure_a", "outcome"), template = "combine", label = "Any of them"),
    combine.all = list(roles = c("covariate", "exposure_a", "outcome"), template = "combine", label = "All of them")
  )
}
.cv_rule <- function(v) .cv_rules()[[paste0(v$what %||% "", ".", v$when %||% "")]]

# One custom variable of a study by id, or NULL.
.cv_get <- function(study, id) {
  x <- Filter(function(v) identical(v$id, id), study$custom_variables %||% list())
  if (length(x)) x[[1]]
}
.cv_parts <- function(v) if (identical(v$what, "combine")) as.character(unlist(v$parts)) else character(0)

# Variables with the definitions they are combined from, each part before what
# uses it. A definition inside itself stops here and is reported by
# .cv_problems().
.with_parts <- function(study, ids) {
  out <- character(0)
  add <- function(id, path) {
    if (id %in% out || id %in% path) return()
    v <- .cv_get(study, id)
    for (p in if (is.null(v)) character(0) else .cv_parts(v)) add(p, c(path, id))
    out <<- c(out, id)
  }
  for (id in ids) add(id, character(0))
  out
}

# The roles a definition may play: for a combined one, those all parts share.
.cv_roles <- function(v, study) {
  r <- .cv_rule(v)$roles
  for (p in setdiff(.with_parts(study, .cv_parts(v)), v$id)) {
    x <- .cv_get(study, p)
    if (!identical(x$what, "combine")) r <- intersect(r, .cv_rule(x)$roles)
  }
  r
}

#' The choices of "when" a role allows
#' @param what `"dx"`, `"med"`, `"lab"`, `"readmit"` or `"combine"`
#' @param role `"covariate"`, `"exposure_a"`, `"describe"` or `"outcome"`
#' @return a named character vector: label -> `when`
#' @keywords internal
cv_windows <- function(what, role) {
  r <- .cv_rules()
  r <- r[startsWith(names(r), paste0(what, ".")) & vapply(r, function(x) role %in% x$roles, TRUE)]
  stats::setNames(sub("^[a-z]+\\.", "", names(r)), vapply(r, `[[`, "", "label"))
}

# The library entry of one custom variable.
.cv_entry <- function(v, study = NULL) {
  r <- .cv_rule(v)
  if (identical(v$what, "combine")) return(.cv_entry_combined(v, study))
  if (v$what %in% c("lab", "readmit")) return(.cv_entry_part2(v, r))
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

# Labs and cause-specific readmission (plan M8 part 2).
.cv_entry_part2 <- function(v, r) {
  lab <- identical(v$what, "lab")
  outcome <- identical(r$roles, "outcome")
  change <- identical(v$rule$type, "change")
  list(
    id = v$id, label = .custom_label(v$title), kind = "binary", roles = r$roles,
    window = switch(v$when, baseline = list(start = -PE_LOOKBACK_DAYS, end = 0L), stay_after = "index_stay",
      within = list(start = as.integer(v$from_day), end = as.integer(v$days)), after_discharge = list(start = 1L, end = as.integer(v$days))),
    template = r$template, group = PE_CUSTOM_GROUP, version = 1L, custom = TRUE,
    caveat = paste(c(help_text(if (!lab) "builder.limit_readmit" else if (outcome) "builder.limit_lab_outcome" else "builder.limit_lab_baseline"),
      if (lab && outcome) help_text(if (change) "builder.limit_lab_change" else "builder.limit_lab_cutoff")), collapse = " "),
    anchor = if (!lab) "discharge",
    params = c(list(codeset = v$set, rule = v$rule), if (isTRUE(r$from_day)) list(from_day = as.integer(v$from_day)),
      if (isTRUE(r$days)) list(days = as.integer(v$days))),
    unknown_ok = !outcome, unknown_label = if (!outcome) PE_NOT_MEASURED,
    # Outcomes that can be missing because nobody measured them get their own
    # check and a second analysis (design section 6, rule 4).
    may_be_unmeasured = lab && outcome,
    # its table says who already met it before counting started
    marks_early = lab && outcome
  )
}

# "Any of" or "all of" other definitions. Its window covers all its parts'.
.cv_entry_combined <- function(v, study) {
  parts <- lapply(.cv_parts(v), function(id) { x <- .cv_get(study, id); .cv_entry(x, study) })
  flag <- function(k) any(vapply(parts, function(e) isTRUE(e[[k]]), TRUE))
  roles <- .cv_roles(v, study)
  outcome <- identical(roles, "outcome")
  end <- max(vapply(parts, timing_horizon, 0L))
  from <- unlist(lapply(parts, function(e) e$params$from_day))
  list(
    id = v$id, label = .custom_label(v$title), kind = "binary", roles = roles, template = "combine",
    window = if (!outcome) list(start = -PE_LOOKBACK_DAYS, end = 0L) else if (end == 0L) "index_stay" else list(start = 1L, end = end),
    group = PE_CUSTOM_GROUP, version = 1L, custom = TRUE,
    caveat = paste(unique(unlist(lapply(parts, `[[`, "caveat"))), collapse = " "),
    anchor = parts[[1]]$anchor,
    params = c(list(parts = .cv_parts(v), op = if (identical(v$when, "all")) "and" else "or"), if (length(from)) list(from_day = min(from))),
    needs = if (any(vapply(parts, function(e) identical(e$needs, "reach"), TRUE))) "reach",
    unknown_ok = flag("unknown_ok"), unknown_label = if (flag("unknown_ok")) "Not known",
    may_be_unmeasured = flag("may_be_unmeasured"), marks_early = flag("marks_early")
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
    lib[[v$id]] <- .cv_entry(v, study)
  }
  lib
}

#' Add a custom variable to a study
#' @param study a `pe_study`
#' @param v a list: `title`, `what`, `when`, `set` (a code set in the
#'   study), `from_day` / `days` where the kind of definition needs them,
#'   `rule` for a lab, and `parts` (ids) for a combined definition
#' @return the study, with the new id as `attr(, "new_id")`
#' @keywords internal
study_add_custom_variable <- function(study, v) {
  ids <- vapply(study$custom_variables %||% list(), function(x) x$id %||% "", "")
  n <- 1L
  while (paste0("custom_var_", n) %in% ids) n <- n + 1L
  r <- .cv_rule(v)
  new <- list(id = paste0("custom_var_", n), title = trimws(v$title %||% ""), what = v$what, set = v$set, when = v$when,
    rule = if (identical(v$what, "lab")) v$rule else list(type = "any"))
  if (identical(v$what, "combine")) new$parts <- as.list(as.character(unlist(v$parts)))
  if (isTRUE(r$from_day)) new$from_day <- as.integer(v$from_day %||% 1L)
  if (isTRUE(r$days)) new$days <- as.integer(v$days)
  study$custom_variables <- c(study$custom_variables %||% list(), list(new))
  attr(study, "new_id") <- new$id
  study
}

#' Remove a custom variable and every use of it
#'
#' An error of class `pe_set_in_use` when another definition is built from it.
#' @keywords internal
study_drop_custom_variable <- function(study, id) {
  used <- Filter(function(v) id %in% .cv_parts(v), study$custom_variables %||% list())
  if (length(used)) {
    stop(structure(class = c("pe_set_in_use", "error", "condition"), list(call = NULL,
      message = sprintf("This definition is part of %s. Change that first.", .fmt_list(vapply(used, function(v) sprintf("\u201c%s\u201d", v$title), ""))))))
  }
  for (k in c("require_vars", "exclude_vars")) if (!is.null(study$eligibility[[k]]))
    study$eligibility[[k]] <- Filter(function(x) !identical(x, id), study$eligibility[[k]])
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
  if (identical(v$what, "combine")) return(.cv_problems_combined(v, study, name))
  err <- character(0)
  sets <- study$custom_codesets %||% list()
  i <- match(v$set %||% "", vapply(sets, function(x) as.character(x$id %||% ""), ""))
  if (is.na(i)) {
    err <- c(err, sprintf("%s uses a code set that isn't in this study.", name))
  } else if (!identical(.set_kind(sets[[i]]), r$kind)) {
    err <- c(err, sprintf("%s needs a %s code set.", name, switch(r$kind, medication = "medication", lab = "lab", "diagnosis")))
  }
  if (identical(v$what, "lab")) err <- c(err, .lab_rule_problems(v$rule, name, identical(r$roles, "outcome")))
  whole <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x) && x == round(x)
  if (identical(v$what, "readmit")) {
    if (!whole(v$days) || v$days < 1 || v$days > PE_LOOKBACK_DAYS) err <- c(err, sprintf("%s must count a whole number of days after discharge, from 1 to %d.", name, PE_LOOKBACK_DAYS))
    return(err)
  }
  if (isTRUE(r$from_day) && (!whole(v$from_day) || v$from_day < 1 || v$from_day > PE_LOOKBACK_DAYS)) {
    err <- c(err, sprintf("%s must start counting on a whole day from 1 to %d after admission.", name, PE_LOOKBACK_DAYS))
  } else if (isTRUE(r$days) && (!whole(v$days) || v$days < v$from_day || v$days > PE_LOOKBACK_DAYS)) {
    err <- c(err, sprintf("%s must stop counting on a whole day from the day it starts to day %d.", name, PE_LOOKBACK_DAYS))
  }
  err
}

.cv_problems_combined <- function(v, study, name) {
  parts <- .cv_parts(v)
  if (length(unique(parts)) < 2L) return(sprintf("%s needs at least two different definitions to combine.", name))
  # Follow the parts down: one that leads back here would never end.
  reach <- character(0)
  todo <- parts
  while (length(todo)) {
    id <- todo[1]
    todo <- todo[-1]
    if (identical(id, v$id)) return(sprintf("%s is built from itself.", name))
    if (id %in% reach) next
    reach <- c(reach, id)
    x <- .cv_get(study, id)
    if (is.null(x)) return(sprintf("%s uses a definition that isn't in this study.", name))
    if (is.list(x) && identical(x$what, "combine")) {
      if (!identical(x$when, "any") && !identical(x$when, "all") || length(unique(.cv_parts(x))) < 2L) return(sprintf("%s uses a definition that has a problem of its own.", name))
      todo <- c(todo, .cv_parts(x))
    } else if (length(.cv_problems(x, study))) {
      return(sprintf("%s uses a definition that has a problem of its own.", name))
    }
  }
  # a loop further down that doesn't pass through this one
  for (id in reach) if (id %in% .cv_below(study, id)) return(sprintf("%s uses a definition that is built from itself.", name))
  leaves <- Filter(function(x) !identical(x$what, "combine"), lapply(reach, .cv_get, study = study))
  roles <- Reduce(intersect, lapply(leaves, function(x) .cv_rule(x)$roles))
  if (!length(roles)) return(sprintf("%s mixes definitions from different times: combine outcomes with outcomes, and what is known at admission with the same.", name))
  if ("outcome" %in% roles) {
    if (any(vapply(leaves, function(x) identical(x$what, "med"), TRUE))) {
      return(sprintf("%s can't include a newly started medication, because patients already taking it leave the study.", name))
    }
    if (length(unique(vapply(leaves, function(x) identical(x$what, "readmit"), TRUE))) > 1L) {
      return(sprintf("%s mixes an outcome counted from admission with one counted from discharge.", name))
    }
  }
  character(0)
}
# Every definition underneath one, however deep.
.cv_below <- function(study, id) {
  seen <- character(0)
  todo <- .cv_parts(.cv_get(study, id))
  while (length(todo)) {
    x <- todo[1]
    todo <- todo[-1]
    if (x %in% seen) next
    seen <- c(seen, x)
    v <- .cv_get(study, x)
    if (is.list(v)) todo <- c(todo, .cv_parts(v))
  }
  seen
}

.custom_var_problems <- function(study) {
  vs <- study$custom_variables %||% list()
  err <- unlist(lapply(vs, .cv_problems, study = study))
  if (anyDuplicated(vapply(vs, function(v) as.character(v$id %||% ""), ""))) err <- c(err, "Two of the definitions you built have the same id.")
  err
}

# Shape check for a custom variable read from disk.
.cv_shape_ok <- function(v) {
  is.list(v) && .is_id(v$id) && is.character(v$title) && length(v$title) == 1L && .is_id(v$what) && .is_id(v$when) &&
    (if (identical(v$what, "combine")) .is_id_list(v$parts) else .is_id(v$set)) &&
    .is_opt_num(v$from_day) && .is_opt_num(v$days) &&
    (is.null(v$rule) || (is.list(v$rule) && all(vapply(v$rule, function(x) length(x) == 1L && is.atomic(x) && !is.na(x), TRUE))))
}
