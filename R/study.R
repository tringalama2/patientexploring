# The study file: every choice a resident makes, as data (dev spec 5.1).
# It holds codes, choices and versions only: never a patient ID, date or count.

# 2: medication code sets and custom variables (plan M8). Version 1 files open
# unchanged; saving stamps the current version.
# 3: the admission type filter and the optional reports (plan M6).
# 4: lab sets, lab, readmission and combined definitions, and definitions
# that decide who is in the study (plan M8 part 2).
# 5: comparisons of treatment duration (plan M8 part 3).
PE_STUDY_SCHEMA <- 5L

#' A new study with defaults filled in
#' @param pathway `"association"` (pathway A) or `"tte"` (pathway B, target trial emulation)
#' @return a `pe_study` list
#' @keywords internal
study_new <- function(pathway = "association") {
  structure(list(
    schema_version = PE_STUDY_SCHEMA,
    app_version = .pe_version(),
    title = "",
    pathway = pathway,
    unit = "index_admission",
    eligibility = list(
      index_codeset = NULL, dx_position = "poa_any", include_observation = FALSE,
      age_min = 18L, age_max = NULL, exclusions = list(),
      # "any", "icu_only" or "no_icu": the stay's admitting unit (Steve, 2026-12-21)
      icu_admission = "any",
      # "all" or "nonelective" (plan M6)
      admission_types = "all"
    ),
    time_zero = list(anchor = "admission_date"),
    exposure = list(variable = NULL),
    outcome = list(variable = NULL),
    covariates = list(),
    describe = list(),
    export = list(suppress_small_cells = TRUE),
    # Optional extra reports (plan M6): the difference in average length of
    # stay in days, and a p for trend on Table 1 rows by admission year.
    report = list(mean_difference = FALSE, trend = FALSE),
    # Pathway B only (dev spec 5.1): treat vs. no treatment within the grace
    # period, new users only, IPTW with stabilized weights for the ATE.
    strategies = if (identical(pathway, "tte")) {
      list(treat = NULL, control = "none", grace_days = PE_GRACE_DAYS, new_user_days = PE_NEW_USER_DAYS)
    },
    analysis = if (identical(pathway, "tte")) list(estimand = "ATE", method = "iptw_stabilized")
  ), class = "pe_study")
}

# TRUE when time zero is the discharge date (plan M7).
.tz_discharge <- function(study) identical(study$time_zero$anchor %||% "admission_date", "discharge_date")

# TRUE when the comparison group is a second treatment (plan M7).
.active_comparator <- function(study) !identical(study$strategies$control %||% "none", "none")

#' Check a study against the library and the timing rules
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @param extra_codesets ids of code sets supplied at run time (tests)
#' @return a `pe_validation` list: `ok`, `errors`, `warnings` (plain language,
#'   shown to the resident as they are)
#' @keywords internal
study_validate <- function(study, lib, extra_codesets = character()) {
  lib <- lib_for_study(study, lib)
  cs <- .codesets_for(study)
  extra_codesets <- setdiff(extra_codesets, cs$id)
  if (length(extra_codesets)) {
    cs <- rbind(cs, tibble::tibble(
      id = extra_codesets, title = extra_codesets, kind = "codes", file = "", version = 1L,
      source_citation = "", draft = FALSE, methods_note = "", role = ""
    ))
  }
  err <- c(.custom_problems(study), .custom_var_problems(study))
  warn <- character(0)
  e <- study$eligibility %||% list()
  used_sets <- character(0)

  tte <- identical(study$pathway, "tte")
  if (!tte && !identical(study$pathway, "association")) {
    err <- c(err, "Choose the kind of question: an association, or a treatment decision.")
  }
  if (tte && !identical(study$unit, "index_admission")) {
    err <- c(err, "A treatment-decision study uses each patient's first qualifying admission only.")
  }
  if (!(study$unit %||% "") %in% c("index_admission", "all_admissions")) {
    err <- c(err, "Choose the unit of analysis: first admission per patient, or every qualifying admission.")
  }
  check_set <- function(id, what) {
    if (!id %in% cs$id) return(sprintf("%s uses an unknown code set (%s).", what, id))
    k <- cs$kind[match(id, cs$id)]
    if (k %in% c("medication", "lab")) return(sprintf("%s must be a diagnosis code set, not a %s.", what, if (k == "lab") "lab" else "medication"))
    used_sets <<- c(used_sets, id)
    NULL
  }
  if (is.null(e$index_codeset)) {
    err <- c(err, "Choose the diagnosis that defines the cohort.")
  } else {
    err <- c(err, check_set(e$index_codeset, "The cohort diagnosis"))
  }
  if (!(e$dx_position %||% "") %in% c("poa_any", "principal")) {
    err <- c(err, "Choose the diagnosis rule: present on admission, or principal diagnosis only.")
  }
  ok_age <- function(x) is.null(x) || (is.numeric(x) && length(x) == 1L && x == round(x) && x >= 0 && x <= PE_AGE_CAP)
  if (!ok_age(e$age_min) || !ok_age(e$age_max)) {
    err <- c(err, sprintf("Ages must be whole numbers from 0 to %d (PEDB records older ages as %d).", PE_AGE_CAP, PE_AGE_CAP))
  } else if (!is.null(e$age_min) && !is.null(e$age_max) && e$age_min > e$age_max) {
    err <- c(err, "The youngest age is above the oldest age.")
  }
  for (x in e$exclusions) err <- c(err, check_set(x, "An exclusion"))
  # Further diagnoses every admission must also carry, present on admission
  # (plan M7: heart failure AND iron deficiency).
  for (x in e$also_required) err <- c(err, check_set(x, "A required diagnosis"))
  if (length(intersect(as.character(unlist(e$also_required)), as.character(unlist(e$exclusions))))) {
    err <- c(err, "A diagnosis can't be both required and excluded.")
  }
  if (!(e$icu_admission %||% "any") %in% c("any", "icu_only", "no_icu")) {
    err <- c(err, "Choose which stays to keep by ICU admission: all, ICU admissions only, or no ICU admissions.")
  }

  if (!(e$admission_types %||% "all") %in% c("all", "nonelective")) {
    err <- c(err, "Choose which admissions to keep: all, or non-elective only.")
  } else if (identical(e$admission_types, "nonelective")) used_sets <- c(used_sets, PE_ADMISSION_TYPE_SET)

  # the code sets behind a variable, its parts included
  sets_of <- function(id) as.character(unlist(lapply(.with_parts(study, id), function(x) lib[[x]]$params$codeset)))
  # Definitions that decide who is in the study (plan M8 task 11)
  elig <- list(require_vars = as.character(unlist(e$require_vars)), exclude_vars = as.character(unlist(e$exclude_vars)))
  for (x in unique(unlist(elig))) {
    v <- lib[[x]]
    if (is.null(v) || !isTRUE(v$custom)) {
      err <- c(err, "A definition that decides who is in the study isn't one you built.")
    } else if (!"covariate" %in% v$roles) {
      err <- c(err, sprintf("%s isn't known at admission, so it can't decide who is in the study.", v$label))
    } else {
      used_sets <- c(used_sets, sets_of(x))
      if (x %in% c(study$exposure$variable, unlist(study$covariates))) {
        err <- c(err, sprintf("%s decides who is in the study, so it is the same for every patient; it can't also be the exposure or a covariate.", v$label))
      }
    }
  }
  if (length(intersect(elig$require_vars, elig$exclude_vars))) err <- c(err, "A definition can't be both required and excluded.")

  check_var <- function(id, role, what) {
    if (is.null(id)) return(sprintf("Choose %s.", what))
    v <- lib[[id]]
    if (is.null(v)) return(sprintf("%s is an unknown variable (%s).", tools::toTitleCase(sub("^an? ", "", what)), id))
    # Anything that can be adjusted for can also be described in Table 1.
    if (!role %in% v$roles && !(role == "describe" && "covariate" %in% v$roles)) {
      # The timing reason explains more than "not allowed", when there is one.
      why <- if (role == "covariate" && !is.null(v$why_not_covariate)) paste(sprintf("%s can't be a covariate.", v$label), v$why_not_covariate)
      return(why %||% timing_check(v, role) %||% sprintf("%s can't be used as %s.", v$label, what))
    }
    used_sets <<- c(used_sets, sets_of(id))
    timing_check(v, role)
  }
  if (tte) {
    st <- study$strategies %||% list()
    if (!is.null(study$exposure$variable)) {
      err <- c(err, "A treatment-decision study compares treatments, so it has no separate exposure; clear the exposure.")
    }
    if (is.null(st$treat)) {
      err <- c(err, "Choose the treatment (the intervention).")
    } else if (!st$treat %in% cs$id[cs$role %in% PE_STRATEGY_ROLES]) {
      err <- c(err, "That code set can't define a treatment; choose a medication from the list.")
    } else {
      used_sets <- c(used_sets, st$treat)
    }
    # Active comparator (plan M7): the comparison group is a second
    # medication strategy instead of no treatment.
    ctl <- st$control %||% "none"
    if (!identical(ctl, "none")) {
      if (!ctl %in% cs$id[cs$role %in% PE_STRATEGY_ROLES] || !identical(cs$kind[match(ctl, cs$id)], "medication")) {
        err <- c(err, "The comparison treatment must be a medication from the list, or no treatment.")
      } else if (identical(ctl, st$treat)) {
        err <- c(err, "The intervention and the comparison treatment are the same; choose a different comparison.")
      } else {
        used_sets <- c(used_sets, ctl)
        if (!is.null(st$treat) && identical(tolower(.set_label(study, st$treat)), tolower(.set_label(study, ctl)))) {
          err <- c(err, "The two treatments have the same name; rename one so the tables can tell them apart.")
        }
      }
    }
    err <- c(err, timing_check_strategy(st$grace_days, st$new_user_days))
    ov <- lib[[study$outcome$variable %||% ""]]
    # Time zero at discharge (plan M7, Steve 2026-12-21): follow-up starts at
    # discharge, so the outcome must be counted from discharge too.
    if (.is_duration(study)) err <- c(err, .duration_problems(study, lib))
    if (.tz_discharge(study) && !is.null(ov) && !identical(ov$anchor %||% "t0", "discharge")) {
      err <- c(err, sprintf("%s is counted from admission; with time zero at discharge, choose an outcome counted from discharge, such as readmission.", ov$label))
    }
    if (!is.null(ov) && any(sets_of(study$outcome$variable) %in% c(st$treat, ctl))) {
      err <- c(err, sprintf("%s is the treatment itself, so it can't be the outcome; choose another outcome.", ov$label))
    }
    for (cv in as.character(unlist(study$covariates))) {
      if (any(sets_of(cv) %in% c(st$treat, ctl))) {
        err <- c(err, sprintf("%s is the treatment itself, so it can't be a covariate.", lib[[cv]]$label))
      }
    }
    # An order inside the grace period can be part of the treatment decision,
    # so a medication outcome starts counting after it (M8 design, rule 2).
    if (!is.null(ov$params$from_day) && is.numeric(st$grace_days) && ov$params$from_day <= st$grace_days) {
      err <- c(err, sprintf("%s must start counting after the grace period (day %d or later).", ov$label, as.integer(st$grace_days) + 1L))
    }
    if (!is.null(ov) && !identical(ov$kind, "binary")) {
      err <- c(err, sprintf("%s isn't a yes/no outcome; a treatment-decision study reports risks, so choose a yes/no outcome.", ov$label))
    }
  } else {
    err <- c(err, check_var(study$exposure$variable, "exposure_a", "an exposure"))
  }
  if (!(study$time_zero$anchor %||% "admission_date") %in% c("admission_date", "discharge_date", if (.is_duration(study)) "treatment_start")) {
    err <- c(err, "Time zero must be the admission date or the discharge date.")
  } else if (!tte && .tz_discharge(study)) {
    err <- c(err, "Time zero at discharge is for treatment-decision questions only; an association question starts at admission.")
  }
  err <- c(err, check_var(study$outcome$variable, "outcome", "an outcome"))
  covs <- as.character(unlist(study$covariates))
  for (cv in covs) err <- c(err, check_var(cv, "covariate", "a covariate"))
  if (anyDuplicated(covs)) err <- c(err, "A covariate is listed more than once.")
  for (dv in as.character(unlist(study$describe))) err <- c(err, check_var(dv, "describe", "a Table 1 variable"))
  if (!is.null(study$exposure$variable) && study$exposure$variable %in% covs) {
    lab <- lib[[study$exposure$variable]]$label %||% study$exposure$variable
    err <- c(err, sprintf("%s is both the exposure and a covariate; remove it from the covariates.", lab))
  }

  # Two variables that measure the same thing (library `overlaps`, plan M6).
  for (cv in intersect(covs, .overlapping(lib, study$exposure$variable))) {
    err <- c(err, sprintf("%s measures the same thing as the exposure; remove it from the covariates.", lib[[cv]]$label))
  }
  warn <- c(warn, .overlap_warnings(lib, covs))

  # A copy of the exposure under another name is still the exposure.
  .cv_same <- function(a, b) {
    f <- function(id) Filter(function(v) identical(v$id, id), study$custom_variables %||% list())
    a <- f(a); b <- f(b)
    if (!length(a) || !length(b) || is.null(lib[[a[[1]]$id]]) || is.null(lib[[b[[1]]$id]])) return(FALSE)
    sets <- study_custom_codesets(study)
    key <- function(v) list(v$what, v$when, if (identical(v$what, "combine")) sort(unique(.cv_parts(v))) else
      sort(do.call(paste, unname(as.list(sets[[v$set]])))), if (identical(v$what, "lab")) lapply(v$rule[order(names(v$rule))], as.character))
    identical(key(a[[1]]), key(b[[1]]))
  }
  for (cv in setdiff(covs, study$exposure$variable)) if (.cv_same(cv, study$exposure$variable %||% "")) {
    err <- c(err, sprintf("%s has the same definition as the exposure; remove it from the covariates.", lib[[cv]]$label))
  }

  # A covariate that is one part of a combined exposure (or built on it)
  # explains away some of what the exposure means.
  ex <- study$exposure$variable %||% ""
  for (cv in covs) if (!identical(cv, ex) && !is.null(lib[[cv]]) && (cv %in% .with_parts(study, ex) || ex %in% .with_parts(study, cv))) {
    warn <- c(warn, sprintf("%s and the exposure share a definition, so adjusting for it can distort the result.", lib[[cv]]$label))
  }

  drafts <- cs$title[cs$id %in% unique(used_sets) & cs$draft]
  warn <- c(warn, if (length(drafts)) paste("Uses an unreviewed code set:", drafts))
  structure(list(ok = length(err) == 0L, errors = err, warnings = warn), class = "pe_validation")
}

# Variables that measure the same thing as `id`, declared in either direction.
.overlapping <- function(lib, id) {
  if (is.null(id)) return(character(0))
  back <- names(lib)[vapply(lib, function(v) id %in% unlist(v$overlaps), TRUE)]
  unique(c(as.character(unlist(lib[[id]]$overlaps)), back))
}

.overlap_warnings <- function(lib, covs) {
  unlist(lapply(covs, function(cv) vapply(intersect(as.character(unlist(lib[[cv]]$overlaps)), covs), function(o)
    sprintf("%s and %s measure the same thing; adjust for one of them.", lib[[cv]]$label, lib[[o]]$label), "")), use.names = FALSE)
}

#' Save a study as JSON
#' @param study a `pe_study`
#' @param path file to write
#' @keywords internal
study_write <- function(study, path) {
  study$schema_version <- max(PE_STUDY_SCHEMA, study$schema_version %||% 1L)
  writeLines(jsonlite::toJSON(unclass(study), auto_unbox = TRUE, null = "null", pretty = TRUE), path, useBytes = TRUE)
  invisible(path)
}

#' Open a saved study
#' @param path a study JSON file
#' @return a `pe_study`
#' @keywords internal
study_read <- function(path) {
  s <- jsonlite::read_json(path, simplifyVector = FALSE)
  v <- s$schema_version
  if (is.numeric(v) && length(v) == 1L && !is.na(v) && v > PE_STUDY_SCHEMA) {
    stop("This study was saved by a newer version of the app. Update the app to open it.", call. = FALSE)
  }
  structure(s, class = "pe_study")
}

# Shape check for a study read from disk (review finding 3). A hand-edited or
# older file is merged onto study_new() defaults, then every field is
# type-checked; anything else returns NULL so the app can refuse it in plain
# words instead of erroring later in a screen.
.is_id <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
.is_opt_id <- function(x) is.null(x) || .is_id(x)
.is_id_list <- function(x) is.list(x) && all(vapply(x, .is_id, TRUE))
.is_opt_num <- function(x) is.null(x) || (is.numeric(x) && length(x) == 1L && !is.na(x))

study_fill_defaults <- function(s) {
  if (!is.list(s)) return(NULL)
  v <- s$schema_version
  if (!is.numeric(v) || length(v) != 1L || is.na(v) || v < 1 || v > PE_STUDY_SCHEMA) return(NULL)
  d <- unclass(study_new(if (.is_id(s$pathway)) s$pathway else "association"))
  for (k in c("eligibility", "time_zero", "exposure", "outcome", "export", "report")) {
    if (!is.null(s[[k]]) && (!is.list(s[[k]]) || (length(s[[k]]) && is.null(names(s[[k]]))))) return(NULL)
    s[[k]] <- utils::modifyList(d[[k]], s[[k]] %||% list(), keep.null = TRUE)
  }
  for (k in c("strategies", "analysis")) {
    if (is.null(d[[k]])) next
    if (!is.null(s[[k]]) && (!is.list(s[[k]]) || (length(s[[k]]) && is.null(names(s[[k]]))))) return(NULL)
    s[[k]] <- utils::modifyList(d[[k]], s[[k]] %||% list(), keep.null = TRUE)
  }
  for (k in setdiff(names(d), names(s))) s[k] <- list(d[[k]])
  e <- s$eligibility
  ok <- .is_id(s$pathway) && .is_id(s$unit) && (is.null(s$title) || (is.character(s$title) && length(s$title) == 1L)) &&
    .is_opt_id(e$index_codeset) && .is_id(e$dx_position) && is.logical(e$include_observation) &&
    length(e$include_observation) == 1L && .is_opt_num(e$age_min) && .is_opt_num(e$age_max) &&
    .is_id_list(e$exclusions %||% list()) && .is_id_list(e$also_required %||% list()) &&
    .is_id_list(e$require_vars %||% list()) && .is_id_list(e$exclude_vars %||% list()) && (is.null(e$icu_admission) || .is_id(e$icu_admission)) &&
    (is.null(e$admission_types) || .is_id(e$admission_types)) &&
    is.logical(s$report$mean_difference) && is.logical(s$report$trend) &&
    .is_id(s$time_zero$anchor) &&
    .is_opt_id(s$exposure$variable) && .is_opt_id(s$outcome$variable) &&
    .is_id_list(s$covariates %||% list()) && .is_id_list(s$describe %||% list())
  if (identical(s$pathway, "tte")) {
    st <- s$strategies
    ok <- ok && .is_opt_id(st$treat) && .is_id(st$control) && .is_opt_num(st$grace_days) && .is_opt_num(st$new_user_days) &&
      (is.null(st$duration) || (is.list(st$duration) && !is.null(names(st$duration)) && all(vapply(st$duration, .is_opt_num, TRUE)))) &&
      .is_id(s$analysis$estimand) && .is_id(s$analysis$method)
  }
  ok <- ok && (is.null(s$custom_codesets) || (is.list(s$custom_codesets) && all(vapply(s$custom_codesets, .set_shape_ok, TRUE)))) &&
    (is.null(s$custom_variables) || (is.list(s$custom_variables) && all(vapply(s$custom_variables, .cv_shape_ok, TRUE))))
  if (!isTRUE(ok)) return(NULL)
  structure(s, class = "pe_study")
}
