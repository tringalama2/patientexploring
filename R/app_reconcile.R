# Keep a study consistent as the resident moves back and forth between screens
# (plan M4 task 5, review focus 1): a variable can't be both the exposure and
# a covariate, and choices the library no longer allows are dropped.
# Every change comes with one plain sentence for the screen.

#' The 38 AHRQ Elixhauser condition flags in the library
#' @keywords internal
elix_condition_ids <- function(lib) {
  ids <- names(lib)[startsWith(names(lib), "elix_")]
  ids[vapply(lib[ids], function(e) identical(e$kind, "binary"), TRUE)]
}

#' A new study as the app starts it: the engine defaults, the suggested
#' covariates, and the 38 Elixhauser conditions described in
#' Table 1 without adjusting for them (Steve, 2026-12-20)
#' @keywords internal
app_new_study <- function() {
  s <- study_new()
  s$covariates <- as.list(PE_SUGGESTED_COVARIATES)
  s$describe <- as.list(elix_condition_ids(lib_load()))
  s
}

#' Make a study's screens agree with each other
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @return `list(study, notes)`; `notes` is a character vector, empty when
#'   nothing changed
#' @keywords internal
study_reconcile <- function(study, lib) {
  lib <- lib_for_study(study, lib)
  notes <- character(0)
  lab <- function(id) trimws(sub("\\s*\\([^)]*\\)\\s*$", "", lib[[id]]$label %||% id))
  # Pathway switch (plan M5 task 5, review focus 3).
  if (identical(study$pathway, "tte")) {
    d <- study_new("tte")
    study$strategies <- utils::modifyList(d$strategies, study$strategies %||% list(), keep.null = TRUE)
    study$analysis <- study$analysis %||% d$analysis
    if (!is.null(study$exposure$variable)) {
      notes <- c(notes, sprintf("%s was cleared as the exposure: a treatment-decision study compares a treatment with no treatment instead.",
        lab(study$exposure$variable)))
      study$exposure["variable"] <- list(NULL)
    }
    if (!identical(study$unit, "index_admission")) {
      notes <- c(notes, "A treatment-decision study uses each patient's first qualifying admission only, so the unit was changed.")
      study$unit <- "index_admission"
    }
    # Comparing durations fixes time zero and leaves one treatment (plan M8
    # part 3); leaving it gives time zero back to the admission.
    if (.is_duration(study)) {
      if (.tz_discharge(study)) notes <- c(notes, "Time zero was changed from discharge to the day treatment starts, as comparing durations needs.")
      study$time_zero$anchor <- "treatment_start"
      study$strategies$control <- "none"
      oc <- study$outcome$variable
      if (!is.null(oc) && !is.null(lib[[oc]]) && !.has_event_date(lib[[oc]])) {
        notes <- c(notes, sprintf("%s was cleared as the outcome: durations are compared on death within 30 or 90 days.", lab(oc)))
        study$outcome["variable"] <- list(NULL)
      }
    } else if (identical(study$time_zero$anchor, "treatment_start")) {
      study$time_zero$anchor <- "admission_date"
    }
    oc <- study$outcome$variable
    if (!is.null(oc) && !identical(lib[[oc]]$kind, "binary")) {
      notes <- c(notes, sprintf("%s was cleared as the outcome: a treatment-decision study needs a yes/no outcome.", lab(oc)))
      study$outcome["variable"] <- list(NULL)
    }
  } else if (!is.null(study$strategies) || !is.null(study$analysis)) {
    if (!is.null(study$strategies$treat)) {
      notes <- c(notes, "The treatment comparison was cleared: an association study has an exposure instead.")
    }
    if (identical(study$time_zero$anchor, "treatment_start")) study$time_zero$anchor <- "admission_date"
    study["strategies"] <- list(NULL)
    study["analysis"] <- list(NULL)
  }
  ex <- study$exposure$variable
  if (!is.null(ex) && (is.null(lib[[ex]]) || !"exposure_a" %in% lib[[ex]]$roles)) {
    notes <- c(notes, sprintf("%s can't be the exposure in this kind of study, so the exposure was cleared.", lab(ex)))
    study$exposure["variable"] <- list(NULL)
    ex <- NULL
  }
  oc <- study$outcome$variable
  if (!is.null(oc) && (is.null(lib[[oc]]) || !"outcome" %in% lib[[oc]]$roles)) {
    notes <- c(notes, sprintf("%s can't be the outcome, so the outcome was cleared.", lab(oc)))
    study$outcome["variable"] <- list(NULL)
    oc <- NULL
  }
  keep <- character(0)
  for (cv in as.character(unlist(study$covariates))) {
    why <- if (identical(cv, ex)) "it is now the exposure" else if (identical(cv, oc)) "it is now the outcome" else
      if (cv %in% .overlapping(lib, ex)) "it measures the same thing as the exposure" else
      if (is.null(lib[[cv]]) || !"covariate" %in% lib[[cv]]$roles) "it can't be a covariate" else NA
    if (is.na(why)) keep <- c(keep, cv) else
      notes <- c(notes, sprintf("%s was removed from the covariates because %s.", lab(cv), why))
  }
  study$covariates <- as.list(unique(keep))
  study$describe <- as.list(setdiff(as.character(unlist(study$describe)), c(ex, oc, keep)))
  list(study = study, notes = notes)
}

#' Adjustment-variable options for the covariate screen
#' @return a tibble: `id`, `label`, `group`, `allowed`, `reason` (why a
#'   greyed-out option can't be used)
#' @keywords internal
covariate_options <- function(lib, study) {
  ok <- lib_choices(lib, "covariate")
  other <- Filter(function(e) !"covariate" %in% e$roles, lib)
  no <- tibble::tibble(
    id = unname(vapply(other, `[[`, "", "id")),
    label = unname(vapply(other, `[[`, "", "label")),
    group = unname(vapply(other, function(e) e$group %||% "General", "")),
    allowed = FALSE,
    reason = unname(vapply(other, function(e) e$why_not_covariate %||% timing_check(e, "covariate") %||% "It is measured after time zero, so it can't be adjusted for.", ""))
  )
  out <- rbind(ok[, c("id", "label", "group", "allowed", "reason")], no)
  taken <- c(study$exposure$variable, study$outcome$variable)
  out$reason[out$id %in% taken] <- ifelse(out$id[out$id %in% taken] == (study$exposure$variable %||% ""),
    "It is the exposure.", "It is the outcome.")
  out$allowed[out$id %in% taken] <- FALSE
  same <- out$allowed & out$id %in% .overlapping(lib, study$exposure$variable)
  out$reason[same] <- "It measures the same thing as the exposure."
  out$allowed[same] <- FALSE
  out
}
