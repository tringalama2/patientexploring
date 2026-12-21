# The study file: every choice a resident makes, as data (dev spec 5.1).
# It holds codes, choices and versions only: never a patient ID, date or count.

PE_STUDY_SCHEMA <- 1L

#' A new study with defaults filled in
#' @param pathway `"association"` (pathway A); `"tte"` comes in milestone 5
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
      age_min = 18L, age_max = NULL, exclusions = list()
    ),
    time_zero = list(anchor = "admission_date"),
    exposure = list(variable = NULL),
    outcome = list(variable = NULL),
    covariates = list(),
    describe = list(),
    export = list(suppress_small_cells = TRUE)
  ), class = "pe_study")
}

#' Check a study against the library and the timing rules
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @param extra_codesets ids of code sets supplied at run time (tests)
#' @return a `pe_validation` list: `ok`, `errors`, `warnings` (plain language,
#'   shown to the resident as they are)
#' @keywords internal
study_validate <- function(study, lib, extra_codesets = character()) {
  cs <- .codesets_for(study)
  extra_codesets <- setdiff(extra_codesets, cs$id)
  if (length(extra_codesets)) {
    cs <- rbind(cs, tibble::tibble(
      id = extra_codesets, title = extra_codesets, kind = "codes", file = "", version = 1L,
      source_citation = "", draft = FALSE, methods_note = "", role = ""
    ))
  }
  err <- .custom_problems(study)
  warn <- character(0)
  e <- study$eligibility %||% list()
  used_sets <- character(0)

  if (!identical(study$pathway, "association")) {
    err <- c(err, "Only the association pathway is available so far; the treatment-decision pathway arrives in milestone 5.")
  }
  if (!(study$unit %||% "") %in% c("index_admission", "all_admissions")) {
    err <- c(err, "Choose the unit of analysis: first admission per patient, or every qualifying admission.")
  }
  check_set <- function(id, what) {
    if (!id %in% cs$id) return(sprintf("%s uses an unknown code set (%s).", what, id))
    used_sets <<- c(used_sets, id)
    NULL
  }
  if (is.null(e$index_codeset)) {
    err <- c(err, "Choose the diagnosis that defines the cohort.")
  } else {
    err <- c(err, check_set(e$index_codeset, "The cohort diagnosis"))
  }
  if (!(e$dx_position %||% "") %in% c("poa_any", "principal")) {
    err <- c(err, "Choose the cohort rule: coded and present on admission, or principal diagnosis only.")
  }
  ok_age <- function(x) is.null(x) || (is.numeric(x) && length(x) == 1L && x == round(x) && x >= 0 && x <= PE_AGE_CAP)
  if (!ok_age(e$age_min) || !ok_age(e$age_max)) {
    err <- c(err, sprintf("Ages must be whole numbers from 0 to %d (PEDB records older ages as %d).", PE_AGE_CAP, PE_AGE_CAP))
  } else if (!is.null(e$age_min) && !is.null(e$age_max) && e$age_min > e$age_max) {
    err <- c(err, "The youngest age is above the oldest age.")
  }
  for (x in e$exclusions) err <- c(err, check_set(x, "An exclusion"))

  check_var <- function(id, role, what) {
    if (is.null(id)) return(sprintf("Choose %s.", what))
    v <- lib[[id]]
    if (is.null(v)) return(sprintf("%s is an unknown variable (%s).", tools::toTitleCase(sub("^an? ", "", what)), id))
    if (!role %in% v$roles) {
      # The timing reason explains more than "not allowed", when there is one.
      return(timing_check(v, role) %||% sprintf("%s can't be used as %s.", v$label, what))
    }
    if (!is.null(v$params$codeset)) used_sets <<- c(used_sets, v$params$codeset)
    timing_check(v, role)
  }
  err <- c(err, check_var(study$exposure$variable, "exposure_a", "an exposure"))
  err <- c(err, check_var(study$outcome$variable, "outcome", "an outcome"))
  covs <- as.character(unlist(study$covariates))
  for (cv in covs) err <- c(err, check_var(cv, "covariate", "a covariate"))
  if (anyDuplicated(covs)) err <- c(err, "A covariate is listed more than once.")
  for (dv in as.character(unlist(study$describe))) err <- c(err, check_var(dv, "covariate", "a Table 1 variable"))
  if (!is.null(study$exposure$variable) && study$exposure$variable %in% covs) {
    lab <- lib[[study$exposure$variable]]$label %||% study$exposure$variable
    err <- c(err, sprintf("%s is both the exposure and a covariate; remove it from the covariates.", lab))
  }

  drafts <- cs$title[cs$id %in% unique(used_sets) & cs$draft]
  warn <- c(warn, if (length(drafts)) paste("Uses an unreviewed code set:", drafts))
  structure(list(ok = length(err) == 0L, errors = err, warnings = warn), class = "pe_validation")
}

#' Save a study as JSON
#' @param study a `pe_study`
#' @param path file to write
#' @keywords internal
study_write <- function(study, path) {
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
  for (k in c("eligibility", "time_zero", "exposure", "outcome", "export")) {
    if (!is.null(s[[k]]) && (!is.list(s[[k]]) || (length(s[[k]]) && is.null(names(s[[k]]))))) return(NULL)
    s[[k]] <- utils::modifyList(d[[k]], s[[k]] %||% list(), keep.null = TRUE)
  }
  for (k in setdiff(names(d), names(s))) s[k] <- list(d[[k]])
  e <- s$eligibility
  ok <- .is_id(s$pathway) && .is_id(s$unit) && (is.null(s$title) || (is.character(s$title) && length(s$title) == 1L)) &&
    .is_opt_id(e$index_codeset) && .is_id(e$dx_position) && is.logical(e$include_observation) &&
    length(e$include_observation) == 1L && .is_opt_num(e$age_min) && .is_opt_num(e$age_max) &&
    .is_id_list(e$exclusions %||% list()) && .is_id(s$time_zero$anchor) &&
    .is_opt_id(s$exposure$variable) && .is_opt_id(s$outcome$variable) &&
    .is_id_list(s$covariates %||% list()) && .is_id_list(s$describe %||% list())
  cc <- s$custom_codesets
  if (!is.null(cc)) {
    ok <- ok && is.list(cc) && all(vapply(cc, function(x) {
      is.list(x) && .is_id(x$id) && is.character(x$title) && length(x$title) == 1L && is.list(x$codes) &&
        all(vapply(x$codes, function(c) is.list(c) && .is_id(c$code) && .is_id(c$match), TRUE))
    }, TRUE))
  }
  if (!isTRUE(ok)) return(NULL)
  structure(s, class = "pe_study")
}
