# The app's own settings: only the list of recently opened data folders, kept
# in the user's config folder (dev spec 9). No patient data, no study content.

.app_config_dir <- function() {
  d <- Sys.getenv("PE_CONFIG_DIR")
  getOption("patientexploring.config_dir", if (nzchar(d)) d else tools::R_user_dir("patientexploring", "config"))
}

#' Recently opened data folders, newest first
#' @keywords internal
recent_folders <- function() {
  f <- file.path(.app_config_dir(), "recent.json")
  if (!file.exists(f)) return(character(0))
  r <- tryCatch(unlist(jsonlite::read_json(f)), error = function(e) character(0))
  as.character(r)
}

#' Put a folder at the top of the recent list (at most 5)
#' @keywords internal
recent_add <- function(dir) {
  r <- utils::head(unique(c(dir, recent_folders())), 5L)
  d <- .app_config_dir()
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(r), file.path(d, "recent.json"))
  invisible(r)
}

#' Open a saved study, refusing a broken or newer file in plain words
#' @return `list(ok, study, message, notes)`; notes explain any reconciliation
#' @keywords internal
app_open_study <- function(path) {
  bad <- "This file isn't a PatientExploring study, or it was damaged. Open a study file saved from the app."
  s <- tryCatch(study_read(path), error = function(e) e)
  if (inherits(s, "error")) {
    msg <- if (grepl("newer version", conditionMessage(s), fixed = TRUE)) conditionMessage(s) else bad
    return(list(ok = FALSE, study = NULL, message = msg))
  }
  need <- c("schema_version", "pathway", "unit", "eligibility", "exposure", "outcome")
  if (!is.list(s) || !all(need %in% names(s))) return(list(ok = FALSE, study = NULL, message = bad))
  s <- study_fill_defaults(unclass(s))
  if (is.null(s)) return(list(ok = FALSE, study = NULL, message = bad))
  r <- study_reconcile(s, lib_load())
  list(ok = TRUE, study = r$study, message = "", notes = r$notes)
}
