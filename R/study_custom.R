# Custom code lists a resident makes on the eligibility screen (plan M4
# task 3). They live inside the study file, so a saved study re-runs exactly,
# and they are always labelled as made in the app and not reviewed by the
# study team.

PE_CUSTOM_CODE_RE <- "^[A-Z][0-9][0-9A-Z]{0,5}$"

#' Add a custom code list to a study
#' @param study a `pe_study`
#' @param title the name the resident gave it
#' @param codes a data.frame with `code` (dots allowed) and `match`
#'   ("prefix" includes subcodes, "exact" doesn't)
#' @return the study, with the new list's id as `attr(, "new_id")`
#' @keywords internal
study_add_custom_codeset <- function(study, title, codes) {
  ids <- vapply(study$custom_codesets %||% list(), `[[`, "", "id")
  n <- 1L
  while (paste0("custom_", n) %in% ids) n <- n + 1L
  id <- paste0("custom_", n)
  study$custom_codesets <- c(study$custom_codesets %||% list(), list(list(
    id = id, title = trimws(title),
    codes = lapply(seq_len(nrow(codes)), function(i) list(code = codes$code[i], match = codes$match[i]))
  )))
  attr(study, "new_id") <- id
  study
}

#' A study's custom code lists, ready for [build_analytic()]
#' @return a named list of data.frames (`code` without dots, `match`)
#' @keywords internal
study_custom_codesets <- function(study) {
  out <- list()
  for (cs in study$custom_codesets %||% list()) {
    codes <- cs$codes %||% list()
    out[[cs$id]] <- data.frame(
      code = toupper(gsub(".", "", vapply(codes, function(x) as.character(x$code %||% ""), ""), fixed = TRUE)),
      match = vapply(codes, function(x) as.character(x$match %||% ""), ""),
      stringsAsFactors = FALSE
    )
  }
  out
}

# Library code sets plus the study's custom lists, in the lib_codesets() shape.
.codesets_for <- function(study) {
  cs <- lib_codesets()
  cc <- study$custom_codesets %||% list()
  if (!length(cc)) return(cs)
  rbind(cs, tibble::tibble(
    id = vapply(cc, `[[`, "", "id"), title = vapply(cc, function(x) as.character(x$title %||% ""), ""),
    kind = "codes", file = "", version = 1L, source_citation = "Custom list made in the app",
    draft = TRUE, methods_note = "", role = "custom"
  ))
}

# Plain-language problems with the custom lists, for study_validate().
.custom_problems <- function(study) {
  err <- character(0)
  sets <- study_custom_codesets(study)
  titles <- vapply(study$custom_codesets %||% list(), function(x) as.character(x$title %||% ""), "")
  for (i in seq_along(sets)) {
    name <- if (nzchar(titles[i])) sprintf("The custom list \u201c%s\u201d", titles[i]) else "A custom list"
    if (!grepl("^custom_[0-9]+$", names(sets)[i])) err <- c(err, sprintf("%s has an id the app didn't make.", name))
    df <- sets[[i]]
    if (!nrow(df)) {
      err <- c(err, sprintf("%s has no codes.", name))
      next
    }
    bad <- df$code[!grepl(PE_CUSTOM_CODE_RE, df$code)]
    if (length(bad)) err <- c(err, sprintf("%s has an entry that isn't an ICD-10-CM code.", name))
    if (!all(df$match %in% c("prefix", "exact"))) err <- c(err, sprintf("%s has a code without a match rule.", name))
  }
  err
}

# The methods text for the custom lists a study uses.
.custom_sentence <- function(study, used) {
  sets <- study_custom_codesets(study)
  sets <- sets[names(sets) %in% used]
  if (!length(sets)) return("")
  titles <- vapply(study$custom_codesets, function(x) as.character(x$title %||% ""), "")
  names(titles) <- vapply(study$custom_codesets, `[[`, "", "id")
  parts <- vapply(names(sets), function(id) {
    df <- sets[[id]]
    codes <- paste0(icd_dot(df$code), ifelse(df$match == "prefix", " (and its subcodes)", ""))
    sprintf("\u201c%s\u201d is a custom code set made in the app and not signed off by the PatientExploring Build Team: %s.", titles[[id]], paste(codes, collapse = ", "))
  }, "")
  paste0(" ", paste(parts, collapse = " "))
}
