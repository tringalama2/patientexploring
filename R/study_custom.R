# Custom code lists a resident makes on the eligibility screen (plan M4
# task 3). They live inside the study file, so a saved study re-runs exactly,
# and they are always labelled as made in the app and not reviewed by the
# study team.

PE_CUSTOM_CODE_RE <- "^[A-Z][0-9][0-9A-Z]{0,5}$"

# Code set roles that can define a treatment: shipped strategies, and
# medication sets the investigator built (plan M8).
PE_STRATEGY_ROLES <- c("strategy", "custom_medication")

# Fields a custom medication set may use (plan M8). `drug` is the medication
# without its strength and form (.drug_expr()).
PE_CUSTOM_MED_FIELDS <- c("therapeutic_class", "pharm_class", "pharm_subclass", "drug", "route")
# Stands for a blank class, so those orders can be picked too.
PE_NO_CLASS <- "(NO CLASS RECORDED)"

# A custom set is an ICD-10-CM list unless it says otherwise (files saved
# before plan M8 have no kind).
.set_kind <- function(x) if (is.null(x$kind)) "icd10" else as.character(x$kind)[1]

#' Add a custom code list to a study
#' @param study a `pe_study`
#' @param title the name the resident gave it
#' @param codes a data.frame with `code` (dots allowed) and `match`
#'   ("prefix" includes subcodes, "exact" doesn't)
#' @return the study, with the new list's id as `attr(, "new_id")`
#' @keywords internal
study_add_custom_codeset <- function(study, title, codes) {
  .add_custom_set(study, list(title = trimws(title),
    codes = lapply(seq_len(nrow(codes)), function(i) list(code = codes$code[i], match = codes$match[i]))))
}

#' Add a custom medication set to a study (plan M8)
#' @param rows a data.frame: `field` (one of PE_CUSTOM_MED_FIELDS), `value`,
#'   `match` ("exact", or "prefix" for a drug name that starts with the value)
#'   and `include` (FALSE leaves a drug or class out)
#' @inheritParams study_add_custom_codeset
#' @return the study, with the new set's id as `attr(, "new_id")`
#' @keywords internal
study_add_custom_medset <- function(study, title, rows) {
  if (is.null(rows$match)) rows$match <- "exact"
  if (is.null(rows$include)) rows$include <- TRUE
  .add_custom_set(study, list(title = trimws(title), kind = "medication",
    rows = lapply(seq_len(nrow(rows)), function(i) list(field = rows$field[i], value = toupper(trimws(rows$value[i])),
      match = rows$match[i], include = rows$include[i]))))
}

#' Add a custom lab set to a study (plan M8 part 2)
#' @param rows a data.frame: `field` ("loinc", "name" or "unit"), `value`, and
#'   `label` (the lab's name, for the methods text)
#' @inheritParams study_add_custom_codeset
#' @return the study, with the new set's id as `attr(, "new_id")`
#' @keywords internal
study_add_custom_labset <- function(study, title, rows) {
  lab <- if (is.null(rows$label)) rep("", nrow(rows)) else as.character(rows$label)
  .add_custom_set(study, list(title = trimws(title), kind = "lab",
    rows = lapply(seq_len(nrow(rows)), function(i) list(field = rows$field[i], value = trimws(rows$value[i]), label = trimws(lab[i])))))
}

.add_custom_set <- function(study, set) {
  ids <- vapply(study$custom_codesets %||% list(), `[[`, "", "id")
  n <- 1L
  while (paste0("custom_", n) %in% ids) n <- n + 1L
  id <- paste0("custom_", n)
  study$custom_codesets <- c(study$custom_codesets %||% list(), list(c(list(id = id), set)))
  attr(study, "new_id") <- id
  study
}

#' A study's custom code lists, ready for [build_analytic()]
#' @return a named list of data.frames: `code` without dots and `match`, or
#'   for a medication set `field`, `value`, `match`, `include`
#' @keywords internal
study_custom_codesets <- function(study) {
  out <- list()
  chr <- function(l, k) vapply(l, function(x) as.character(x[[k]] %||% ""), "")
  for (cs in study$custom_codesets %||% list()) {
    if (identical(.set_kind(cs), "medication")) {
      rows <- cs$rows %||% list()
      out[[cs$id]] <- data.frame(field = chr(rows, "field"), value = toupper(trimws(chr(rows, "value"))), match = chr(rows, "match"),
        include = vapply(rows, function(x) !identical(x$include, FALSE), TRUE), stringsAsFactors = FALSE)
      next
    }
    if (identical(.set_kind(cs), "lab")) {
      rows <- cs$rows %||% list()
      out[[cs$id]] <- data.frame(field = chr(rows, "field"), value = trimws(chr(rows, "value")), label = chr(rows, "label"), stringsAsFactors = FALSE)
      next
    }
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
  k <- vapply(cc, .set_kind, "")
  rbind(cs, tibble::tibble(
    id = vapply(cc, `[[`, "", "id"), title = vapply(cc, function(x) as.character(x$title %||% ""), ""),
    kind = unname(ifelse(k == "icd10", "codes", k)), file = "", version = 1L, source_citation = "Custom list made in the app",
    draft = TRUE, methods_note = "", role = unname(ifelse(k == "icd10", "custom", paste0("custom_", k)))
  ))
}

# Plain-language problems with the custom lists, for study_validate().
.custom_problems <- function(study) {
  err <- character(0)
  sets <- study_custom_codesets(study)
  titles <- vapply(study$custom_codesets %||% list(), function(x) as.character(x$title %||% ""), "")
  if (anyDuplicated(vapply(study$custom_codesets %||% list(), function(x) as.character(x$id %||% ""), ""))) {
    return("Two of the custom code sets have the same id.")
  }
  for (i in seq_along(sets)) {
    name <- if (nzchar(titles[i])) sprintf("The custom list \u201c%s\u201d", titles[i]) else "A custom list"
    if (!grepl("^custom_[0-9]+$", names(sets)[i])) err <- c(err, sprintf("%s has an id the app didn't make.", name))
    df <- sets[[i]]
    if ("field" %in% names(df)) {
      err <- c(err, if (.is_labset(df)) .custom_lab_problems(df, name) else .custom_med_problems(df, name))
      next
    }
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

.custom_med_problems <- function(df, name) {
  drug <- df[df$field != "route", ]
  if (!any(drug$include)) return(sprintf("%s has no drugs.", name))
  c(
    if (!all(df$field %in% PE_CUSTOM_MED_FIELDS)) sprintf("%s has a row that isn't a class, a drug or a route.", name),
    if (!all(nzchar(df$value))) sprintf("%s has an empty row.", name),
    if (!all(df$match %in% "exact" | (df$match %in% "prefix" & df$field %in% "drug"))) sprintf("%s has a row without a match rule.", name)
  )
}

# A lab set's rows have no `match`; a medication set's do.
.is_labset <- function(df) "field" %in% names(df) && is.null(df$include) && is.null(df$match)
.custom_lab_problems <- function(df, name) {
  c(
    if (!any(df$field %in% c("loinc", "name"))) sprintf("%s has no labs.", name),
    if (sum(df$field == "unit") != 1L) sprintf("%s needs exactly one unit.", name),
    if (!all(df$field %in% PE_CUSTOM_LAB_FIELDS)) sprintf("%s has a row that isn't a lab or a unit.", name),
    if (!all(nzchar(df$value))) sprintf("%s has an empty row.", name)
  )
}
# Any custom set in words.
.set_words <- function(df) {
  if (.is_labset(df)) labset_words(df) else if ("field" %in% names(df)) medset_words(df) else codeset_words(df)
}

# Shape checks for a study read from disk.
.set_shape_ok <- function(x) {
  if (!is.list(x) || !.is_id(x$id) || !is.character(x$title) || length(x$title) != 1L) return(FALSE)
  if (!is.null(x$kind) && !(.is_id(x$kind) && x$kind %in% c("icd10", "medication", "lab"))) return(FALSE)
  if (identical(.set_kind(x), "lab")) {
    return(is.list(x$rows) && all(vapply(x$rows, function(r) is.list(r) && .is_id(r$field) && .is_id(r$value) &&
      (is.null(r$label) || (is.character(r$label) && length(r$label) == 1L && !is.na(r$label))), TRUE)))
  }
  if (identical(.set_kind(x), "medication")) {
    return(is.list(x$rows) && all(vapply(x$rows, function(r) is.list(r) && .is_id(r$field) && .is_id(r$value) && .is_id(r$match) &&
      is.logical(r$include) && length(r$include) == 1L && !is.na(r$include), TRUE)))
  }
  is.list(x$codes) && all(vapply(x$codes, function(c) is.list(c) && .is_id(c$code) && .is_id(c$match), TRUE))
}

#' A medication set in words, for the screens and the methods
#' @param df from [study_custom_codesets()]
#' @keywords internal
medset_words <- function(df) {
  one <- function(d) {
    lab <- c(therapeutic_class = "therapeutic class", pharm_class = "class", pharm_subclass = "subclass")
    parts <- vapply(seq_len(nrow(d)), function(i) {
      v <- tolower(d$value[i])
      if (d$field[i] == "drug") if (d$match[i] == "prefix") sprintf("drugs starting with \u201c%s\u201d", v) else v else
        sprintf("%s \u201c%s\u201d", lab[[d$field[i]]], v)
    }, "")
    .fmt_list(parts)
  }
  drug <- df[df$field != "route", ]
  route <- tolower(df$value[df$field == "route" & df$include])
  no_route <- tolower(df$value[df$field == "route" & !df$include])
  paste0(one(drug[drug$include, ]),
    if (any(!drug$include)) paste0(", except ", one(drug[!drug$include, ])) else "",
    if (length(route)) sprintf(" (%s: %s)", if (length(route) == 1L) "route" else "routes", .fmt_list(route)) else
      if (length(no_route)) sprintf(" (any route except %s)", .fmt_list(no_route)) else "")
}

# The methods text for the custom lists and definitions a study uses. A list
# used only through a definition is described there, once.
.custom_sentence <- function(study, ids) {
  sets <- study_custom_codesets(study)
  vars <- lapply(Filter(function(id) !is.null(.cv_get(study, id)), .with_parts(study, .study_and_eligibility_vars(study))), .cv_get, study = study)
  e <- study$eligibility
  direct <- c(e$index_codeset, unlist(e$exclusions), unlist(e$also_required), study$strategies$treat, study$strategies$control)
  only_var <- setdiff(unlist(lapply(vars, `[[`, "set")), direct)
  sets <- sets[setdiff(intersect(names(sets), ids), only_var)]
  parts <- character(0)
  if (length(sets)) {
    titles <- stats::setNames(vapply(study$custom_codesets, function(x) as.character(x$title), ""), vapply(study$custom_codesets, `[[`, "", "id"))
    parts <- vapply(names(sets), function(id) {
      sprintf("\u201c%s\u201d is a custom %s set made in the app and not signed off by the PatientExploring Build Team: %s.",
        titles[[id]], if (.is_labset(sets[[id]])) "lab" else if ("field" %in% names(sets[[id]])) "medication" else "code", .set_words(sets[[id]]))
    }, "")
  }
  if (length(vars)) {
    parts <- c(parts, vapply(vars, cv_sentence, "", study = study),
      sprintf("%s built in the app for this study and not signed off by the PatientExploring Build Team.",
        if (length(vars) == 1L) "This definition was" else "These definitions were"))
  }
  if (!length(parts)) "" else paste0(" ", paste(parts, collapse = " "))
}

# Where a definition or custom set is used in a study, for the supplement.
.definition_use <- function(study, id) {
  st <- study$strategies
  e <- study$eligibility
  .uc_first(.fmt_list(c(
    if (identical(st$treat, id)) "treatment", if (identical(st$control, id)) "comparison treatment",
    if (identical(study$exposure$variable, id)) "exposure", if (identical(study$outcome$variable, id)) "outcome",
    if (id %in% unlist(study$covariates)) "covariate", if (id %in% unlist(study$describe)) "described in Table 1",
    if (identical(e$index_codeset, id)) "qualifying diagnosis", if (id %in% unlist(e$exclusions)) "exclusion",
    if (id %in% unlist(e$also_required)) "required diagnosis",
    if (id %in% unlist(e$require_vars)) "required to be in the study", if (id %in% unlist(e$exclude_vars)) "left out of the study",
    vapply(Filter(function(v) id %in% .cv_parts(v), study$custom_variables %||% list()), function(v) sprintf("part of \u201c%s\u201d", v$title), ""))))
}

#' The supplement's table of definitions built in the app
#' @param con a connection from [pe_build_db()]; NULL leaves out what matched
#' @param study a `pe_study`
#' @return a tibble: `name`, `use`, `definition`, `drugs` (the matched drugs,
#'   rare ones folded), `patients` (with a matching order in the download, NA
#'   for diagnoses); NULL when the study has none
#' @keywords internal
study_definitions_table <- function(con, study) {
  sets <- study_custom_codesets(study)
  one <- function(id, title, words, set) {
    use <- .definition_use(study, id)
    if (!nzchar(use)) return(NULL)
    df <- if (!is.null(set)) sets[[set]]
    if (!is.null(con) && !is.null(df) && .is_labset(df)) {
      p <- lab_preview(con, df)
      return(tibble::tibble(name = title, use = use, definition = words, drugs = paste(p$labs, collapse = "; "), patients = p$patients, kind = "lab"))
    }
    p <- if (!is.null(con) && "field" %in% names(df)) med_preview(con, df)
    d <- p$drugs$drug
    tibble::tibble(name = title, use = use, definition = words,
      drugs = if (is.null(p)) NA_character_ else paste(c(tolower(d[!is.na(d)]), if (anyNA(d)) sprintf("drugs ordered for fewer than %d patients", PE_SMALL_CELL_MAX + 1L)), collapse = "; "),
      patients = if (is.null(p)) NA_real_ else p$patients, kind = if (is.null(p)) "" else "medication")
  }
  vars <- study$custom_variables %||% list()
  rows <- c(
    lapply(study$custom_codesets %||% list(), function(x) {
      df <- sets[[x$id]]
      one(x$id, x$title, .uc_first(.set_words(df)), x$id)
    }),
    lapply(vars, function(v) one(v$id, v$title, cv_sentence(v, study), v$set)))
  do.call(rbind, rows)
}
