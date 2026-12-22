# Variable library and code sets (dev spec 6). Both are data files under
# inst/; this file loads and checks them.

.lib_file <- function(...) system.file(..., package = "patientexploring", mustWork = TRUE)
.lib_id_ok <- function(x) is.character(x) && length(x) == 1L && grepl("^[a-z][a-z0-9_]*$", x)

#' Code sets and mappings shipped with the app
#' @return a tibble: `id`, `title`, `kind`, `version`, `source_citation`,
#'   `draft` (no sign-off yet), `methods_note` ("" when none), `role`
#'   ("condition" for sets offered as an index condition)
#' @keywords internal
lib_codesets <- function() {
  idx <- yaml::read_yaml(.lib_file("codesets", "index.yaml"))
  tibble::tibble(
    id = vapply(idx, `[[`, "", "id"),
    title = vapply(idx, `[[`, "", "title"),
    kind = vapply(idx, `[[`, "", "kind"),
    file = vapply(idx, `[[`, "", "file"),
    version = vapply(idx, function(e) as.integer(e$version), 0L),
    source_citation = vapply(idx, function(e) trimws(e$source_citation), ""),
    draft = vapply(idx, function(e) is.null(e$signed_off_by), TRUE),
    methods_note = vapply(idx, function(e) trimws(e$methods_note %||% ""), ""),
    role = vapply(idx, function(e) e$role %||% "", "")
  )
}

#' Read one code set or mapping
#' @param id code set id
#' @return a data.frame (codes: `code, code_type, match, description`;
#'   mappings: `label, group`)
#' @keywords internal
lib_codeset <- function(id) {
  cs <- lib_codesets()
  i <- match(id, cs$id)
  if (is.na(i)) stop("unknown code set: ", id)
  df <- utils::read.csv(.lib_file("codesets", cs$file[i]), colClasses = "character", strip.white = TRUE)
  if (identical(cs$kind[i], "medication")) .codeset_check_medication(df, id)
  df
}

# Refuse a medication set that names an unknown field, or a match other than
# exact (prefix is allowed on generic_name rows only).
.codeset_check_medication <- function(df, id) {
  f <- tolower(trimws(df$field))
  bad <- setdiff(f, PE_MED_FIELDS)
  if (length(bad)) stop(sprintf("code set %s: unknown medication field(s): %s", id, paste(bad, collapse = ", ")))
  m <- tolower(trimws(df$match))
  if (any(!m %in% c("exact", "prefix") | (m == "prefix" & f != "generic_name"))) {
    stop(sprintf("code set %s: medication rows must use exact match (prefix only for generic_name)", id))
  }
  if (!any(f %in% c("pharm_class", "generic_name"))) stop(sprintf("code set %s: needs a pharm_class or generic_name row", id))
  invisible(df)
}

#' Load and check the variable library
#' @return a named list of library entries (class `pe_library`)
#' @keywords internal
lib_load <- function() {
  raw <- yaml::read_yaml(.lib_file("library", "variables.yaml"))
  lib <- lapply(raw, function(e) {
    e$roles <- as.character(unlist(e$roles))
    e$params <- e$params %||% list()
    if (!is.null(e$params$days)) e$params$days <- as.integer(e$params$days)
    if (is.list(e$window)) e$window <- lapply(e$window, as.integer)
    e$version <- as.integer(e$version)
    e
  })
  names(lib) <- vapply(lib, function(e) e$id %||% "", "")
  .lib_validate(structure(lib, class = "pe_library"))
}

# The SQL text of a variable template, or "" when it is missing.
.lib_template_sql <- function(template, tdir = system.file("sql", "var", package = "patientexploring")) {
  f <- file.path(tdir, paste0(template %||% "", ".sql"))
  if (!file.exists(f)) return("")
  paste(readLines(f, warn = FALSE), collapse = "\n")
}

# PEDB shifts every patient's dates by 0 to 364 days (field dictionary, DATE
# SHIFT), so a date's place in the calendar is not real: no variable may use
# season, month, quarter, week, weekday or day of year. Year is the only
# calendar part allowed (with its off-by-one caveat). Returns the offending
# SQL fragment, or NULL. Source: Steve, 2026-12-21 (CONTEXT.md "Shifted date").
.calendar_part_used <- function(sql) {
  parts <- "month|quarter|week|weekofyear|yearweek|dayofweek|dow|isodow|dayofyear|doy|dayofmonth|day|monthname|dayname|weekday|season"
  pats <- c(
    sprintf("\\b(%s)\\s*\\(", parts),
    sprintf("(date_part|datepart|date_trunc|datetrunc)\\s*\\(\\s*'(%s)'", parts),
    sprintf("extract\\s*\\(\\s*(%s)\\s+from", parts),
    "strftime\\s*\\([^)]*%[mbBaAdjUWuwV]"
  )
  for (p in pats) {
    m <- regmatches(sql, regexpr(p, sql, ignore.case = TRUE, perl = TRUE))
    if (length(m)) return(m)
  }
  NULL
}

# Every problem is collected, then reported together (dev spec 6.1: a bad
# entry stops the app in development and fails CI).
.lib_validate <- function(lib) {
  cs <- lib_codesets()
  tdir <- system.file("sql", "var", package = "patientexploring")
  probs <- character(0)
  ids <- names(lib)
  if (anyDuplicated(ids)) probs <- c(probs, paste("duplicate ids:", toString(ids[duplicated(ids)])))
  for (e in lib) {
    id <- e$id %||% "(no id)"
    if (!.lib_id_ok(id)) probs <- c(probs, sprintf("%s: id must be lower case letters, digits, _", id))
    if (!(e$kind %||% "") %in% c("binary", "continuous", "categorical")) {
      probs <- c(probs, sprintf("%s: unknown kind", id))
    }
    sql <- .lib_template_sql(e$template, tdir)
    if (!nzchar(sql)) {
      probs <- c(probs, sprintf("%s: template %s not found", id, e$template %||% ""))
    } else if (!is.null(bad <- .calendar_part_used(sql))) {
      probs <- c(probs, sprintf("%s: uses a date's place in the calendar (%s), but PEDB dates are shifted by up to a year; only admission year is allowed", id, bad))
    }
    if (!is.null(e$at_risk) && (!nzchar(.lib_template_sql(e$at_risk$template, tdir)) || !nzchar(e$at_risk$label %||% "") || !nzchar(e$at_risk$excluded %||% ""))) {
      probs <- c(probs, sprintf("%s: at_risk needs a template that exists, a label and an excluded reason", id))
    }
    if (!(e$anchor %||% "t0") %in% c("t0", "discharge")) probs <- c(probs, sprintf("%s: anchor must be t0 or discharge", id))
    if (!is.null(e$needs) && !isTRUE(e$needs %in% c("comorb", "reach"))) probs <- c(probs, sprintf("%s: unknown needs %s", id, e$needs))
    if (!is.null(e$params$codeset) && !e$params$codeset %in% cs$id) {
      probs <- c(probs, sprintf("%s: code set %s not found", id, e$params$codeset))
    }
    if (length(lost <- setdiff(as.character(unlist(e$overlaps)), ids))) probs <- c(probs, sprintf("%s: overlaps unknown variable %s", id, toString(lost)))
    if (!is.null(e$levels) && !identical(e$kind, "categorical")) probs <- c(probs, sprintf("%s: levels are for categorical variables", id))
    for (r in e$roles) {
      why <- tryCatch(timing_check(e, r), error = function(err) "unknown role or window")
      if (!is.null(why)) probs <- c(probs, sprintf("%s (%s): %s", id, r, why))
    }
  }
  if (length(probs)) stop("variable library problems:\n", paste("-", probs, collapse = "\n"), call. = FALSE)
  lib
}

#' Library variables offered for a role, with why any is not allowed
#' @param lib from [lib_load()]
#' @param role `"covariate"`, `"exposure_a"` or `"outcome"`
#' @param lookback covariate lookback in days
#' @return a tibble: `id`, `label`, `group` (heading on the screen),
#'   `allowed`, `reason`, `draft`
#' @keywords internal
lib_choices <- function(lib, role, lookback = PE_LOOKBACK_DAYS) {
  cs <- lib_codesets()
  es <- Filter(function(e) role %in% e$roles, lib)
  reason <- vapply(es, function(e) timing_check(e, role, lookback) %||% NA_character_, "")
  draft <- vapply(es, function(e) {
    !is.null(e$params$codeset) && isTRUE(cs$draft[cs$id == e$params$codeset])
  }, TRUE)
  tibble::tibble(
    id = unname(vapply(es, `[[`, "", "id")),
    label = unname(vapply(es, `[[`, "", "label")),
    group = unname(vapply(es, function(e) e$group %||% "General", "")),
    allowed = unname(is.na(reason)),
    reason = unname(reason),
    draft = unname(draft)
  )
}
