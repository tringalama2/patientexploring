# Loader step 1-2 (dev spec 4.1): find every CSV under the data folder and
# decide which PEDB table it holds from its header row alone. File names are
# ignored, because real exports use names like subset01labs.csv.

#' The PEDB column dictionary shipped with the package
#'
#' @param which `"v1"` (the 10 tables v1 uses: table, column, type),
#'   `"excluded"` (UCSF-only tables v1 must skip: table, column), or
#'   `"ignored"` (UCSF-only columns of v1 tables that real exports still carry,
#'   so they count as known when matching headers: table, column)
#' @return a data frame
#' @export
pe_dictionary <- function(which = c("v1", "excluded", "ignored")) {
  which <- match.arg(which)
  f <- system.file("dictionary", sprintf("pedb_%s_columns.csv", which),
    package = "patientexploring", mustWork = TRUE
  )
  utils::read.csv(f, stringsAsFactors = FALSE)
}

.read_header <- function(path) {
  con <- file(path, open = "r", encoding = "UTF-8")
  on.exit(close(con))
  h <- readLines(con, n = 1L, warn = FALSE)
  if (length(h) == 0L) {
    return(character(0))
  }
  h <- sub("^\ufeff", "", h) # byte-order mark from Excel-style exports
  cols <- strsplit(h, ",", fixed = TRUE)[[1]]
  cols <- tolower(trimws(gsub('^"|"$', "", trimws(cols))))
  cols[nzchar(cols)]
}

# Columns every table carries; they say nothing about which table a file is.
.pe_shared_cols <- c("patient_id", "data_source")
# Person-level tables. Real exports repeat their columns inside other tables'
# files (coverage.csv carries every patient column), so a file only counts as
# one of these when no event table matches it.
.pe_person_tables <- c("patients", "patient_race")
# A file must share at least this many table-specific columns with a table.
.pe_min_specific_cols <- 2L

#' Scan a data folder and match each CSV to a PEDB table by its header
#'
#' For each file, count the header columns specific to each table (all but
#' `patient_id` and `data_source`). The file belongs to the event table with
#' the most such columns (at least 2); if no event table matches, to the
#' person-level table (`patients`, then `patient_race`) with the most. Files
#' holding only `patient_id` (ID lists used to split an export) are skipped as
#' `"id_list"`. A match also needs at least `PE_MIN_HEADER_MATCH` (80%) of the
#' header to be known PEDB columns, because real exports repeat patient columns
#' inside other tables.
#'
#' @param data_dir folder holding the export (searched recursively, skipping
#'   `.patientexploring/`)
#' @return a tibble: `file` (path relative to `data_dir`), `table`,
#'   `match_share` (share of header columns that are known PEDB columns),
#'   `status` (`"use"`, `"excluded_ucsf_only"`, `"id_list"`, `"unknown"`),
#'   `has_race` (header carries `patient_race`, so a patients file can also
#'   feed `patient_race`)
#' @export
load_scan <- function(data_dir) {
  files <- list.files(data_dir,
    pattern = "\\.csv$", recursive = TRUE, ignore.case = TRUE,
    all.files = FALSE
  )
  files <- sort(files[!grepl("(^|/)\\.patientexploring/", files)])
  v1 <- pe_dictionary("v1")
  ex <- pe_dictionary("excluded")
  ig <- pe_dictionary("ignored")
  known <- unique(c(v1$column, ex$column, ig$column))
  spec <- function(cols) setdiff(cols, .pe_shared_cols)
  cand <- c(
    lapply(split(v1$column, v1$table), spec),
    stats::setNames(
      lapply(split(ex$column, ex$table), spec),
      paste0("excluded:", names(split(ex$column, ex$table)))
    )
  )
  person <- names(cand) %in% .pe_person_tables
  row <- function(f, table, share, status, race = FALSE) {
    list(file = f, table = table, match_share = share, status = status, has_race = race)
  }

  out <- lapply(files, function(f) {
    hdr <- .read_header(file.path(data_dir, f))
    if (length(hdr) == 0L) return(row(f, NA_character_, 0, "unknown"))
    share <- mean(hdr %in% known)
    if (length(setdiff(hdr, .pe_shared_cols)) == 0L) return(row(f, NA_character_, share, "id_list"))
    n <- vapply(cand, function(cols) sum(hdr %in% cols), 0L)
    pick <- function(which) {
      m <- n[which]
      if (length(m) == 0L || max(m) < .pe_min_specific_cols) return(NULL)
      names(m)[which.max(m)] # ties go to the table listed first
    }
    best <- pick(!person) %||% pick(person)
    race <- "patient_race" %in% hdr
    if (is.null(best) || share < PE_MIN_HEADER_MATCH) {
      row(f, NA_character_, share, "unknown")
    } else if (startsWith(best, "excluded:")) {
      row(f, sub("^excluded:", "", best), share, "excluded_ucsf_only")
    } else {
      row(f, best, share, "use", race)
    }
  })
  tibble::tibble(
    file = vapply(out, `[[`, "", "file"),
    table = vapply(out, `[[`, "", "table"),
    match_share = vapply(out, `[[`, 0, "match_share"),
    status = vapply(out, `[[`, "", "status"),
    has_race = vapply(out, `[[`, FALSE, "has_race")
  )
}
