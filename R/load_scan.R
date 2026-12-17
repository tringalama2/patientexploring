# Loader step 1-2 (dev spec 4.1): find every CSV under the data folder and
# decide which PEDB table it holds from its header row alone. File names are
# ignored, because real exports use names like subset01labs.csv.

#' The PEDB column dictionary shipped with the package
#'
#' @param which `"v1"` (the 10 tables v1 uses: table, column, type) or
#'   `"excluded"` (UCSF-only tables v1 must skip: table, column)
#' @return a data frame
#' @export
pe_dictionary <- function(which = c("v1", "excluded")) {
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

#' Scan a data folder and match each CSV to a PEDB table by its header
#'
#' A file belongs to the table whose dictionary columns cover the largest share
#' of the file's header columns, if that share is at least
#' `PE_MIN_HEADER_MATCH` (80%).
#'
#' @param data_dir folder holding the export (searched recursively, skipping
#'   `.patientexploring/`)
#' @return a tibble: `file` (path relative to `data_dir`), `table`,
#'   `match_share`, `status` (`"use"`, `"excluded_ucsf_only"`, `"unknown"`)
#' @export
load_scan <- function(data_dir) {
  files <- list.files(data_dir,
    pattern = "\\.csv$", recursive = TRUE, ignore.case = TRUE,
    all.files = FALSE
  )
  files <- sort(files[!grepl("(^|/)\\.patientexploring/", files)])
  v1 <- pe_dictionary("v1")
  ex <- pe_dictionary("excluded")
  cand <- c(
    split(v1$column, v1$table),
    stats::setNames(split(ex$column, ex$table), paste0("excluded:", names(split(ex$column, ex$table))))
  )
  out <- lapply(files, function(f) {
    hdr <- .read_header(file.path(data_dir, f))
    if (length(hdr) == 0L) {
      return(list(file = f, table = NA_character_, match_share = 0, status = "unknown"))
    }
    shares <- vapply(cand, function(cols) mean(hdr %in% cols), 0)
    best <- names(which.max(shares)) # ties go to the v1 table (listed first)
    share <- max(shares)
    if (share < PE_MIN_HEADER_MATCH) {
      list(file = f, table = NA_character_, match_share = share, status = "unknown")
    } else if (startsWith(best, "excluded:")) {
      list(file = f, table = sub("^excluded:", "", best), match_share = share, status = "excluded_ucsf_only")
    } else {
      list(file = f, table = best, match_share = share, status = "use")
    }
  })
  tibble::tibble(
    file = vapply(out, `[[`, "", "file"),
    table = vapply(out, `[[`, "", "table"),
    match_share = vapply(out, `[[`, 0, "match_share"),
    status = vapply(out, `[[`, "", "status")
  )
}
