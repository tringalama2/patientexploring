# The ICD-10-CM code search on the eligibility screen (plan M4 task 3), over
# the CMS FY2025 code titles in inst/codesets/icd10cm_fy2025_<n>.csv (built by
# tools/codesets/build_icd10cm.R). Category rows (billable 0) can be picked
# with all their subcodes.

.icd_env <- new.env(parent = emptyenv())

.icd_table <- function() {
  if (is.null(.icd_env$t)) {
    fs <- sort(Sys.glob(file.path(system.file("codesets", package = "patientexploring", mustWork = TRUE), "icd10cm_fy2025_*.csv")))
    t <- do.call(rbind, lapply(fs, utils::read.csv, colClasses = "character", encoding = "UTF-8"))
    t$lower <- tolower(t$description)
    .icd_env$t <- t
  }
  .icd_env$t
}

#' Add the dot to ICD-10-CM codes stored without one
#' @keywords internal
icd_dot <- function(code) ifelse(nchar(code) > 3L, paste0(substr(code, 1, 3), ".", substring(code, 4)), code)

#' Search ICD-10-CM by code or by words
#' @param q what the resident typed: a code start ("I26", "i26.0") or words
#'   that must all appear in the title ("pulmonary embolism")
#' @param limit most rows to return
#' @return a data.frame: `code` (no dot), `billable` ("1"/"0"), `description`
#' @keywords internal
icd_search <- function(q, limit = 50L) {
  t <- .icd_table()
  q <- trimws(q %||% "")
  empty <- t[0, c("code", "billable", "description")]
  if (!nzchar(q)) return(empty)
  cq <- toupper(gsub(".", "", q, fixed = TRUE))
  if (grepl("^[A-Z][0-9][0-9A-Z]{0,5}$", cq)) {
    hit <- startsWith(t$code, cq)
  } else {
    words <- strsplit(tolower(q), "\\s+")[[1]]
    hit <- rep(TRUE, nrow(t))
    for (w in words) hit <- hit & grepl(w, t$lower, fixed = TRUE)
  }
  r <- t[hit, c("code", "billable", "description")]
  r <- r[order(nchar(r$code), r$code), ]
  utils::head(r, limit)
}

#' Signed-off condition code sets offered on the eligibility screen
#' @return a tibble from [lib_codesets()] with `role == "condition"`
#' @keywords internal
lib_condition_sets <- function() {
  cs <- lib_codesets()
  cs[cs$role == "condition", ]
}
