# DuckDB connection with the dev spec section 4.1 settings, and a small
# registry so one R session holds at most one connection per database file.
# (DuckDB won't open the same file twice in one process, and Windows can't
# replace a file that is still open.)

.pe_state <- new.env(parent = emptyenv())
.pe_state$cons <- list()

#' Connect to a PatientExploring DuckDB file
#'
#' Applies: `threads` = cores - 1, `memory_limit` = 60% of RAM,
#' `temp_directory` = `tmp/` next to the database (so big joins spill beside
#' the data, not into the system temp folder), and, unless
#' `external_access = TRUE`, `enable_external_access = false` so DuckDB can't
#' read or write files outside its database once the CSVs are loaded.
#'
#' @param db_path path of the `.duckdb` file
#' @param read_only open read-only
#' @param external_access keep DuckDB's file access on (only the loader needs it)
#' @return a DBI connection
#' @export
db_connect <- function(db_path, read_only = FALSE, external_access = FALSE) {
  drv <- duckdb::duckdb(dbdir = db_path, read_only = read_only, shared_home = FALSE, allow_extensions = FALSE)
  con <- DBI::dbConnect(drv)
  threads <- max(1L, (.pe_cores()) - 1L)
  DBI::dbExecute(con, sprintf("SET threads = %d", threads))
  default_mem <- DBI::dbGetQuery(con, "SELECT current_setting('memory_limit') AS m")$m
  mem <- .pe_parse_bytes(default_mem) # DuckDB's default is 80% of RAM
  if (!is.na(mem)) {
    DBI::dbExecute(con, sprintf("SET memory_limit = '%.0fMB'", mem * 0.75 / 1024^2))
  }
  tmp <- file.path(dirname(db_path), "tmp")
  dir.create(tmp, showWarnings = FALSE, recursive = TRUE)
  DBI::dbExecute(con, sprintf("SET temp_directory = %s", DBI::dbQuoteString(con, tmp)))
  if (!external_access) DBI::dbExecute(con, "SET enable_external_access = false")
  con
}

`%||%` <- function(a, b) if (is.null(a)) b else a

.pe_cores <- function() {
  n <- parallel::detectCores(logical = TRUE)
  if (is.na(n)) 2L else as.integer(n)
}

.pe_parse_bytes <- function(x) {
  m <- regmatches(x, regexec("^\\s*([0-9.]+)\\s*([KMGT]i?B)\\s*$", x))[[1]]
  if (length(m) != 3) {
    return(NA_real_)
  }
  mult <- c(KB = 1e3, MB = 1e6, GB = 1e9, TB = 1e12, KiB = 1024, MiB = 1024^2, GiB = 1024^3, TiB = 1024^4)
  as.numeric(m[2]) * mult[[m[3]]]
}

.pe_registered <- function(db_path) {
  con <- .pe_state$cons[[db_path]]
  if (!is.null(con) && DBI::dbIsValid(con)) con else NULL
}

.pe_register <- function(db_path, con) {
  .pe_state$cons[[db_path]] <- con
  con
}

#' Close the connection this session holds on a database file, if any
#' @param db_path path of the `.duckdb` file
#' @export
pe_close <- function(db_path) {
  con <- .pe_state$cons[[db_path]]
  if (!is.null(con) && DBI::dbIsValid(con)) DBI::dbDisconnect(con, shutdown = TRUE)
  .pe_state$cons[[db_path]] <- NULL
  invisible(TRUE)
}
