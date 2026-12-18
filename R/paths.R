# Where the app writes. Every write goes through pe_paths() so nothing lands
# outside the data folder (dev spec section 9).

#' Paths the app uses inside a data folder
#'
#' @param data_dir folder holding the PEDB CSV export
#' @return a list: `data_dir`, `app_dir` (`.patientexploring/`), `db`,
#'   `tmp`, `logs`, `log_file`, `progress_file`
#' @export
pe_paths <- function(data_dir) {
  data_dir <- normalizePath(data_dir, winslash = "/", mustWork = TRUE)
  app_dir <- file.path(data_dir, ".patientexploring")
  list(
    data_dir = data_dir,
    app_dir = app_dir,
    db = file.path(app_dir, "pedb.duckdb"),
    tmp = file.path(app_dir, "tmp"),
    logs = file.path(app_dir, "logs"),
    log_file = file.path(app_dir, "logs", "load.log"),
    progress_file = file.path(app_dir, "logs", "progress.json")
  )
}

.pe_ensure_dirs <- function(p) {
  for (d in c(p$app_dir, p$tmp, p$logs)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  invisible(p)
}
