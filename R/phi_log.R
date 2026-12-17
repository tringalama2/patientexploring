# PHI-safe logging (dev spec section 9). A log line holds an event name, the
# names of tables/files/steps, and numbers. Nothing else is accepted, so a
# patient value can't reach the log even by mistake.

.phi_name_keys <- c("table", "file", "status", "step", "error_class")

#' Append one PHI-safe line to a log file
#'
#' @param log_file path of the log
#' @param event event name, letters/digits/underscore only
#' @param ... named values: numbers or logicals, or short names for the keys
#'   `table`, `file` (reduced to its base name), `status`, `step`, `error_class`
#' @return the line, invisibly
#' @keywords internal
phi_log <- function(log_file, event, ...) {
  stopifnot(is.character(event), length(event) == 1L, grepl("^[A-Za-z0-9_]+$", event))
  vals <- list(...)
  parts <- character(0)
  for (k in names(vals)) {
    v <- vals[[k]]
    if (length(v) != 1L) stop("phi_log: '", k, "' must be a single value")
    if (is.numeric(v) || is.logical(v)) {
      parts <- c(parts, paste0(k, "=", format(v, scientific = FALSE)))
    } else if (is.character(v) && k %in% .phi_name_keys) {
      if (k == "file") v <- basename(v)
      if (nchar(v) > 120 || grepl("[\r\n]", v)) stop("phi_log: '", k, "' is not a short name")
      parts <- c(parts, paste0(k, "=", v))
    } else {
      stop("phi_log: '", k, "' is not an allowed log value")
    }
  }
  line <- paste(format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), event, paste(parts, collapse = " "))
  dir.create(dirname(log_file), recursive = TRUE, showWarnings = FALSE)
  cat(line, "\n", file = log_file, append = TRUE, sep = "")
  invisible(line)
}
