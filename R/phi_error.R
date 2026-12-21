# Errors shown to the resident (dev spec section 9). The message is plain and
# carries a reference number; the log gets the condition class, the screen and
# the reference. conditionMessage() never leaves this function: a cast error
# can quote a cell value.

#' Run an expression, turning any error into a PHI-safe message
#'
#' @param expr expression to evaluate
#' @param where short name of the screen or step (letters, digits, underscore)
#' @param log_file log to append to, or NULL to skip logging
#' @return `list(ok, value, ref, message)`
#' @keywords internal
phi_handle_error <- function(expr, where, log_file = NULL) {
  tryCatch(
    list(ok = TRUE, value = expr, ref = NA_integer_, message = ""),
    error = function(e) {
      ref <- sample.int(899999L, 1L) + 100000L
      if (!is.null(log_file)) {
        phi_log(log_file, "app_error", step = where, error_class = class(e)[1], ref = ref)
      }
      list(ok = FALSE, value = NULL, ref = ref,
        message = sprintf("Something went wrong on this screen. Nothing was saved or sent anywhere. If it keeps happening, give the PatientExploring Build Team reference %d.", ref))
    }
  )
}
