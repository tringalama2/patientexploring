# All the real-data checks of plan M8 in one run: check 24 (admission types and
# the two NIS cohorts), T9 (built treatments), T10 (labs and cause-specific
# readmission) and T11 (durations). Each script's header says what it answers.
#
# Prints AGGREGATES ONLY, as each script does: counts, with 1 to 10 shown as
# "<11". No IDs, dates or free text. Writes nothing but the app's own database
# beside the export.
#
# Usage (from the repo root):
#   R_ENVIRON_USER=/dev/null PE_REAL_DATA=~/Downloads/rhf Rscript tools/validate/m8_checks.R

m8_scripts <- c("fresno_checks.R", "nis_checks.R", "t9_built_treatment.R", "t10_labs.R", "t11_duration.R")
for (f in m8_scripts) source(file.path("tools", "validate", f))

# One part failing doesn't stop the others. The error's text can quote a data
# value, so only the part's name is printed.
m8_run <- function(con) {
  parts <- list(`Check 24` = nis_print, T9 = t9_print, T10 = t10_print, T11 = t11_print)
  ok <- vapply(names(parts), function(p) {
    r <- tryCatch({ parts[[p]](con); TRUE }, error = function(e) FALSE)
    if (!r) cat("\n", p, " could not run on this export.\n", sep = "")
    r
  }, TRUE)
  invisible(ok)
}

if (sys.nframe() == 0L) {
  real <- Sys.getenv("PE_REAL_DATA")
  if (!nzchar(real)) stop("Set PE_REAL_DATA to the export folder first.", call. = FALSE)
  real <- path.expand(real)
  if (startsWith(normalizePath(real, winslash = "/"), normalizePath(".", winslash = "/"))) {
    stop("PE_REAL_DATA points inside this repository. Move the data outside the repo first.", call. = FALSE)
  }
  cat("Loading (first time can take several minutes)...\n")
  m8_run(pe_build_db(real))
  pe_close(pe_paths(real)$db)
}
