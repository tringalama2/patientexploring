# Data guard: blocks data files from entering git (dev spec section 9,
# dev-environment 1.3). Used three ways:
#   1. tools/hooks/pre-commit runs it on the staged files;
#   2. CI runs it on every tracked file (`git ls-files`), which catches a
#      commit made with --no-verify;
#   3. tests source() it and call check_data_guard() directly.
#
# Usage: Rscript tools/check_data_guard.R <path> [<path> ...]
# Exit status 1 and a list of offending paths if any path breaks a rule.

# File types that can hold patient data or outputs.
.guard_data_ext <- "\\.(csv|tsv|duckdb|duckdb\\.wal|parquet|feather|arrow|docx|xlsx|xls|rds|rdata|rda|sas7bdat|dta|sav)$"

# The only places those file types may live (code sets, the column-name
# dictionary, and synthetic test data).
.guard_allowed_dirs <- "^(inst/codesets/|inst/dictionary/|tests/)"

.guard_max_bytes <- 5 * 1024^2

#' Return the paths that break the data-guard rules
#'
#' Rule 1: data-type files (see .guard_data_ext) only under the allowed dirs.
#' Rule 2: no file over 5 MB anywhere (checked only for files that exist).
#' @param paths character vector of repo-relative (or absolute) paths
#' @return the offending paths, `character(0)` if clean
check_data_guard <- function(paths) {
  paths <- as.character(paths)
  if (length(paths) == 0L) {
    return(character(0))
  }
  norm <- gsub("\\\\", "/", paths)
  norm <- sub("^\\./", "", norm)
  bad_type <- grepl(.guard_data_ext, norm, ignore.case = TRUE) &
    !grepl(.guard_allowed_dirs, norm)
  size <- file.size(paths) # NA for files that don't exist (e.g. deletions)
  too_big <- !is.na(size) & size > .guard_max_bytes
  paths[bad_type | too_big]
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  bad <- check_data_guard(args)
  if (length(bad) > 0L) {
    cat(
      "Data guard: these files must not be committed.\n",
      "Data files (csv, duckdb, parquet, docx, xlsx, ...) may only live in\n",
      "inst/codesets/, inst/dictionary/ or tests/, and no file may exceed 5 MB.\n",
      "Real PEDB data never belongs in this repository.\n\n",
      sep = ""
    )
    cat(paste0("  ", bad, "\n"), sep = "")
    quit(status = 1L, save = "no")
  }
  cat("Data guard: ", length(args), " file(s) checked, all clean.\n", sep = "")
}
