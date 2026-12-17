# Repository root, for sourcing scripts in tools/ and spike/ (they are not
# part of the installed package).
pe_repo_root <- function() {
  normalizePath(testthat::test_path("..", ".."), winslash = "/")
}
source(file.path(pe_repo_root(), "tools", "check_data_guard.R"), local = TRUE)
