# PHI can't leave by construction (dev spec section 9): package code has no
# network or install calls, and no HTTP package is imported.
test_that("package code has no network or install calls", {
  r_files <- list.files(file.path(pe_repo_root(), "R"), full.names = TRUE)
  src <- unlist(lapply(r_files, readLines))
  expect_false(any(grepl("httr|curl::|download\\.file|url\\(|install\\.packages", src)))
})

test_that("DESCRIPTION imports no HTTP packages", {
  d <- read.dcf(file.path(pe_repo_root(), "DESCRIPTION"), fields = "Imports")
  expect_false(grepl("httr|curl|RCurl|httpuv|crul", d[1, "Imports"]))
})
