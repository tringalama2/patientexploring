# Library paths for the app's background worker (spike PRs 3 and 5, kept for
# the v1 app).

# The packaged app adds its bundled library with an in-process .libPaths()
# call. A mirai worker is a new Rscript that does not inherit that, so the app
# must export the paths through the environment (bug seen on the Mac build:
# "there is no package called 'mirai'", then a 180 s startup timeout).
test_that("a child Rscript sees the libraries the app sees", {
  skip_on_cran()

  rscript <- file.path(R.home("bin"), "Rscript")
  child_has_mirai <- function() {
    out <- suppressWarnings(system2(
      rscript, c("--vanilla", "-e", shQuote("cat(requireNamespace('mirai', quietly = TRUE))")),
      stdout = TRUE, stderr = FALSE
    ))
    identical(tail(out, 1), "TRUE")
  }

  withr::local_envvar(R_LIBS = NA, R_LIBS_USER = NA, R_LIBS_SITE = NA)
  skip_if(child_has_mirai(), "mirai is in the default library, nothing to test")
  withr::local_envvar(R_PROFILE_USER = NA, R_ENVIRON_USER = NA)
  .app_share_libpaths()
  expect_true(child_has_mirai())
})

# Launched from a terminal inside this repo, the app's worker started in the
# repo and ran its .Rprofile (renv), which replaced the library paths: the
# local Mac build failed with "there is no package called 'mirai'". The worker
# must skip the user's startup files. This mimics renv, which sets the library
# list directly and so also drops R_LIBS_SITE.
test_that("a child Rscript ignores a project .Rprofile that resets the library", {
  skip_on_cran()

  proj <- withr::local_tempdir()
  writeLines('assign(".lib.loc", .Library, envir = environment(.libPaths))', file.path(proj, ".Rprofile"))
  rscript <- file.path(R.home("bin"), "Rscript")
  child_has_mirai <- function() {
    out <- withr::with_dir(proj, suppressWarnings(system2(
      rscript, c("-e", shQuote("cat(requireNamespace('mirai', quietly = TRUE))")),
      stdout = TRUE, stderr = FALSE
    )))
    identical(tail(out, 1), "TRUE")
  }

  withr::local_envvar(
    R_LIBS = NA, R_LIBS_USER = NA, R_LIBS_SITE = NA, R_PROFILE_USER = NA, R_ENVIRON_USER = NA
  )
  skip_if(nzchar(system.file(package = "mirai", lib.loc = .Library)), "mirai is in R's own library")
  expect_false(child_has_mirai())
  withr::local_envvar(R_PROFILE_USER = NA, R_ENVIRON_USER = NA)
  .app_share_libpaths()
  expect_true(child_has_mirai())
})
