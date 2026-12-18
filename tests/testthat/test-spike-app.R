# UI happy path for the spike app (spike plan Task 5). Linux CI only: it needs
# headless Chrome, and one OS is enough for a throwaway UI.
test_that("spike app loads a folder and shows the summary and Table 1", {
  skip_on_cran()
  skip_on_os(c("windows", "mac"))
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "no Chrome available")

  # A fresh copy, so this test builds its own database.
  d <- file.path(tempdir(), "pe app \u00e9")
  unlink(d, recursive = TRUE)
  dir.create(d)
  m <- synth_generate(d, n_patients = 2000, seed = 42, profile = "light")
  n_patients <- m$rows$patients - m$sf_rows$patients

  withr::local_envvar(PE_SPIKE_DIR = d, PE_APP_ROOT = pe_repo_root())
  app <- shinytest2::AppDriver$new(
    file.path(pe_repo_root(), "spike"),
    name = "spike", load_timeout = 60 * 1000, timeout = 30 * 1000
  )
  withr::defer(app$stop())
  app$click("load")
  app$wait_for_js("document.querySelector('#n_patients') !== null", timeout = 120 * 1000)
  expect_equal(app$get_text("#n_patients"), format(n_patients, big.mark = ","))
  app$wait_for_js("document.querySelector('#table1 table') !== null", timeout = 120 * 1000)
  expect_match(app$get_html("#table1"), "Died in hospital|Survived to discharge")
  # the background load must not leave anything outside the data folder
  expect_true(file.exists(file.path(d, ".patientexploring", "pedb.duckdb")))
})

# The packaged app adds its bundled library with an in-process .libPaths()
# call. A mirai worker is a new Rscript that does not inherit that, so the app
# must export the paths through the environment (bug seen on the Mac build:
# "there is no package called 'mirai'", then a 180 s startup timeout).
test_that("a child Rscript sees the libraries the app sees", {
  skip_on_cran()
  exprs <- parse(file.path(pe_repo_root(), "spike", "app.R"), keep.source = FALSE)
  env <- new.env()
  for (e in exprs) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) &&
        identical(e[[2]], as.name("spike_share_libpaths"))) eval(e, env)
  }
  expect_true(is.function(env$spike_share_libpaths))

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
  env$spike_share_libpaths()
  expect_true(child_has_mirai())
})
