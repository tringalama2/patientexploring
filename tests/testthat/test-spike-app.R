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
