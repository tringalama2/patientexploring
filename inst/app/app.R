# The PatientExploring desktop app (packaged with shinyelectron, and used by
# the end-to-end test). From a source checkout it loads the package source;
# in the packaged app it uses the installed package.
#
#   Rscript -e 'shiny::runApp("inst/app", launch.browser = TRUE)'
#
# PE_START_DIR preselects a data folder (tests, demos).

options(shiny.host = "127.0.0.1", shiny.sanitize.errors = TRUE)

local({
  root <- Sys.getenv("PE_APP_ROOT")
  if (!nzchar(root)) root <- normalizePath(file.path(getwd(), "..", ".."), winslash = "/", mustWork = FALSE)
  desc <- file.path(root, "DESCRIPTION")
  is_repo <- file.exists(desc) && identical(unname(read.dcf(desc, fields = "Package")[1, 1]), "patientexploring")
  if (is_repo && requireNamespace("pkgload", quietly = TRUE)) {
    suppressMessages(pkgload::load_all(root, quiet = TRUE, export_all = FALSE, helpers = FALSE))
  } else {
    library(patientexploring)
  }
})

pe_app_object(Sys.getenv("PE_START_DIR"))
