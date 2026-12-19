# Spike Task 5 (throwaway): the smallest app that proves the platform.
# Pick a folder -> load it in the background with a progress bar -> show the
# load summary and the fixed PE cohort's Table 1.
#
# Run from the repo root:
#   Rscript -e 'shiny::runApp("spike", launch.browser = TRUE)'
# or, to skip the folder dialog (tests, benchmarks):
#   PE_SPIKE_DIR=/path/to/export Rscript -e 'shiny::runApp("spike")'
#
# Why the load runs in a separate R process (mirai + ExtendedTask): a 4 GB
# load takes minutes, and Shiny can't redraw or respond while its own R
# process is busy. The worker writes progress to a small JSON file that the
# app polls twice a second.

options(shiny.host = "127.0.0.1", shiny.sanitize.errors = TRUE)

spike_root <- function() {
  r <- Sys.getenv("PE_APP_ROOT")
  if (nzchar(r)) {
    return(normalizePath(r, winslash = "/"))
  }
  here <- getwd()
  if (file.exists(file.path(here, "DESCRIPTION"))) {
    return(normalizePath(here, winslash = "/"))
  }
  normalizePath(file.path(here, ".."), winslash = "/")
}

# Use the package source when running from the repo (development), and the
# installed package otherwise (packaged app).
spike_load_pkg <- function(root) {
  if (file.exists(file.path(root, "DESCRIPTION")) && requireNamespace("pkgload", quietly = TRUE)) {
    suppressMessages(pkgload::load_all(root, quiet = TRUE, export_all = FALSE, helpers = FALSE))
  } else {
    library(patientexploring)
  }
  invisible(TRUE)
}

local({
  root <- spike_root()
  spike_load_pkg(root)
  spike_dir <- if (file.exists(file.path(root, "spike", "cohort.R"))) file.path(root, "spike") else getwd()
  source(file.path(spike_dir, "cohort.R"), local = globalenv())
  source(file.path(spike_dir, "table1.R"), local = globalenv())
})

# shinyFiles sizes its folder panes at half the window height, which pushes
# the Cancel/Select buttons below the bottom of a laptop-sized app window.
# Size the panes from what is left after the dialog's header and footer.
spike_dialog_css <- "
.sF-modal.modal-dialog { margin-top: 0.75rem; margin-bottom: 0.75rem; }
.sF-modal .sF-dirWindow { min-height: 0; }
.sF-modal .sF-dirInfo > div { height: max(150px, calc(100vh - 380px)); }
"

spike_ui <- function() {
  bslib::page_sidebar(
    title = "PatientExploring (platform spike)",
    sidebar = bslib::sidebar(
      width = 320,
      shiny::tags$head(shiny::tags$style(shiny::HTML(spike_dialog_css))),
      shinyFiles::shinyDirButton("dir", "Choose data folder", "Folder with PatientExploreR CSVs"),
      shiny::uiOutput("dir_text"),
      shiny::actionButton("load", "Load data", class = "btn-primary"),
      shiny::uiOutput("progress")
    ),
    bslib::card(
      bslib::card_header("Data loaded"),
      shiny::uiOutput("summary")
    ),
    bslib::card(
      bslib::card_header("Table 1: first PE admission (principal I26.x), by in-hospital death"),
      gt::gt_output("table1")
    )
  )
}

spike_server <- function(input, output, session) {
  root <- spike_root()
  roots <- c(Home = normalizePath("~", winslash = "/"), shinyFiles::getVolumes()())
  shinyFiles::shinyDirChoose(input, "dir", roots = roots, session = session)

  start_dir <- Sys.getenv("PE_SPIKE_DIR")
  data_dir <- shiny::reactiveVal(if (nzchar(start_dir)) normalizePath(start_dir, winslash = "/") else NULL)
  shiny::observeEvent(input$dir, {
    p <- shinyFiles::parseDirPath(roots, input$dir)
    if (length(p) == 1L && nzchar(p)) data_dir(normalizePath(p, winslash = "/"))
  })
  output$dir_text <- shiny::renderUI({
    if (is.null(data_dir())) shiny::p("No folder chosen yet.") else shiny::p(shiny::tags$code(data_dir()))
  })

  load_task <- shiny::ExtendedTask$new(function(dir, root, progress_file) {
    mirai::mirai(
      {
        if (file.exists(file.path(root, "DESCRIPTION")) && requireNamespace("pkgload", quietly = TRUE)) {
          suppressMessages(pkgload::load_all(root, quiet = TRUE, export_all = FALSE, helpers = FALSE))
        } else {
          library(patientexploring)
        }
        t0 <- Sys.time()
        prog <- function(done, total, label) {
          writeLines(jsonlite::toJSON(list(done = done, total = total, label = label), auto_unbox = TRUE),
            progress_file)
        }
        con <- pe_build_db(dir, progress = prog)
        rebuilt <- isTRUE(attr(con, "rebuilt"))
        s <- pe_db_summary(con)
        pe_close(pe_paths(dir)$db)
        s$rebuilt <- rebuilt
        s$load_seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
        s
      },
      dir = dir, root = root, progress_file = progress_file
    )
  })

  shiny::observeEvent(input$load, {
    shiny::req(data_dir())
    pf <- pe_paths(data_dir())$progress_file
    dir.create(dirname(pf), recursive = TRUE, showWarnings = FALSE)
    unlink(pf)
    load_task$invoke(data_dir(), root, pf)
  })

  progress <- shiny::reactivePoll(500, session,
    checkFunc = function() {
      d <- data_dir()
      if (is.null(d)) return(NULL)
      f <- file.path(d, ".patientexploring", "logs", "progress.json")
      if (file.exists(f)) file.mtime(f) else NULL
    },
    valueFunc = function() {
      d <- data_dir()
      f <- file.path(d, ".patientexploring", "logs", "progress.json")
      if (is.null(d) || !file.exists(f)) return(NULL)
      tryCatch(jsonlite::read_json(f), error = function(e) NULL)
    }
  )

  output$progress <- shiny::renderUI({
    st <- load_task$status()
    if (st == "initial") return(NULL)
    if (st == "error") {
      return(shiny::div(class = "text-danger", "Loading failed. Check that the folder holds PatientExploreR CSV exports."))
    }
    pr <- progress()
    pct <- if (st == "success") 100 else if (is.null(pr)) 0 else round(100 * pr$done / max(1, pr$total))
    label <- if (st == "success") "Done" else if (is.null(pr)) "Starting..." else paste("Loading", pr$label)
    shiny::div(
      shiny::div(class = "progress", role = "progressbar",
        shiny::div(class = "progress-bar", style = sprintf("width: %d%%", pct), sprintf("%d%%", pct))),
      shiny::p(class = "small", label)
    )
  })

  summary <- shiny::reactive({
    shiny::req(load_task$status() == "success")
    load_task$result()
  })

  output$summary <- shiny::renderUI({
    s <- summary()
    fmt <- function(x) format(x, big.mark = ",", scientific = FALSE)
    shiny::tags$dl(
      class = "row",
      shiny::tags$dt(class = "col-sm-5", "Patients (Fresno)"), shiny::tags$dd(class = "col-sm-7", id = "n_patients", fmt(s$patients)),
      shiny::tags$dt(class = "col-sm-5", "Inpatient admissions"), shiny::tags$dd(class = "col-sm-7", fmt(s$admissions)),
      shiny::tags$dt(class = "col-sm-5", "Encounter dates"), shiny::tags$dd(class = "col-sm-7", paste(s$date_min, "to", s$date_max)),
      shiny::tags$dt(class = "col-sm-5", "Non-Fresno rows dropped"), shiny::tags$dd(class = "col-sm-7", fmt(s$dropped_non_fresno)),
      shiny::tags$dt(class = "col-sm-5", "Values that couldn't be read"), shiny::tags$dd(class = "col-sm-7", fmt(s$load_issues)),
      shiny::tags$dt(class = "col-sm-5", "Load time"), shiny::tags$dd(class = "col-sm-7",
        sprintf("%.1f s (%s)", s$load_seconds, if (isTRUE(s$rebuilt)) "built" else "reused"))
    )
  })

  output$table1 <- gt::render_gt({
    shiny::req(summary())
    con <- pe_build_db(data_dir()) # reuses the database the worker just built
    on.exit(pe_close(pe_paths(data_dir())$db))
    df <- spike_cohort(con)
    shiny::validate(shiny::need(nrow(df) > 0, "No patients match the spike cohort."))
    gtsummary::as_gt(spike_table1(df))
  })
}

# The packaged app's launcher adds its bundled library with an in-process
# `.libPaths()` call, which child processes do not inherit. A mirai worker is a
# new Rscript, so without this it cannot find mirai, and daemons() waits for a
# worker that never connects. Exporting the library paths through the
# environment fixes that. R_LIBS_SITE is the one that survives the portable
# R's Rprofile.site, which resets .libPaths() at startup.
#
# The worker also starts in the app's working directory and reads the user's
# startup files. Launched from a terminal inside this repo, that means the
# repo's .Rprofile, which activates renv and replaces the library paths, so the
# worker dies with "there is no package called 'mirai'". A ~/.Rprofile or
# ~/.Renviron that sets library paths does the same. Pointing R_PROFILE_USER
# and R_ENVIRON_USER at a file that does not exist makes the worker skip them:
# it gets exactly the library paths of the app that started it.
spike_share_libpaths <- function() {
  lp <- paste(.libPaths(), collapse = .Platform$path.sep)
  no_file <- file.path(tempdir(), "no-startup-file")
  Sys.setenv(
    R_LIBS = lp, R_LIBS_USER = lp, R_LIBS_SITE = lp,
    R_PROFILE_USER = no_file, R_ENVIRON_USER = no_file
  )
  invisible(lp)
}

spike_app <- function() {
  if (mirai::daemons_set() == FALSE) {
    spike_share_libpaths()
    mirai::daemons(1)
    shiny::onStop(function() mirai::daemons(0))
  }
  shiny::shinyApp(spike_ui(), spike_server)
}

spike_run_app <- function(launch.browser = TRUE) {
  shiny::runApp(spike_app(), host = "127.0.0.1", launch.browser = launch.browser)
}

spike_app()
