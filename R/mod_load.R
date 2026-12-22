# Screen 0: load data (design spec 6). The first load of a 4 GB export takes
# minutes, so it runs in a mirai worker behind an ExtendedTask, and the worker
# reports progress through a small JSON file that the screen polls (spike
# Task 5). Later opens reuse the DuckDB file and take a fraction of a second.

.dialog_css <- "
.sF-modal.modal-dialog { margin-top: 0.75rem; margin-bottom: 0.75rem; }
.sF-modal .sF-dirWindow { min-height: 0; }
.sF-modal .sF-dirInfo > div { height: max(150px, calc(100vh - 380px)); }
"

#' The load itself (runs in the worker)
#' @return the [pe_db_summary()] list plus `rebuilt` and `load_seconds`
#' @keywords internal
.load_run <- function(dir, progress_file) {
  t0 <- Sys.time()
  prog <- function(done, total, label) {
    writeLines(jsonlite::toJSON(list(done = done, total = total, label = label), auto_unbox = TRUE), progress_file)
  }
  con <- tryCatch(pe_build_db(dir, progress = prog), pe_db_locked = function(e) NULL)
  if (is.null(con)) return(list(locked = TRUE))
  rebuilt <- isTRUE(attr(con, "rebuilt"))
  s <- pe_db_summary(con)
  pe_close(pe_paths(dir)$db)
  s$rebuilt <- rebuilt
  s$load_seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  s
}

#' After the worker: open the app's own connection and remember the folder
#' @keywords internal
.load_finish <- function(state, summary) {
  force(summary)
  dir <- normalizePath(state$data_dir, winslash = "/")
  state$con <- pe_build_db(dir)
  state$summary <- summary
  state$count <- NULL
  state$results <- NULL
  recent_add(dir)
  invisible(TRUE)
}

mod_load_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$head(shiny::tags$style(shiny::HTML(.dialog_css))),
    shiny::p(help_text("load.folder")),
    shiny::p(class = "small text-muted", help_text("load.split")),
    shiny::div(class = "d-flex gap-2 align-items-center",
      shinyFiles::shinyDirButton(ns("dir"), "Choose data folder", "Folder with PatientExploreR CSVs"),
      shiny::uiOutput(ns("recent"), inline = TRUE)),
    shiny::uiOutput(ns("dir_text")),
    shiny::actionButton(ns("load"), "Load data", class = "btn-primary", title = help_text("load.button")),
    shiny::uiOutput(ns("load_msg")),
    shiny::uiOutput(ns("progress")),
    shiny::uiOutput(ns("summary")),
    shiny::hr(),
    shiny::h5("Saved studies"),
    shiny::p(class = "small", help_text("load.study_files")),
    shiny::div(class = "d-flex gap-2",
      shinyFiles::shinyFilesButton(ns("open_study"), "Open a saved study", "Choose a study file", multiple = FALSE),
      shinyFiles::shinySaveButton(ns("save_study"), "Save this study", "Save the study as", filetype = list(study = "json"))),
    shiny::uiOutput(ns("study_msg"))
  )
}

mod_load_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    roots <- c(Home = normalizePath("~", winslash = "/"), shinyFiles::getVolumes()())
    shinyFiles::shinyDirChoose(input, "dir", roots = roots, session = session)
    shinyFiles::shinyFileChoose(input, "open_study", roots = roots, session = session, filetypes = "json")
    shinyFiles::shinyFileSave(input, "save_study", roots = roots, session = session)
    study_msg <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$dir, {
      p <- shinyFiles::parseDirPath(roots, input$dir)
      if (length(p) == 1L && nzchar(p)) state$data_dir <- normalizePath(p, winslash = "/")
    })
    output$recent <- shiny::renderUI({
      r <- recent_folders()
      r <- r[dir.exists(r)]
      if (!length(r)) return(NULL)
      shiny::selectInput(session$ns("recent_pick"), NULL, c("Recent folders" = "", r), width = "320px")
    })
    shiny::observeEvent(input$recent_pick, {
      if (nzchar(input$recent_pick) && dir.exists(input$recent_pick)) state$data_dir <- input$recent_pick
    })
    output$dir_text <- shiny::renderUI({
      if (is.null(state$data_dir)) shiny::p(class = "text-muted", "No folder chosen yet.") else shiny::p(shiny::tags$code(state$data_dir))
    })

    load_task <- shiny::ExtendedTask$new(function(dir, root, progress_file) {
      mirai::mirai({
        if (nzchar(root)) {
          suppressMessages(pkgload::load_all(root, quiet = TRUE, export_all = FALSE, helpers = FALSE))
        } else {
          library(patientexploring)
        }
        getFromNamespace(".load_run", "patientexploring")(dir, progress_file)
      }, dir = dir, root = root, progress_file = progress_file)
    })

    load_msg <- shiny::reactiveVal(NULL)
    output$load_msg <- shiny::renderUI(if (!is.null(load_msg())) shiny::div(class = "text-danger mt-2", load_msg()))
    shiny::observeEvent(input$load, {
      shiny::req(state$data_dir)
      # A new load re-locks the later screens until it succeeds (review finding 4).
      state$summary <- NULL
      state$results <- NULL
      state$count <- NULL
      load_msg(NULL)
      if (!dir.exists(state$data_dir)) {
        load_msg("That folder can't be found any more. Choose it again.")
        return()
      }
      if (!is.null(state$con)) {
        pe_close(pe_paths(state$data_dir)$db)
        state$con <- NULL
      }
      pf <- pe_paths(state$data_dir)$progress_file
      dir.create(dirname(pf), recursive = TRUE, showWarnings = FALSE)
      unlink(pf)
      load_task$invoke(state$data_dir, .app_pkg_root(), pf)
    })

    shiny::observeEvent(load_task$status(), {
      if (load_task$status() != "success") return()
      res <- load_task$result()
      if (isTRUE(res$locked)) {
        return(load_msg("This data folder is open in another PatientExploring window. Close that window, then load again."))
      }
      r <- phi_handle_error(.load_finish(state, res), "load", .app_log(state))
      if (!r$ok) load_msg(r$message)
    })

    # Read the progress file every 0.5 s only while a load runs: a poll that
    # never stops keeps the app from ever settling (the end-to-end test's
    # wait for idle timed out on CI, M5).
    progress <- shiny::reactiveVal(NULL)
    shiny::observe({
      if (!identical(load_task$status(), "running")) return()
      shiny::invalidateLater(500, session)
      d <- shiny::isolate(state$data_dir)
      f <- if (is.null(d)) "" else file.path(d, ".patientexploring", "logs", "progress.json")
      pr <- if (file.exists(f)) tryCatch(jsonlite::read_json(f), error = function(e) NULL)
      if (!identical(pr, shiny::isolate(progress()))) progress(pr)
    })

    output$progress <- shiny::renderUI({
      st <- load_task$status()
      if (st == "initial") return(NULL)
      if (st == "error") {
        return(shiny::div(class = "text-danger mt-2", help_text("load.failed")))
      }
      pr <- progress()
      pct <- if (st == "success") 100 else if (is.null(pr)) 0 else round(100 * pr$done / max(1, pr$total))
      label <- if (st == "success") "Done" else if (is.null(pr)) "Starting..." else paste("Loading", pr$label)
      shiny::div(class = "mt-2",
        shiny::div(class = "progress", role = "progressbar",
          shiny::div(class = "progress-bar", style = sprintf("width: %d%%", pct), sprintf("%d%%", pct))),
        shiny::p(class = "small", label))
    })

    output$summary <- shiny::renderUI({
      s <- state$summary
      if (is.null(s)) return(NULL)
      fmt <- function(x) format(x, big.mark = ",", scientific = FALSE)
      row <- function(k, v) shiny::tagList(shiny::tags$dt(class = "col-sm-5", k), shiny::tags$dd(class = "col-sm-7", v))
      bslib::card(class = "mt-3",
        bslib::card_header("Data loaded"),
        shiny::tags$dl(class = "row mb-0",
          row("Patients (Fresno)", shiny::span(id = "n_patients", fmt(s$patients))),
          row("Inpatient admissions", fmt(s$admissions)),
          row("Admissions in the study window", fmt(s$admissions_in_window)),
          row("Encounter dates (shifted)", paste(s$date_min, "to", s$date_max)),
          row("Non-Fresno rows left out", fmt(s$dropped_non_fresno)),
          row("Rows in more than one file (counted once)", fmt(s$duplicate_rows %||% 0)),
          row("Values that couldn't be read", fmt(s$load_issues)),
          row("Load time", sprintf("%.1f s (%s)", s$load_seconds, if (isTRUE(s$rebuilt)) "built" else "reused"))),
        if (isTRUE(s$capped_files > 0)) shiny::div(class = "alert alert-warning mt-2 mb-0", role = "alert",
          sprintf(help_text("load.capped"), fmt(s$capped_files), fmt(PE_EXPORT_ROW_CAP))),
        shiny::p(class = "small mt-2 mb-0 px-3 pb-2", help_text("pico.download")))
    })

    shiny::observeEvent(input$open_study, {
      f <- shinyFiles::parseFilePaths(roots, input$open_study)
      if (!nrow(f)) return()
      r <- app_open_study(f$datapath[1])
      if (r$ok) {
        state$study <- r$study
        state$results <- NULL
        state$notes <- r$notes
        state$study_rev <- state$study_rev + 1L
        study_msg(sprintf("Opened \u201c%s\u201d.", basename(f$datapath[1])))
      } else {
        study_msg(r$message)
      }
    })
    shiny::observeEvent(input$save_study, {
      f <- shinyFiles::parseSavePath(roots, input$save_study)
      if (!nrow(f)) return()
      path <- f$datapath[1]
      if (!grepl("[.]json$", path)) path <- paste0(path, ".json")
      r <- phi_handle_error(study_write(state$study, path), "save_study", .app_log(state))
      study_msg(if (r$ok) sprintf("Saved \u201c%s\u201d.", basename(path)) else r$message)
    })
    output$study_msg <- shiny::renderUI({
      if (is.null(study_msg())) return(NULL)
      shiny::p(class = "small mt-2", study_msg())
    })
  })
}
