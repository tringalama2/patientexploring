# The app: a wizard over one study (design spec 6, dev spec 10). Each screen
# is a module in R/mod_*.R that edits the shared state through engine
# functions only. Screens whose module isn't written yet show a placeholder.

.app_options <- function() list(shiny.host = "127.0.0.1", shiny.sanitize.errors = TRUE)

#' The wizard's screens (design spec 6)
#' @return a tibble: `id`, `number`, `title`, `tte_component` (Fourati
#'   protocol component, NA for screens outside the protocol)
#' @keywords internal
app_steps <- function() {
  tibble::tibble(
    id = c("load", "question", "eligibility", "timezero", "exposure", "outcome", "covariates", "analysis", "results"),
    number = 0:8,
    title = c("Load data", "Question type", "Who is in the study", "Time zero", "Exposure or intervention",
      "Outcome", "Covariates", "Check and run", "Results"),
    tte_component = c(NA, NA, "1", "4", "2", "5", "3", "6, 7", NA)
  )
}

#' Is a screen open yet?
#' @param step screen id from [app_steps()]
#' @param study the `pe_study` being edited
#' @param st a list: `loaded` (data folder loaded), `has_results`
#' @return TRUE, or the reason it is locked, in plain words
#' @keywords internal
app_step_ready <- function(step, study, st) {
  if (step == "load") return(TRUE)
  if (!isTRUE(st$loaded)) return("Load a data folder first (step 0).")
  if (step %in% c("question", "eligibility")) return(TRUE)
  if (is.null(study$eligibility$index_codeset)) return("Choose the qualifying diagnosis first (step 2).")
  if (step %in% c("timezero", "exposure")) return(TRUE)
  if (identical(study$pathway, "tte")) {
    if (is.null(study$strategies$treat)) return("Choose the treatment first (step 4).")
  } else if (is.null(study$exposure$variable)) {
    return("Choose the exposure first (step 4).")
  }
  if (step == "outcome") return(TRUE)
  if (is.null(study$outcome$variable)) return("Choose the outcome first (step 5).")
  if (step %in% c("covariates", "analysis")) return(TRUE)
  if (!isTRUE(st$has_results)) return("Run the analysis first (step 7).")
  TRUE
}

#' Help text for an input
#' @param id entry in `inst/text/help.yaml`
#' @keywords internal
help_text <- function(id) {
  h <- .help_cache()
  if (is.null(h[[id]])) stop("no help text for '", id, "'", call. = FALSE)
  h[[id]]
}
.help_env <- new.env(parent = emptyenv())
.help_cache <- function() {
  if (is.null(.help_env$h)) .help_env$h <- yaml::read_yaml(.lib_file("text", "help.yaml"))
  .help_env$h
}

.step_ui <- function(id) {
  f <- paste0("mod_", id, "_ui")
  if (exists(f, mode = "function")) return(get(f, mode = "function")(paste0("step_", id)))
  shiny::p(class = "text-muted", "This screen is still being built.")
}
.step_server <- function(id, state) {
  f <- paste0("mod_", id, "_server")
  if (exists(f, mode = "function")) get(f, mode = "function")(paste0("step_", id), state)
}

#' The app's user interface
#' @keywords internal
app_ui <- function() {
  steps <- app_steps()
  panels <- lapply(seq_len(nrow(steps)), function(i) {
    bslib::nav_panel_hidden(value = steps$id[i],
      shiny::h3(sprintf("%d. %s", steps$number[i], steps$title[i])),
      .step_ui(steps$id[i]))
  })
  bslib::page_sidebar(
    title = shiny::div(class = "d-flex w-100 align-items-center",
      shiny::span(help_text("app.title")),
      shiny::div(class = "ms-auto", shiny::uiOutput("count_badge", inline = TRUE))),
    theme = bslib::bs_theme(version = 5),
    sidebar = bslib::sidebar(width = 260, open = "always", shiny::uiOutput("step_list")),
    shiny::uiOutput("notes"),
    do.call(bslib::navset_hidden, c(list(id = "wizard"), panels)),
    shiny::div(class = "d-flex gap-2 mt-3",
      shiny::actionButton("back", "Back", title = help_text("app.back")),
      shiny::actionButton("next_step", "Next", class = "btn-primary", title = help_text("app.next")))
  )
}

.app_log <- function(state) {
  d <- shiny::isolate(state$data_dir)
  if (is.null(d) || !dir.exists(d)) return(NULL)
  file.path(pe_paths(d)$logs, "app.log")
}

# Use the package source when the app runs from the repo (development), the
# installed package otherwise (packaged app). Workers need to know which.
.app_pkg_root <- function() {
  if (requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("patientexploring")) {
    return(pkgload::pkg_path(system.file(package = "patientexploring")))
  }
  ""
}

# The packaged app's launcher adds its bundled library with an in-process
# .libPaths() call, which a mirai worker (a new Rscript) does not inherit, and
# a worker started inside the repo would run the repo's .Rprofile (renv) and
# lose the library paths. Exporting the paths and pointing the user startup
# files at a file that doesn't exist gives the worker exactly the app's
# library paths (spike PRs 3 and 5).
.app_share_libpaths <- function() {
  lp <- paste(.libPaths(), collapse = .Platform$path.sep)
  no_file <- file.path(tempdir(), "no-startup-file")
  Sys.setenv(R_LIBS = lp, R_LIBS_USER = lp, R_LIBS_SITE = lp, R_PROFILE_USER = no_file, R_ENVIRON_USER = no_file)
  invisible(lp)
}

#' The app's shared state
#' @keywords internal
app_state <- function(data_dir = NULL) {
  shiny::reactiveValues(
    data_dir = data_dir, summary = NULL, con = NULL, study = app_new_study(), count = NULL,
    results = NULL, notes = character(0), step = "load", study_rev = 0L
  )
}

#' The app's server
#' @keywords internal
app_server <- function(data_dir = NULL) {
  function(input, output, session) {
    state <- app_state(data_dir)
    # Read the ICD-10-CM titles once the first screen is drawn, so the first
    # code search doesn't wait for them (review finding 5).
    session$onFlushed(function() .icd_table(), once = TRUE)
    steps <- app_steps()
    for (id in steps$id) .step_server(id, state)
    ready <- shiny::reactive({
      st <- list(loaded = !is.null(state$summary), has_results = !is.null(state$results))
      vapply(steps$id, function(s) isTRUE(app_step_ready(s, state$study, st)), TRUE)
    })
    go <- function(to) {
      if (!ready()[[to]]) return(invisible(FALSE))
      state$step <- to
      bslib::nav_select("wizard", to)
      invisible(TRUE)
    }
    shiny::observeEvent(input$next_step, {
      i <- match(state$step, steps$id)
      if (i < nrow(steps)) go(steps$id[i + 1L])
    })
    shiny::observeEvent(input$back, {
      i <- match(state$step, steps$id)
      if (i > 1L) go(steps$id[i - 1L])
    })
    lapply(steps$id, function(id) shiny::observeEvent(input[[paste0("goto_", id)]], go(id), ignoreInit = TRUE))
    output$step_list <- shiny::renderUI({
      r <- ready()
      shiny::tags$ol(class = "list-unstyled", lapply(seq_len(nrow(steps)), function(i) {
        id <- steps$id[i]
        label <- sprintf("%d. %s", steps$number[i], steps$title[i])
        cls <- if (id == state$step) "fw-bold" else if (r[[id]]) "" else "text-muted"
        shiny::tags$li(class = paste("mb-2", cls),
          if (r[[id]] && id != state$step) {
            shiny::actionLink(paste0("goto_", id), label)
          } else {
            shiny::span(label, title = if (!r[[id]]) help_text("app.locked") else NULL)
          })
      }))
    })
    output$count_badge <- shiny::renderUI({
      n <- state$count
      if (is.null(n)) return(NULL)
      shiny::span(class = "badge text-bg-primary fs-6", id = "live_count",
        sprintf("%s admissions (%s patients)", format(n[["units"]], big.mark = ","), format(n[["patients"]], big.mark = ",")))
    })
    output$notes <- shiny::renderUI({
      if (!length(state$notes)) return(NULL)
      shiny::div(class = "alert alert-info", lapply(state$notes, shiny::p))
    })
  }
}

#' The PatientExploring app as a Shiny app object
#'
#' Used by `inst/app/app.R` (the packaged desktop app and the end-to-end
#' test). Starts the background worker the load runs in, and stops it with
#' the app.
#' @param data_dir optional data folder to preselect
#' @export
pe_app_object <- function(data_dir = NULL) {
  options(.app_options())
  if (!is.null(data_dir) && !nzchar(data_dir)) data_dir <- NULL
  if (!mirai::daemons_set()) {
    .app_share_libpaths()
    mirai::daemons(1)
    shiny::onStop(function() mirai::daemons(0))
  }
  shiny::shinyApp(app_ui(), app_server(data_dir))
}

#' Open the PatientExploring app
#' @param data_dir optional data folder to preselect
#' @param launch.browser passed to [shiny::runApp()]
#' @export
pe_app <- function(data_dir = NULL, launch.browser = TRUE) {
  shiny::runApp(pe_app_object(data_dir), host = "127.0.0.1", launch.browser = launch.browser)
}
