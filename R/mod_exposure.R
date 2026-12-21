# Screen 4: exposure (design spec 6, Fourati component 2). Pathway A: a
# characteristic known at admission.

.grouped_choices <- function(x) {
  out <- list()
  for (g in unique(x$group)) {
    y <- x[x$group == g, ]
    out[[g]] <- stats::setNames(y$id, y$label)
  }
  out
}

# Apply a change to the study, reconcile the screens, clear stale results.
.app_edit <- function(state, f, lib) {
  s <- state$study
  s2 <- f(s)
  if (identical(s2, s)) return(invisible(FALSE))
  r <- study_reconcile(s2, lib)
  state$study <- r$study
  state$results <- NULL
  state$notes <- r$notes
  invisible(TRUE)
}

.about_var <- function(v) {
  if (is.null(v)) return(NULL)
  h <- timing_horizon(v)
  disch <- identical(v$anchor %||% "t0", "discharge")
  timing <- if ("outcome" %in% v$roles) {
    if (h == 0) "Measured during the index stay, from admission to discharge." else if (disch)
      sprintf("Counted from discharge: the outcome is looked for in the %d days after discharge, and an admission is kept only if those %d days after discharge fall inside the data.", h, h) else
      sprintf("Counted from admission (time zero): the outcome is looked for in the %d days after admission, and an admission is kept only if those days fall inside the data.", h)
  }
  shiny::div(class = "alert alert-light small",
    shiny::strong(v$label), shiny::br(),
    if (!is.null(timing)) shiny::tagList(timing, shiny::br()),
    if (!is.null(v$caveat)) shiny::em(v$caveat))
}

mod_exposure_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::p(help_text("exposure.what")),
    shiny::selectInput(ns("exposure"), "Exposure", choices = c("Choose an exposure" = ""), width = "100%"),
    shiny::uiOutput(ns("about"))
  )
}

mod_exposure_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    ch <- lib_choices(lib, "exposure_a")
    shiny::observe({
      shiny::updateSelectInput(session, "exposure", choices = c(list("Choose an exposure" = ""), .grouped_choices(ch)),
        selected = shiny::isolate(state$study$exposure$variable) %||% "")
    })
    shiny::observeEvent(state$study_rev, shiny::updateSelectInput(session, "exposure", selected = state$study$exposure$variable %||% ""), ignoreInit = TRUE)
    shiny::observeEvent(input$exposure, {
      v <- input$exposure
      .app_edit(state, function(s) { s$exposure["variable"] <- list(if (nzchar(v)) v else NULL); s }, lib)
    })
    output$about <- shiny::renderUI(.about_var(lib[[state$study$exposure$variable %||% ""]]))
  })
}
