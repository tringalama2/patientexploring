# Screen 5: outcome (design spec 6, Fourati component 5). Outcomes come after
# time zero; the follow-up rule is shown for the one chosen.

#' Outcomes offered on screen 5: pathway B reports risks, so yes/no only
#' @keywords internal
outcome_choices <- function(lib, study) {
  ch <- lib_choices(lib, "outcome")
  if (identical(study$pathway, "tte")) {
    treat <- study$strategies$treat %||% ""
    ch <- ch[vapply(ch$id, function(v) identical(lib[[v]]$kind, "binary") && !identical(lib[[v]]$params$codeset, treat), TRUE), ]
  }
  ch
}

mod_outcome_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::p(help_text("outcome.what")),
    shiny::uiOutput(ns("choices")),
    shiny::uiOutput(ns("about"))
  )
}

mod_outcome_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    output$choices <- shiny::renderUI({
      ch <- outcome_choices(lib, list(pathway = state$study$pathway))
      shiny::radioButtons(session$ns("outcome"), "Outcome", choiceNames = ch$label, choiceValues = ch$id,
        selected = shiny::isolate(state$study$outcome$variable) %||% character(0), width = "100%")
    })
    shiny::observeEvent(state$study_rev, shiny::updateRadioButtons(session, "outcome", selected = state$study$outcome$variable %||% character(0)), ignoreInit = TRUE)
    shiny::observeEvent(input$outcome, {
      v <- input$outcome
      .app_edit(state, function(s) { s$outcome["variable"] <- list(v); s }, lib)
    })
    output$about <- shiny::renderUI(.about_var(lib[[state$study$outcome$variable %||% ""]]))
  })
}
