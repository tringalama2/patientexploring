# Screen 5: outcome (design spec 6, Fourati component 5). Outcomes come after
# time zero; the follow-up rule is shown for the one chosen.

#' Outcomes offered on screen 5: pathway B reports risks, so yes/no only
#' @keywords internal
outcome_choices <- function(lib, study) {
  ch <- lib_choices(lib, "outcome")
  if (identical(study$pathway, "tte")) {
    sets <- c(study$strategies$treat, study$strategies$control)
    ch <- ch[vapply(ch$id, function(v) identical(lib[[v]]$kind, "binary") && !isTRUE(lib[[v]]$params$codeset %in% sets), TRUE), ]
    if (.is_duration(study)) ch <- ch[vapply(ch$id, function(v) .has_event_date(lib[[v]]), TRUE), ]
  }
  ch
}

mod_outcome_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::p(help_text("outcome.what")),
    shiny::uiOutput(ns("choices")),
    shiny::uiOutput(ns("about")),
    shiny::conditionalPanel("output.duration != 'yes'", ns = ns,
      .builder_panel(ns, "build", "outcome", "Build your own outcome from diagnoses, medications, labs or readmissions"))
  )
}

mod_outcome_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    mod_builder_server("build", state, "outcome")
    output$duration <- shiny::renderText(if (.is_duration(state$study)) "yes" else "no")
    shiny::outputOptions(output, "duration", suspendWhenHidden = FALSE)
    # Redrawn only when the list changes, not on every edit of the study.
    menu <- shiny::reactiveVal(NULL)
    shiny::observe({
      s <- state$study
      ch <- outcome_choices(lib_for_study(s[c("custom_variables", "custom_codesets")], lib), list(pathway = s$pathway, strategies = if (.is_duration(s)) list(duration = TRUE)))
      if (!identical(ch, shiny::isolate(menu()))) menu(ch)
    })
    output$choices <- shiny::renderUI({
      shiny::req(menu())
      ch <- menu()
      note <- if (shiny::isolate(.is_duration(state$study))) shiny::p(class = "small text-muted", help_text("duration.outcome"))
      shiny::tagList(note, shiny::radioButtons(session$ns("outcome"), "Outcome", choiceNames = ch$label, choiceValues = ch$id,
        selected = shiny::isolate(state$study$outcome$variable) %||% character(0), width = "100%"))
    })
    shiny::observeEvent(state$study_rev, shiny::updateRadioButtons(session, "outcome", selected = state$study$outcome$variable %||% character(0)), ignoreInit = TRUE)
    shiny::observeEvent(input$outcome, {
      v <- input$outcome
      .app_edit(state, function(s) { s$outcome["variable"] <- list(v); s }, lib)
    })
    output$about <- shiny::renderUI(.about_var(lib_for_study(state$study, lib)[[state$study$outcome$variable %||% ""]], state$study))
  })
}
