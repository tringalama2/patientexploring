# Screen 1: question type (design spec 6). Pathway A asks how a
# characteristic relates to an outcome; pathway B (M5) emulates a trial of a
# treatment decision. Switching reconciles the later screens (app_reconcile).

mod_question_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::textInput(ns("title"), "Study title", placeholder = "e.g. Pulmonary embolism admissions and mortality, 2020 to 2025", width = "100%"),
    shiny::p(class = "small text-muted", help_text("question.title")),
    shiny::radioButtons(ns("pathway"), "What kind of question is it?",
      choiceNames = list(
        shiny::HTML("<b>How does a characteristic relate to an outcome?</b> For example: is cirrhosis associated with death in sepsis, or how did PE mortality change by year?"),
        shiny::HTML("<b>Does choosing treatment X over no treatment change outcomes?</b> For example: steroids vs. no steroids in pneumonia admissions (target trial emulation).")
      ),
      choiceValues = list("association", "tte"), selected = "association", width = "100%"),
    shiny::div(class = "alert alert-light mt-3 small", help_text("question.helper"))
  )
}

mod_question_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    shiny::observeEvent(input$title, {
      if (identical(trimws(input$title), state$study$title %||% "")) return()
      s <- state$study
      s$title <- trimws(input$title)
      state$study <- s
    })
    shiny::observeEvent(input$pathway, {
      p <- input$pathway
      if (identical(p, state$study$pathway)) return()
      .app_edit(state, function(s) { s$pathway <- p; s }, lib)
    })
    shiny::observeEvent(state$study_rev, {
      shiny::updateTextInput(session, "title", value = state$study$title %||% "")
      shiny::updateRadioButtons(session, "pathway", selected = state$study$pathway %||% "association")
    }, ignoreInit = TRUE)
  })
}
