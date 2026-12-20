# Screen 1: question type (design spec 6). Pathway B arrives in the next
# version, so it shows but can't be chosen.

mod_question_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::textInput(ns("title"), "Study title", placeholder = "e.g. Pulmonary embolism admissions and mortality, 2020 to 2025", width = "100%"),
    shiny::p(class = "small text-muted", help_text("question.title")),
    shiny::radioButtons(ns("pathway"), "What kind of question is it?",
      choiceNames = list(shiny::HTML("<b>How does a characteristic relate to an outcome?</b> For example: is cirrhosis associated with death in sepsis, or how did PE mortality change by year?")),
      choiceValues = list("association"), selected = "association", width = "100%"),
    shiny::div(class = "border rounded p-2 text-muted", style = "opacity: 0.6;",
      shiny::HTML("<b>Does choosing treatment X over Y change outcomes?</b> (target trial emulation) <span class='badge text-bg-secondary'>Coming in the next version</span>")),
    shiny::div(class = "alert alert-light mt-3 small", help_text("question.helper"))
  )
}

mod_question_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$title, {
      if (identical(trimws(input$title), state$study$title %||% "")) return()
      s <- state$study
      s$title <- trimws(input$title)
      state$study <- s
    })
    shiny::observeEvent(input$pathway, {
      if (!identical(input$pathway, "association")) shiny::updateRadioButtons(session, "pathway", selected = "association")
    })
    shiny::observeEvent(state$study_rev, shiny::updateTextInput(session, "title", value = state$study$title %||% ""), ignoreInit = TRUE)
  })
}
