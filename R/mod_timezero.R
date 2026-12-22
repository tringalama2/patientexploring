# Screen 3: time zero (design spec 6, Fourati component 4). Pathway A: fixed
# to the admission date of the qualifying admission. Pathway B: the admission
# date, or the discharge date (plan M7: a treatment chosen during the stay,
# such as iron before discharge). The screen explains it and shows the
# timeline.

mod_timezero_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("choice")),
    shiny::plotOutput(ns("timeline"), height = "260px"),
    shiny::p(class = "small text-muted", help_text("timezero.why"))
  )
}

mod_timezero_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    duration <- shiny::reactive(.is_duration(state$study))
    output$choice <- shiny::renderUI({
      state$study_rev
      if (duration()) return(shiny::tagList(shiny::p(help_text("timezero.duration")),
        shiny::p(class = "small text-muted fst-italic", help_text("limits.washout"))))
      s <- shiny::isolate(state$study)
      if (!identical(s$pathway, "tte")) return(shiny::p(help_text("timezero.fixed")))
      shiny::tagList(
        shiny::radioButtons(session$ns("anchor"), "Time zero",
          choices = c("Admission date" = "admission_date", "Discharge date" = "discharge_date"),
          selected = s$time_zero$anchor %||% "admission_date"),
        shiny::p(class = "small text-muted", help_text("timezero.choice")),
        shiny::p(class = "small text-muted fst-italic", help_text("limits.washout")),
        shiny::p(class = "small text-muted fst-italic", help_text("limits.discharge")))
    })
    shiny::observeEvent(input$anchor, {
      a <- input$anchor
      if (duration() || identical(a, state$study$time_zero$anchor %||% "admission_date")) return()
      .app_edit(state, function(s) { s$time_zero$anchor <- a; s }, lib)
    })
    output$timeline <- shiny::renderPlot(timeline_plot(state$study, lib))
  })
}
