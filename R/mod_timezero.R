# Screen 3: time zero (design spec 6, Fourati component 4). Fixed in pathway
# A to the admission date of the qualifying admission; the screen explains it
# and shows the timeline.

mod_timezero_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::p(help_text("timezero.fixed")),
    shiny::plotOutput(ns("timeline"), height = "260px"),
    shiny::p(class = "small text-muted", help_text("timezero.why"))
  )
}

mod_timezero_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    output$timeline <- shiny::renderPlot(timeline_plot(state$study, lib))
  })
}
