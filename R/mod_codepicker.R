# Make a custom ICD-10-CM list (plan M4 task 3). Used on the eligibility screen
# for the index condition and for exclusions. Picking a category row adds it
# with all its subcodes ("prefix"); picking a billable code adds just that code.

# The search, tick and list part, shared with the builder (plan M8). Runs
# inside the caller's module, so both keep the same input names.
.codelist_ui <- function(ns) {
  shiny::tagList(
    shiny::p(class = "small", help_text("picker.search")),
    shiny::textInput(ns("q"), NULL, placeholder = "Type a code (I26) or words (pulmonary embolism)", width = "100%"),
    shiny::uiOutput(ns("hits")),
    shiny::actionButton(ns("add"), "Add the ticked codes", class = "btn-sm"),
    shiny::hr(),
    shiny::uiOutput(ns("current"))
  )
}

mod_codepicker_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    .codelist_ui(ns),
    shiny::textInput(ns("title"), "Name of your list", placeholder = "e.g. Pulmonary embolism, my definition"),
    shiny::actionButton(ns("save"), "Use this list", class = "btn-primary btn-sm", title = help_text("picker.save")),
    shiny::uiOutput(ns("msg"))
  )
}

.picker_label <- function(code, billable, description) {
  paste0(icd_dot(code), "  ", description, ifelse(billable == "1", "", "  (and all its subcodes)"))
}

.codelist_server <- function(input, output, session) {
  picked <- shiny::reactiveVal(data.frame(code = character(0), match = character(0), label = character(0)))
  q <- shiny::debounce(shiny::reactive(input$q), 300)
  hits <- shiny::reactive(icd_search(q()))
  output$hits <- shiny::renderUI({
    h <- hits()
    if (!nzchar(trimws(q() %||% ""))) return(NULL)
    if (!nrow(h)) return(shiny::p(class = "text-muted small", "No ICD-10-CM codes match."))
    shiny::checkboxGroupInput(session$ns("tick"), sprintf("Matches (first %d)", nrow(h)),
      choiceNames = .picker_label(h$code, h$billable, h$description), choiceValues = h$code, width = "100%")
  })
  shiny::observeEvent(input$add, {
    h <- hits()
    h <- h[h$code %in% input$tick, ]
    if (!nrow(h)) return()
    new <- data.frame(code = h$code, match = ifelse(h$billable == "1", "exact", "prefix"),
      label = .picker_label(h$code, h$billable, h$description))
    cur <- picked()
    picked(rbind(cur, new[!new$code %in% cur$code, ]))
    shiny::updateCheckboxGroupInput(session, "tick", selected = character(0))
  })
  output$current <- shiny::renderUI({
    p <- picked()
    if (!nrow(p)) return(shiny::p(class = "text-muted small", "Your list is empty."))
    shiny::tagList(
      shiny::checkboxGroupInput(session$ns("drop"), sprintf("Your list (%d)", nrow(p)),
        choiceNames = p$label, choiceValues = p$code, width = "100%"),
      shiny::actionButton(session$ns("remove"), "Remove the ticked codes", class = "btn-sm btn-outline-secondary")
    )
  })
  shiny::observeEvent(input$remove, picked(picked()[!picked()$code %in% input$drop, ]))
  list(picked = picked, hits = hits)
}

mod_codepicker_server <- function(id, state, target = c("index", "exclusion")) {
  target <- match.arg(target)
  shiny::moduleServer(id, function(input, output, session) {
    cl <- .codelist_server(input, output, session)
    picked <- cl$picked
    hits <- cl$hits
    msg <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$save, {
      p <- picked()
      title <- trimws(input$title %||% "")
      if (!nrow(p)) return(msg("Add at least one code first."))
      if (!nzchar(title)) return(msg("Give your list a name; it appears in the methods."))
      # Through .app_edit so old results are cleared and the study reconciled
      # (review finding 2).
      .app_edit(state, function(s) {
        s <- study_add_custom_codeset(s, title, p[, c("code", "match")])
        new_id <- attr(s, "new_id")
        attr(s, "new_id") <- NULL
        if (target == "index") {
          s$eligibility$index_codeset <- new_id
        } else {
          s$eligibility$exclusions <- c(s$eligibility$exclusions %||% list(), list(new_id))
        }
        s
      }, lib_load())
      picked(picked()[0, ])
      shiny::updateTextInput(session, "title", value = "")
      msg(sprintf("Using \u201c%s\u201d (%d codes).", title, nrow(p)))
    })
    output$msg <- shiny::renderUI(if (!is.null(msg())) shiny::p(class = "small mt-2", msg()))
  })
}
