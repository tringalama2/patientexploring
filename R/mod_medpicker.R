# Pick medications by class or drug from the loaded download (plan M8 task 5).
# Like the diagnosis picker, it is the shared part of a module: the caller
# passes its own namespace and session.

.medlist_ui <- function(ns) {
  shiny::tagList(
    shiny::p(class = "small", help_text("medpicker.search")),
    shiny::textInput(ns("mq"), NULL, placeholder = "Type a drug (metoprolol) or a class (beta blocker)", width = "100%"),
    shiny::uiOutput(ns("mbrowse_ui")),
    shiny::uiOutput(ns("mhits")),
    shiny::actionButton(ns("madd"), "Include the ticked", class = "btn-sm"),
    shiny::actionButton(ns("mexcl"), "Leave out the ticked", class = "btn-sm btn-outline-secondary", title = help_text("medpicker.exclude")),
    shiny::div(class = "d-flex gap-2 align-items-end mt-2",
      shiny::textInput(ns("mtyped"), "Drug not listed? Type how its name starts", placeholder = "e.g. tolvaptan", width = "320px"),
      shiny::div(class = "mb-3", shiny::actionButton(ns("maddtyped"), "Include it", class = "btn-sm"),
        shiny::actionButton(ns("mexcltyped"), "Leave it out", class = "btn-sm btn-outline-secondary"))),
    shiny::hr(),
    shiny::uiOutput(ns("mcurrent")),
    shiny::uiOutput(ns("mroutes_ui"))
  )
}

.empty_medrows <- function() data.frame(field = character(0), value = character(0), match = character(0), include = logical(0))

.medrow_label <- function(d) {
  lab <- c(therapeutic_class = "Therapeutic class", pharm_class = "Class", pharm_subclass = "Subclass", drug = "Drug")
  sprintf("%s%s: %s", ifelse(d$include, "", "Leave out \u2013 "),
    ifelse(d$match == "prefix", "Drugs starting with", lab[d$field]), tolower(d$value))
}

.medlist_server <- function(input, output, session, state) {
  picked <- shiny::reactiveVal(.empty_medrows())
  routes_wanted <- shiny::reactiveVal(character(0))
  # Read once per loaded download, when a picker first needs it.
  catalog <- shiny::reactive({
    con <- state$con
    if (is.null(con)) return(.empty_catalog())
    r <- phi_handle_error(med_catalog(con), "medication list", .app_log(state))
    if (r$ok) r$value else .empty_catalog()
  })
  routes <- shiny::reactive({
    con <- state$con
    if (is.null(con)) return(character(0))
    r <- phi_handle_error(med_routes(con), "medication routes", .app_log(state))
    if (r$ok) r$value else character(0)
  })
  mq <- shiny::debounce(shiny::reactive(input$mq), 300)
  hits <- shiny::reactive({
    k <- catalog()
    if (nzchar(trimws(mq() %||% ""))) return(med_search(k, mq()))
    b <- input$mbrowse %||% ""
    if (!nzchar(b)) return(med_search(k, ""))
    x <- k[k$therapeutic_class == b, ]
    out <- med_search(x, b, max = 1L)
    cls <- sort(unique(x$pharm_class))
    rbind(out, do.call(rbind, lapply(cls, function(cl) {
      y <- x[x$pharm_class == cl, ]
      d <- sort(unique(stats::na.omit(y$drug)))
      rbind(data.frame(field = "pharm_class", value = cl, label = sprintf("Class: %s", tolower(cl))),
        if (length(d)) data.frame(field = "drug", value = d, label = sprintf("Drug: %s", tolower(d))))
    }))) |> (\(z) z[!duplicated(z[c("field", "value")]), ])()
  })
  output$mbrowse_ui <- shiny::renderUI({
    k <- catalog()
    if (!nrow(k)) return(shiny::div(class = "alert alert-warning small", help_text("medpicker.none")))
    tc <- sort(unique(k$therapeutic_class))
    shiny::selectInput(session$ns("mbrowse"), "Or browse a therapeutic class", width = "100%",
      choices = c("Choose a class" = "", stats::setNames(tc, tolower(tc))))
  })
  key <- function(d) paste(d$field, d$value, sep = "|")
  output$mhits <- shiny::renderUI({
    h <- hits()
    if (!nrow(h)) return(if (nzchar(trimws(mq() %||% ""))) shiny::p(class = "text-muted small", help_text("medpicker.no_match")))
    shiny::div(style = "max-height: 320px; overflow-y: auto;",
      shiny::checkboxGroupInput(session$ns("mtick"), NULL, choiceNames = h$label, choiceValues = key(h), width = "100%"))
  })
  add <- function(new) {
    cur <- picked()
    cur <- cur[!key(cur) %in% key(new), ] # the latest choice for a class or drug wins
    out <- rbind(cur, new)
    rownames(out) <- NULL
    picked(out)
  }
  tick <- function(include) {
    h <- hits()
    h <- h[key(h) %in% input$mtick, ]
    if (!nrow(h)) return()
    add(data.frame(field = h$field, value = h$value, match = "exact", include = include))
    shiny::updateCheckboxGroupInput(session, "mtick", selected = character(0))
  }
  shiny::observeEvent(input$madd, tick(TRUE))
  shiny::observeEvent(input$mexcl, tick(FALSE))
  typed <- function(include) {
    v <- toupper(trimws(input$mtyped %||% ""))
    if (nchar(v) < 3L) return()
    add(data.frame(field = "drug", value = v, match = "prefix", include = include))
    shiny::updateTextInput(session, "mtyped", value = "")
  }
  shiny::observeEvent(input$maddtyped, typed(TRUE))
  shiny::observeEvent(input$mexcltyped, typed(FALSE))
  output$mcurrent <- shiny::renderUI({
    p <- picked()
    if (!nrow(p)) return(shiny::p(class = "text-muted small", "Nothing chosen yet."))
    shiny::tagList(
      shiny::checkboxGroupInput(session$ns("mdrop"), sprintf("Your list (%d)", nrow(p)),
        choiceNames = .medrow_label(p), choiceValues = key(p), width = "100%"),
      shiny::actionButton(session$ns("mremove"), "Remove the ticked", class = "btn-sm btn-outline-secondary"))
  })
  shiny::observeEvent(input$mremove, picked(picked()[!key(picked()) %in% input$mdrop, ]))
  output$mroutes_ui <- shiny::renderUI({
    r <- union(routes(), routes_wanted())
    if (!length(r)) return(NULL)
    shiny::tagList(
      shiny::checkboxGroupInput(session$ns("mroutes"), "Only these routes (none ticked: any route)",
        choiceNames = tolower(r), choiceValues = r, selected = routes_wanted(), inline = TRUE, width = "100%"),
      shiny::p(class = "small text-muted", help_text("medpicker.routes")))
  })
  rows <- shiny::reactive({
    p <- picked()
    rt <- input$mroutes
    if (nrow(p) && length(rt)) p <- rbind(p, data.frame(field = "route", value = rt, match = "exact", include = TRUE))
    p
  })
  # Fill the picker from a saved set (NULL clears it).
  load <- function(df = NULL) {
    if (is.null(df)) df <- .empty_medrows()
    rt <- df$value[df$field == "route"]
    picked(df[df$field != "route", c("field", "value", "match", "include")])
    routes_wanted(rt)
    shiny::updateCheckboxGroupInput(session, "mroutes", selected = rt)
  }
  list(rows = rows, picked = picked, hits = hits, load = load)
}
