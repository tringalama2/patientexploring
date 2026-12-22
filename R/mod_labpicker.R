# Pick a lab, its unit and the rule its result must meet (plan M8 part 2).
# Like the other pickers it is the shared part of a module: the caller passes
# its own namespace and session.

# The labs and their unit: the "what" of a lab definition.
.lablist_ui <- function(ns) {
  shiny::tagList(
    shiny::p(class = "small", help_text("labpicker.search")),
    shiny::textInput(ns("lq"), NULL, placeholder = "Type a lab (ferritin) or a LOINC code (2276-4)", width = "100%"),
    shiny::uiOutput(ns("lbrowse_ui")),
    shiny::uiOutput(ns("lhits")),
    shiny::actionButton(ns("ladd"), "Add the ticked", class = "btn-sm"),
    shiny::hr(),
    shiny::uiOutput(ns("lcurrent")),
    shiny::uiOutput(ns("lunit_ui"))
  )
}

# What the result must be: the "rule".
.labrule_ui <- function(ns, outcome = FALSE) {
  num <- function(id, label) shiny::numericInput(ns(id), label, NA, width = "160px")
  shiny::tagList(
    if (outcome) shiny::tagList(
      shiny::selectInput(ns("lstat"), "Which result", choices = PE_LAB_STATS, width = "240px"),
      shiny::radioButtons(ns("ltype"), "Compare it with", inline = TRUE,
        choices = c("A cut-off" = "cutoff", "The patient's own baseline" = "change")),
      shiny::p(class = "small text-muted", help_text("labpicker.baseline"))
    ),
    shiny::conditionalPanel(if (outcome) "input.ltype != 'change'" else "true", ns = ns,
      shiny::div(class = "d-flex gap-3",
        shiny::selectInput(ns("lop"), "The result is", choices = PE_LAB_CUTOFFS, width = "160px"),
        num("lval", "Number"),
        shiny::conditionalPanel("input.lop == 'between'", ns = ns, num("lval2", "and (included)")))),
    if (outcome) shiny::conditionalPanel("input.ltype == 'change'", ns = ns,
      shiny::div(class = "d-flex gap-3",
        shiny::selectInput(ns("ldir"), "The result", choices = c("Rose" = "rise", "Fell" = "fall"), width = "140px"),
        num("lamt", "by at least"),
        shiny::selectInput(ns("lmeas"), "measured as", width = "260px",
          choices = c("An amount, in the lab's unit" = "amount", "A percentage of baseline" = "percent", "Times the baseline (1.5 = half again as high)" = "ratio"))))
  )
}

.empty_labrows <- function() data.frame(field = character(0), value = character(0), label = character(0))

.lablist_server <- function(input, output, session, state, outcome = FALSE) {
  picked <- shiny::reactiveVal(.empty_labrows())
  unit_wanted <- shiny::reactiveVal(NULL)
  # Read once per loaded download, when the picker first needs it.
  catalog <- shiny::reactive({
    con <- state$con
    if (is.null(con)) return(lab_catalog_empty())
    r <- phi_handle_error(lab_catalog(con), "lab list", .app_log(state))
    if (r$ok) r$value else lab_catalog_empty()
  })
  key <- function(d) paste(d$field, d$value, sep = "|")
  lq <- shiny::debounce(shiny::reactive(input$lq), 300)
  found <- shiny::reactive({
    # the group box keeps its last value when another download has no groups
    g <- input$lbrowse %||% ""
    lab_search(catalog(), lq(), if (g %in% lab_groups(catalog())) g else "")
  })
  hits <- shiny::reactive(lab_lines(found()))
  output$lbrowse_ui <- shiny::renderUI({
    g <- lab_groups(catalog())
    if (!length(g)) return(NULL)
    shiny::selectInput(session$ns("lbrowse"), "Only labs in this group", width = "100%", choices = c("All labs" = "", stats::setNames(g, tolower(g))))
  })
  output$lhits <- shiny::renderUI({
    k <- catalog()
    if (!nrow(k)) return(shiny::div(class = "alert alert-warning small", help_text("labpicker.none")))
    h <- hits()
    rare <- attr(k, "rare") %||% 0L
    shiny::tagList(
      if (!nrow(h)) shiny::p(class = "text-muted small", help_text("labpicker.no_match")) else
        shiny::div(style = "max-height: 320px; overflow-y: auto;",
          shiny::checkboxGroupInput(session$ns("ltick"), if (nzchar(trimws(lq() %||% ""))) "Matches" else "Labs most patients have", width = "100%",
            choiceValues = key(h), choiceNames = h$text)),
      if ((attr(found(), "more") %||% 0L) > 0L) shiny::p(class = "text-muted small", sprintf("%s more match. Type a name or code to find them.", format(attr(found(), "more"), big.mark = ","))),
      if (rare > 0L) shiny::p(class = "text-muted small", sprintf("%s more %s not listed: fewer than %d patients have a result in any one unit.",
        format(rare, big.mark = ","), if (rare == 1L) "lab is" else "labs are", PE_SMALL_CELL_MAX + 1L)))
  })
  # The unit box is redrawn when the labs change; what was chosen stays.
  keep_unit <- function() if (nrow(picked()) && isTRUE(input$lunit %in% units())) unit_wanted(input$lunit)
  shiny::observeEvent(input$ladd, {
    h <- hits()
    h <- h[key(h) %in% input$ltick & !key(h) %in% key(picked()), ]
    if (!nrow(h)) return()
    keep_unit()
    picked(rbind(picked(), as.data.frame(h[c("field", "value", "label")])))
    shiny::updateCheckboxGroupInput(session, "ltick", selected = character(0))
  })
  output$lcurrent <- shiny::renderUI({
    p <- picked()
    if (!nrow(p)) return(shiny::p(class = "text-muted small", "Nothing chosen yet."))
    shiny::tagList(
      shiny::checkboxGroupInput(session$ns("ldrop"), sprintf("Your labs (%d)", nrow(p)), choiceValues = key(p), width = "100%",
        choiceNames = sprintf("%s (%s)", ifelse(nzchar(p$label), p$label, p$value), ifelse(p$field == "loinc", paste("LOINC", p$value), "no LOINC code"))),
      shiny::actionButton(session$ns("lremove"), "Remove the ticked", class = "btn-sm btn-outline-secondary"))
  })
  shiny::observeEvent(input$lremove, {
    keep_unit()
    picked(picked()[!key(picked()) %in% input$ldrop, ])
    if (!nrow(picked())) unit_wanted(NULL)
  })
  # The units the chosen labs come in, most patients first.
  units <- shiny::reactive({
    k <- catalog()
    k <- k[key(k) %in% key(picked()), ]
    u <- k$unit[order(-k$patients)]
    unique(c(u[!duplicated(toupper(u))], unit_wanted()))
  })
  output$lunit_ui <- shiny::renderUI({
    if (!nrow(picked()) || !length(units())) return(NULL)
    shiny::tagList(
      shiny::selectInput(session$ns("lunit"), "Unit", choices = units(), selected = unit_wanted() %||% units()[1], width = "240px"),
      if (length(units()) > 1L) shiny::p(class = "small text-muted", help_text("labpicker.unit")))
  })
  rows <- shiny::reactive({
    p <- picked()
    if (!nrow(p)) return(p)
    u <- if (isTRUE(input$lunit %in% units())) input$lunit else unit_wanted() %||% units()[1]
    if (is.na(u %||% NA)) p else rbind(p, data.frame(field = "unit", value = u, label = ""))
  })
  rule <- shiny::reactive({
    r <- if (outcome && identical(input$ltype, "change")) {
      list(type = "change", op = input$ldir %||% "rise", measure = input$lmeas %||% "amount", value = input$lamt)
    } else {
      op <- input$lop %||% "below"
      c(list(type = "cutoff", op = op, value = input$lval), if (op == "between") list(value2 = input$lval2))
    }
    if (outcome) r$stat <- input$lstat %||% "highest"
    r
  })
  # Fill the picker from a saved definition (NULL clears it).
  load <- function(df = NULL, rule = NULL) {
    if (is.null(df)) df <- .empty_labrows()
    picked(df[df$field != "unit", c("field", "value", "label")])
    unit_wanted(if (any(df$field == "unit")) df$value[df$field == "unit"])
    # The unit box may already show this unit's list with another one chosen.
    if (any(df$field == "unit")) shiny::updateSelectInput(session, "lunit", selected = df$value[df$field == "unit"])
    change <- identical(rule$type, "change")
    if (outcome) {
      shiny::updateRadioButtons(session, "ltype", selected = rule$type %||% "cutoff")
      shiny::updateSelectInput(session, "lstat", selected = rule$stat %||% "highest")
      shiny::updateSelectInput(session, "ldir", selected = if (change) rule$op else "rise")
      shiny::updateSelectInput(session, "lmeas", selected = rule$measure %||% "amount")
      shiny::updateNumericInput(session, "lamt", value = if (change) rule$value else NA)
    }
    shiny::updateSelectInput(session, "lop", selected = if (!change && !is.null(rule)) rule$op else "below")
    shiny::updateNumericInput(session, "lval", value = if (!change && !is.null(rule)) rule$value else NA)
    shiny::updateNumericInput(session, "lval2", value = rule$value2 %||% NA)
  }
  list(rows = rows, picked = picked, hits = hits, rule = rule, load = load)
}
