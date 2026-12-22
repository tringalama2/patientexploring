# "Build your own" (plan M8 task 5): one module for every role. The role
# decides which kinds of definition and which times are offered, so a choice
# that would break time zero never appears.

mod_builder_ui <- function(id, role) {
  ns <- shiny::NS(id)
  tr <- .is_treatment_role(role)
  shiny::tagList(
    shiny::uiOutput(ns("saved")),
    shiny::uiOutput(ns("editing")),
    if (!tr) shiny::radioButtons(ns("what"), "Built from", inline = TRUE, choices = c("Diagnoses" = "dx", "Medications" = "med")),
    if (!tr) shiny::conditionalPanel("input.what == 'dx'", ns = ns, .codelist_ui(ns)),
    if (tr) .medlist_ui(ns) else shiny::conditionalPanel("input.what == 'med'", ns = ns, .medlist_ui(ns)),
    if (!tr) shiny::uiOutput(ns("when_ui")),
    if (role == "outcome") shiny::uiOutput(ns("days_ui")),
    shiny::textInput(ns("title"), "Name", placeholder = switch(role, treat = , control = "e.g. Beta blockers", outcome = "e.g. Started a diuretic",
      "e.g. Taking a beta blocker"), width = "100%"),
    shiny::uiOutput(ns("words")),
    shiny::actionButton(ns("preview"), "Preview", class = "btn-sm btn-outline-primary", title = help_text("builder.preview")),
    shiny::actionButton(ns("save"), "Save and use it", class = "btn-sm btn-primary"),
    shiny::uiOutput(ns("shown")),
    shiny::uiOutput(ns("msg"))
  )
}

mod_builder_server <- function(id, state, role) {
  shiny::moduleServer(id, function(input, output, session) {
    tr <- .is_treatment_role(role)
    lib <- lib_load()
    codes <- if (!tr) .codelist_server(input, output, session)
    meds <- .medlist_server(input, output, session, state)
    editing <- shiny::reactiveVal(NULL)
    msg <- shiny::reactiveVal(NULL)
    shown <- shiny::reactiveVal(NULL)
    want <- shiny::reactiveVal(list()) # when / days to show when a saved one is opened
    what <- shiny::reactive(if (tr) "med" else input$what %||% "dx")

    output$when_ui <- shiny::renderUI({
      ch <- cv_windows(what(), role)
      sel <- want()$when %||% ch[[1]]
      shiny::radioButtons(session$ns("when"), "When it counts", choices = ch, selected = if (sel %in% ch) sel else ch[[1]], width = "100%")
    })
    output$days_ui <- shiny::renderUI({
      if (what() != "med") return(NULL)
      # After the grace period when there is one (M8 design, rule 2)
      first <- if (identical(state$study$pathway, "tte")) as.integer(state$study$strategies$grace_days %||% PE_GRACE_DAYS) + 1L else 1L
      w <- want()
      shiny::tagList(
        shiny::div(class = "d-flex gap-3",
          shiny::numericInput(session$ns("from_day"), "Start counting on day", max(first, w$from_day %||% first), min = first, max = PE_LOOKBACK_DAYS, width = "200px"),
          if (identical(input$when, "within")) shiny::numericInput(session$ns("days"), "Stop after day", w$days %||% 30L, min = first, max = PE_LOOKBACK_DAYS, width = "200px")),
        shiny::p(class = "small text-muted", help_text("builder.from_day")))
    })

    def <- shiny::reactive({
      w <- what()
      rows <- if (w == "med") meds$rows() else codes$picked()[, c("code", "match")]
      d <- list(role = role, title = trimws(input$title %||% ""), what = w, rows = rows, edit = editing())
      if (!tr) {
        ch <- cv_windows(w, role)
        d$when <- if (isTRUE(input$when %in% ch)) input$when else ch[[1]]
        if (role == "outcome" && w == "med") {
          d$from_day <- input$from_day
          if (d$when == "within") d$days <- input$days
        }
      }
      d
    })
    # Problems a person can fix here, in words; NULL when it is ready.
    problem <- function(d) {
      m <- .def_missing(d)
      if (!is.null(m)) return(m)
      if (d$what == "med" && meds$no_route()) return("Tick at least one route.")
      if (identical(role, "outcome") && d$what == "med" &&
          (is.null(d$from_day) || is.na(d$from_day) || (d$when == "within" && (is.null(d$days) || is.na(d$days))))) return("Enter the days to count.")
      s <- study_with_definition(state$study, d)
      p <- c(.custom_problems(s), .custom_var_problems(s))
      if (length(p)) paste(p, collapse = " ") else NULL
    }
    output$words <- shiny::renderUI({
      d <- def()
      if (!is.null(problem(d))) return(NULL)
      w <- .def_words(state$study, d)
      shiny::div(class = "alert alert-light small", w$sentence, if (!is.null(w$limit)) shiny::p(class = "mb-0 mt-2", shiny::em(w$limit)))
    })

    # Working on a definition clears old messages; an emptied form keeps "Saved".
    shiny::observeEvent(def(), {
      shown(NULL)
      if (nzchar(def()$title) || nrow(def()$rows)) msg(NULL)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$preview, {
      d <- def()
      if (!is.null(m <- problem(d))) return(msg(m))
      if (is.null(state$con)) return(msg("Load a data folder first (step 0)."))
      r <- phi_handle_error(builder_preview(state$con, state$study, d, lib), "builder preview", .app_log(state))
      if (r$ok) shown(r$value) else msg(r$message)
    })
    output$shown <- shiny::renderUI({
      p <- shown()
      if (is.null(p)) return(NULL)
      d <- p$drugs
      shiny::div(class = "alert alert-primary small mt-2", lapply(p$lines, shiny::p, class = "mb-1"),
        if (!is.null(d) && nrow(d)) shiny::tagList(
          shiny::strong("Drugs matched (patients):"),
          shiny::tags$ul(class = "mb-1", lapply(seq_len(min(nrow(d), 30L)), function(i) shiny::tags$li(
            if (is.na(d$drug[i])) sprintf("rare drugs, each under %d patients (%s)", PE_SMALL_CELL_MAX + 1L, format(d$patients[i], big.mark = ",")) else
              sprintf("%s (%s)", tolower(d$drug[i]), format(d$patients[i], big.mark = ","))))),
          if (nrow(d) > 30L) shiny::p(class = "mb-1", sprintf("and %d more.", nrow(d) - 30L)),
          if (length(attr(d, "near"))) shiny::p(class = "mb-1", shiny::strong("Not matched, but similar names in your download: "),
            paste(tolower(utils::head(attr(d, "near"), 15L)), collapse = "; "), "."),
          shiny::em(help_text("builder.check_drugs"))))
    })

    clear <- function() {
      editing(NULL)
      want(list())
      if (!tr) codes$picked(codes$picked()[0, ])
      meds$load(NULL)
      shiny::updateTextInput(session, "title", value = "")
    }
    shiny::observeEvent(input$save, {
      d <- def()
      if (!is.null(m <- problem(d))) return(msg(m))
      .app_edit(state, function(s) {
        s <- study_with_definition(s, d)
        attr(s, "new_id") <- NULL
        s
      }, lib)
      clear()
      msg(sprintf(if (is.null(d$edit)) "Saved \u201c%s\u201d. It is now used in your study." else "Saved your changes to \u201c%s\u201d.", d$title))
    })

    # Saved definitions: edit or delete
    mine <- shiny::reactive(study_definitions(state$study, role))
    output$saved <- shiny::renderUI({
      m <- mine()
      if (!length(m)) return(NULL)
      shiny::div(class = "d-flex gap-2 align-items-end",
        shiny::selectInput(session$ns("pick"), "Your saved definitions", choices = m, width = "320px"),
        shiny::div(class = "mb-3",
          shiny::actionButton(session$ns("edit"), "Edit", class = "btn-sm btn-outline-secondary"),
          shiny::actionButton(session$ns("delete"), "Delete", class = "btn-sm btn-outline-danger")))
    })
    shiny::observeEvent(input$edit, {
      if (!isTRUE(input$pick %in% mine())) return()
      d <- study_definition(state$study, input$pick, role)
      want(d[intersect(names(d), c("when", "from_day", "days"))])
      if (d$what == "med") {
        meds$load(d$rows)
      } else {
        t <- .icd_table()
        i <- match(d$rows$code, t$code)
        codes$picked(data.frame(code = d$rows$code, match = d$rows$match,
          label = ifelse(is.na(i), icd_dot(d$rows$code), .picker_label(d$rows$code, ifelse(d$rows$match == "prefix", "0", "1"), t$description[i]))))
      }
      if (!tr) shiny::updateRadioButtons(session, "what", selected = d$what)
      # the day boxes may already show, with other numbers in them
      if (!is.null(d$from_day)) shiny::updateNumericInput(session, "from_day", value = d$from_day)
      if (!is.null(d$days)) shiny::updateNumericInput(session, "days", value = d$days)
      if (!is.null(d$when)) shiny::updateRadioButtons(session, "when", selected = d$when)
      shiny::updateTextInput(session, "title", value = d$title)
      editing(input$pick)
    })
    shiny::observeEvent(input$delete, {
      p <- input$pick
      if (!isTRUE(p %in% mine())) return()
      if (identical(editing(), p)) clear()
      .app_edit(state, function(s) study_drop_definition(s, p, role), lib)
    })
    # Deleted from another screen while open here (M8 final review)
    shiny::observeEvent(mine(), if (!is.null(editing()) && !editing() %in% mine()) clear(), ignoreInit = TRUE)
    output$editing <- shiny::renderUI({
      e <- editing()
      if (is.null(e)) return(NULL)
      shiny::div(class = "alert alert-info small py-2", sprintf("Editing \u201c%s\u201d. ", names(mine())[match(e, mine())]),
        shiny::actionLink(session$ns("cancel"), "Stop editing"))
    })
    shiny::observeEvent(input$cancel, clear())
    # Another study was opened: nothing half-built carries over.
    shiny::observeEvent(state$study_rev, clear(), ignoreInit = TRUE)
    output$msg <- shiny::renderUI(if (!is.null(msg())) shiny::p(class = "small mt-2", msg()))
  })
}

# The builder inside a closed panel, as the screens show it.
.builder_panel <- function(ns, id, role, title) {
  bslib::accordion(open = FALSE, class = "my-3", bslib::accordion_panel(title, mod_builder_ui(ns(id), role)))
}
