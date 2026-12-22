# "Build your own" (plan M8 task 5): one module for every role. The role
# decides which kinds of definition and which times are offered, so a choice
# that would break time zero never appears.

# Every definition is "what, when, rule" (M8 design, section 4).
.step_head <- function(n, title) shiny::h6(class = "mt-3 mb-2 fw-bold", sprintf("%s. %s", n, title))

mod_builder_ui <- function(id, role) {
  ns <- shiny::NS(id)
  tr <- .is_treatment_role(role)
  outcome <- identical(role, "outcome")
  what <- c("Diagnoses" = "dx", "Medications" = "med", "Labs" = "lab", if (outcome) c("Readmission for a cause" = "readmit"),
    "Your saved definitions" = "combine")
  shiny::tagList(
    shiny::uiOutput(ns("saved")),
    shiny::uiOutput(ns("editing")),
    .step_head("1", "What"),
    if (!tr) shiny::radioButtons(ns("what"), "Built from", inline = TRUE, choices = what),
    if (!tr) shiny::conditionalPanel("input.what == 'dx' || input.what == 'readmit'", ns = ns, .codelist_ui(ns)),
    if (tr) .medlist_ui(ns) else shiny::conditionalPanel("input.what == 'med'", ns = ns, .medlist_ui(ns)),
    if (!tr) shiny::conditionalPanel("input.what == 'lab'", ns = ns, .lablist_ui(ns)),
    if (!tr) shiny::conditionalPanel("input.what == 'combine'", ns = ns, shiny::uiOutput(ns("parts_ui"))),
    .step_head("2", "When"),
    if (tr) shiny::p(class = "small", help_text("builder.when_treat")) else shiny::uiOutput(ns("when_ui")),
    if (outcome) shiny::uiOutput(ns("days_ui")),
    .step_head("3", "Rule"),
    if (tr) shiny::p(class = "small", help_text("builder.rule_med")) else shiny::uiOutput(ns("rule_ui")),
    if (!tr) shiny::conditionalPanel("input.what == 'lab'", ns = ns, .labrule_ui(ns, outcome)),
    shiny::textInput(ns("title"), "Name", placeholder = switch(role, treat = , control = "e.g. Beta blockers", outcome = "e.g. Started a diuretic",
      "e.g. Taking a beta blocker"), width = "100%"),
    if (!tr) shiny::uiOutput(ns("keep_ui")),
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
    labs <- if (!tr) .lablist_server(input, output, session, state, identical(role, "outcome"))
    # what decides who is in the study must be known at admission, like a covariate
    timing <- if (identical(role, "eligibility")) "covariate" else role
    editing <- shiny::reactiveVal(NULL)
    msg <- shiny::reactiveVal(NULL)
    shown <- shiny::reactiveVal(NULL)
    want <- shiny::reactiveVal(list()) # when / days to show when a saved one is opened
    # A box is redrawn when what it offers changes; what was typed or ticked
    # stays, unless a definition was opened or the form was cleared. `n` tells
    # one opening from the next.
    set_want <- function(x) want(c(x, list(n = (shiny::isolate(want())$n %||% 0) + 1)))
    drawn <- list()
    keep_input <- function(box, ids) {
      key <- list(want()$n, what())
      same <- identical(drawn[[box]], key)
      drawn[[box]] <<- key
      w <- want()
      stats::setNames(lapply(ids, function(i) (if (same) shiny::isolate(input[[i]])) %||% w[[i]]), ids)
    }
    # the study's part of a box, passed on only when it really changed
    settled <- function(f) {
      v <- shiny::reactiveVal(NULL)
      shiny::observe(v(f()), priority = 10)
      v
    }
    first_day <- settled(function() if (identical(state$study$pathway, "tte")) as.integer(state$study$strategies$grace_days %||% PE_GRACE_DAYS) + 1L else 1L)
    what <- shiny::reactive(if (tr) "med" else input$what %||% "dx")

    # A combination has no time of its own: its choice of "any" or "all" is
    # its rule. Everything else picks a time here.
    when_box <- function(label) {
      ch <- cv_windows(what(), timing)
      sel <- want()$when %||% ch[[1]]
      shiny::radioButtons(session$ns("when"), label, choices = ch, selected = if (sel %in% ch) sel else ch[[1]], width = "100%")
    }
    output$when_ui <- shiny::renderUI(if (what() == "combine") shiny::p(class = "small", help_text("builder.when_combine")) else when_box("When it counts"))
    output$rule_ui <- shiny::renderUI(switch(what(), lab = NULL, combine = when_box("A patient has it with"),
      shiny::p(class = "small", help_text(paste0("builder.rule_", what())))))
    # Definitions that can go into a combined one: not itself, nor one that
    # would lead back to it; no newly started medications among outcomes.
    part_choices <- shiny::reactive({
      s <- state$study
      m <- study_definitions(s, role)
      e <- editing()
      m[vapply(m, function(id) !identical(id, e) && !(!is.null(e) && e %in% .cv_below(s, id)) &&
        !(identical(role, "outcome") && identical(.cv_get(s, id)$what, "med")), TRUE)]
    })
    part_box <- settled(function() part_choices())
    output$parts_ui <- shiny::renderUI({
      ch <- part_box()
      w <- keep_input("parts", "parts")
      if (length(ch) < 2L) return(shiny::p(class = "small", help_text("builder.combine_none")))
      shiny::tagList(shiny::p(class = "small", help_text("builder.combine")),
        shiny::checkboxGroupInput(session$ns("parts"), "Definitions to combine", choices = ch, selected = as.character(unlist(w$parts)), width = "100%"))
    })
    output$keep_ui <- shiny::renderUI(if (is.null(editing()))
      shiny::checkboxInput(session$ns("keep"), "Only save it for now, to combine with others", FALSE, width = "100%"))
    output$days_ui <- shiny::renderUI({
      w <- keep_input("days", c("from_day", "days"))
      if (what() == "readmit") {
        return(shiny::numericInput(session$ns("days"), "Days after discharge", w$days %||% 30L, min = 1, max = PE_LOOKBACK_DAYS, width = "200px"))
      }
      if (!what() %in% c("med", "lab")) return(NULL)
      # After the grace period when there is one (M8 design, rule 2)
      first <- first_day() %||% 1L
      shiny::tagList(
        shiny::div(class = "d-flex gap-3",
          shiny::numericInput(session$ns("from_day"), "Start counting on day", max(first, w$from_day %||% first), min = first, max = PE_LOOKBACK_DAYS, width = "200px"),
          if (identical(input$when, "within")) shiny::numericInput(session$ns("days"), "Stop after day", w$days %||% 30L, min = first, max = PE_LOOKBACK_DAYS, width = "200px")),
        shiny::p(class = "small text-muted", help_text("builder.from_day")))
    })

    def <- shiny::reactive({
      w <- what()
      rows <- switch(w, med = meds$rows(), lab = labs$rows(), combine = NULL, codes$picked()[, c("code", "match")])
      d <- list(role = role, title = trimws(input$title %||% ""), what = w, rows = rows, edit = editing())
      if (!tr) {
        ch <- cv_windows(w, timing)
        d$when <- if (isTRUE(input$when %in% ch)) input$when else ch[[1]]
        if (role == "outcome" && w %in% c("med", "lab")) {
          d$from_day <- input$from_day
          if (d$when == "within") d$days <- input$days
        }
        if (w == "readmit") d$days <- input$days
        if (w == "lab") d$rule <- labs$rule()
        if (w == "combine") d$parts <- as.list(intersect(input$parts, part_choices()))
        d$keep_only <- is.null(editing()) && isTRUE(input$keep)
      }
      d
    })
    # Problems a person can fix here, in words; NULL when it is ready.
    problem <- function(d) {
      m <- .def_missing(d)
      if (!is.null(m)) return(m)
      if (d$what == "med" && meds$no_route()) return("Tick at least one route.")
      blank <- function(x) is.null(x) || is.na(x)
      if (identical(role, "outcome") && ((d$what %in% c("med", "lab") && (blank(d$from_day) || (d$when == "within" && blank(d$days)))) ||
          (d$what == "readmit" && blank(d$days)))) return("Enter the days to count.")
      s <- study_with_definition(state$study, d)
      p <- c(.custom_problems(s), .custom_var_problems(s))
      if (length(p)) return(paste(p, collapse = " "))
      if (identical(role, "outcome") && .is_duration(s)) return(help_text("duration.outcome"))
      if (identical(role, "outcome") && .tz_discharge(s) && !identical(lib_for_study(s, lib)[[attr(s, "new_id")]]$anchor, "discharge")) {
        return(help_text("builder.from_discharge"))
      }
      NULL
    }
    output$words <- shiny::renderUI({
      d <- def()
      if (!is.null(problem(d))) return(NULL)
      w <- .def_words(state$study, d)
      shiny::div(class = "alert alert-light small", w$sentence, if (!is.null(w$limit)) shiny::p(class = "mb-0 mt-2", shiny::em(w$limit)))
    })

    # Working on a definition clears old messages. Saving empties the form in
    # two steps (the picks here, then the name in the browser), and "Saved"
    # has to survive both.
    just_saved <- NULL
    shiny::observeEvent(def(), {
      shown(NULL)
      d <- def()
      if (nzchar(d$title) && identical(d$title, just_saved)) return()
      just_saved <<- NULL
      if (nzchar(d$title) || length(d$parts) || NROW(d$rows)) msg(NULL)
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
      set_want(list())
      if (!tr) codes$picked(codes$picked()[0, ])
      meds$load(NULL)
      if (!tr) {
        labs$load(NULL)
        shiny::updateCheckboxGroupInput(session, "parts", selected = character(0))
        shiny::updateCheckboxInput(session, "keep", value = FALSE)
      }
      shiny::updateTextInput(session, "title", value = "")
    }
    shiny::observeEvent(input$save, {
      d <- def()
      if (!is.null(m <- problem(d))) return(msg(m))
      new_id <- NULL
      .app_edit(state, function(s) {
        s <- study_with_definition(s, d)
        new_id <<- attr(s, "new_id")
        attr(s, "new_id") <- NULL
        s
      }, lib)
      clear()
      just_saved <<- d$title
      msg(sprintf(if (!is.null(d$edit)) "Saved your changes to \u201c%s\u201d." else
        if (isTRUE(d$keep_only)) "Saved \u201c%s\u201d. Nothing uses it yet; pick \u201cYour saved definitions\u201d above to combine it." else
        if (identical(role, "eligibility") && new_id %in% unlist(state$study$eligibility$exclude_vars)) "Saved \u201c%s\u201d. Admissions that have it are left out, in place of its parts." else
        if (identical(role, "eligibility")) "Saved \u201c%s\u201d. Only admissions that have it are kept; to leave them out instead, move it to the other box above." else
        if (d$what == "combine") "Saved \u201c%s\u201d. It is now used in your study in place of its parts." else
        "Saved \u201c%s\u201d. It is now used in your study.", d$title))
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
      just_saved <<- NULL
      set_want(d[intersect(names(d), c("when", "from_day", "days", "parts"))])
      if (d$what == "med") {
        meds$load(d$rows)
      } else if (d$what == "lab") {
        labs$load(d$rows, d$rule)
      } else if (d$what == "combine") {
        shiny::updateCheckboxGroupInput(session, "parts", selected = as.character(unlist(d$parts)))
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
      used <- Filter(function(v) p %in% .cv_parts(v), state$study$custom_variables %||% list())
      if (length(used)) return(msg(sprintf("This definition is part of \u201c%s\u201d. Change or delete that one first.", used[[1]]$title)))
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
