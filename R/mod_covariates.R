# Screen 6: covariates (design spec 6, Fourati component 3).
# Measured in the 365 days before time zero or present on admission; anything
# measured later is listed greyed out with the reason.

.group_input <- function(g) paste0("cov_", gsub("[^A-Za-z0-9]+", "_", g))

mod_covariates_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::p(help_text("covariates.what")),
    shiny::p(class = "small text-muted", help_text("elig.no_season")),
    shiny::h5("Adjust for"),
    shiny::uiOutput(ns("groups")),
    .builder_panel(ns, "build", "covariate", "Build your own covariate from diagnoses, medications or labs"),
    shiny::h5(class = "mt-3", "Describe in Table 1 only"),
    shiny::checkboxInput(ns("describe_elix"), "All 38 AHRQ Elixhauser conditions, as N (%)", TRUE, width = "100%"),
    shiny::p(class = "small text-muted", help_text("covariates.describe")),
    shiny::uiOutput(ns("epv")),
    shiny::uiOutput(ns("unavailable"))
  )
}

mod_covariates_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    mod_builder_server("build", state, "covariate")
    # Ticking a covariate changes the study, but must not redraw the groups:
    # a redraw closed every panel after each tick (Steve, 2026-12-21). So the
    # options follow only the rest of the study, and the "(n chosen)" titles
    # are updated in place.
    key <- shiny::reactiveVal(NULL)
    shiny::observe({
      s <- state$study
      s$covariates <- NULL
      s$describe <- NULL
      if (!identical(s, shiny::isolate(key()))) key(s)
    })
    opts <- shiny::reactive({
      key()
      s <- shiny::isolate(state$study)
      covariate_options(lib_for_study(s, lib), s)
    })
    groups <- c(unique(covariate_options(lib, study_new())$group), PE_CUSTOM_GROUP)
    .title <- function(g, y, sel) sprintf("%s (%d chosen)", g, sum(y$id %in% sel))
    output$groups <- shiny::renderUI({
      o <- opts()
      sel <- as.character(unlist(shiny::isolate(state$study$covariates)))
      ok <- o[o$allowed, ]
      panels <- lapply(unique(ok$group), function(g) {
        y <- ok[ok$group == g, ]
        bslib::accordion_panel(.title(g, y, sel), value = g,
          shiny::checkboxGroupInput(session$ns(.group_input(g)), NULL, choiceNames = y$label, choiceValues = y$id,
            selected = intersect(sel, y$id), width = "100%"))
      })
      open <- shiny::isolate(input$cov_groups) %||% "General"
      do.call(bslib::accordion, c(list(id = session$ns("cov_groups"), open = open, multiple = TRUE), panels))
    })
    shiny::observeEvent(state$study$covariates, {
      o <- shiny::isolate(opts())
      sel <- as.character(unlist(state$study$covariates))
      ok <- o[o$allowed, ]
      for (g in unique(ok$group)) {
        bslib::accordion_panel_update("cov_groups", target = g, title = .title(g, ok[ok$group == g, ], sel), session = session)
      }
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    # A group's checkboxes report NULL both before they exist (screen 6 is a
    # hidden panel at start) and when the resident unticks all of them. Only
    # the second means "remove this group", so NULL counts once the group has
    # reported a value (review finding 1).
    seen <- new.env()
    lapply(groups, function(g) {
      shiny::observeEvent(input[[.group_input(g)]], {
        val <- input[[.group_input(g)]]
        if (is.null(val) && is.null(seen[[g]])) return()
        seen[[g]] <- TRUE
        o <- shiny::isolate(opts())
        in_g <- o$id[o$group == g]
        picked <- val %||% character(0)
        cur <- as.character(unlist(state$study$covariates))
        new <- c(setdiff(cur, in_g), intersect(o$id, picked))
        .app_edit(state, function(s) { s$covariates <- as.list(new); s }, lib)
      }, ignoreNULL = FALSE, ignoreInit = FALSE)
    })
    shiny::observeEvent(input$describe_elix, {
      on <- isTRUE(input$describe_elix)
      .app_edit(state, function(s) { s$describe <- as.list(if (on) elix_condition_ids(lib) else character(0)); s }, lib)
    })
    shiny::observeEvent(state$study_rev, shiny::updateCheckboxInput(session, "describe_elix", value = length(state$study$describe) > 0), ignoreInit = TRUE)
    output$epv <- shiny::renderUI({
      n <- length(unlist(state$study$covariates))
      f <- state$results$feasibility
      epv <- if (!is.null(f)) f[f$check == "epv", ] else NULL
      shiny::tagList(
        shiny::p(class = "small", sprintf("%d covariate%s chosen.", n, if (n == 1) "" else "s")),
        lapply(.overlap_warnings(lib, as.character(unlist(state$study$covariates))), function(w) shiny::div(class = "alert alert-warning small", w)),
        if (!is.null(epv) && nrow(epv) && epv$status != "pass") shiny::div(class = "alert alert-warning small", epv$message)
      )
    })
    output$unavailable <- shiny::renderUI({
      o <- opts()
      no <- o[!o$allowed, ]
      if (!nrow(no)) return(NULL)
      bslib::accordion(open = FALSE, bslib::accordion_panel(sprintf("Not available as covariates (%d)", nrow(no)),
        shiny::tags$ul(class = "small text-muted", lapply(seq_len(nrow(no)), function(i) shiny::tags$li(shiny::strong(no$label[i]), ": ", no$reason[i])))))
    })
  })
}
