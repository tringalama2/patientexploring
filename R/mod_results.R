# Screen 8: results and export (design spec 7). On screen the resident sees
# exact counts; the export suppresses counts of 1 to 10 unless the exact-count
# box is ticked, and then every exported table carries the warning.

#' Default export folder: inside the data folder's app folder
#' @keywords internal
export_default_dir <- function(data_dir, title) {
  slug <- gsub("[^A-Za-z0-9]+", "-", trimws(title %||% ""))
  slug <- substr(gsub("^-|-$", "", slug), 1, 40)
  if (!nzchar(slug)) slug <- "study"
  file.path(pe_paths(data_dir)$app_dir, "exports", paste0(slug, "-", format(Sys.time(), "%Y%m%d-%H%M")))
}

.html_table <- function(df) {
  if (is.null(df) || !nrow(df)) return(NULL)
  shiny::tags$table(class = "table table-sm table-striped small",
    shiny::tags$thead(shiny::tags$tr(lapply(names(df), shiny::tags$th))),
    shiny::tags$tbody(lapply(seq_len(nrow(df)), function(i) shiny::tags$tr(lapply(df[i, ], function(x) shiny::tags$td(as.character(x)))))))
}

mod_results_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("warnings")),
    shiny::uiOutput(ns("tabs")),
    shiny::hr(),
    shiny::h5("Export"),
    shiny::p(class = "small", help_text("results.export")),
    shiny::div(class = "d-flex gap-2 align-items-center",
      shinyFiles::shinyDirButton(ns("pick_dir"), "Choose another folder", "Export folder"),
      shiny::uiOutput(ns("dir_text"), inline = TRUE)),
    shiny::checkboxInput(ns("exact"), "Show exact counts under 11 in the export", FALSE, width = "100%"),
    shiny::uiOutput(ns("exact_warning")),
    shiny::actionButton(ns("export"), "Export results", class = "btn-primary"),
    shiny::uiOutput(ns("export_msg"))
  )
}

mod_results_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    roots <- c(Home = normalizePath("~", winslash = "/"), shinyFiles::getVolumes()())
    shinyFiles::shinyDirChoose(input, "pick_dir", roots = roots, session = session)
    export_dir <- shiny::reactiveVal(NULL)
    export_msg <- shiny::reactiveVal(NULL)
    # A folder the resident picked, else the default for these results.
    target <- shiny::reactive(export_dir() %||% if (!is.null(state$data_dir) && !is.null(state$results)) export_default_dir(state$data_dir, state$study$title))
    shiny::observeEvent(state$results, {
      export_msg(NULL)
      export_dir(NULL)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$pick_dir, {
      p <- shinyFiles::parseDirPath(roots, input$pick_dir)
      if (length(p) == 1L && nzchar(p)) export_dir(file.path(p, basename(export_default_dir(state$data_dir, state$study$title))))
    })
    r <- shiny::reactive(state$results)
    output$warnings <- shiny::renderUI({
      w <- r()$warnings
      if (!length(w)) return(NULL)
      shiny::div(class = "alert alert-warning small", lapply(w, shiny::p, class = "mb-1"))
    })
    # Tabs per pathway (pathway B: plan M5 task 5).
    output$tabs <- shiny::renderUI({
      ns <- session$ns
      common_end <- list(
        bslib::nav_panel("Flow", shiny::plotOutput(ns("flow"), height = "560px")),
        bslib::nav_panel("Sensitivity", shiny::p(class = "small text-muted", help_text("results.sensitivity")), shiny::uiOutput(ns("sensitivity"))),
        bslib::nav_panel("Methods", shiny::uiOutput(ns("methods"))))
      tabs <- if (identical(r()$study$pathway, "tte")) {
        c(list(
          bslib::nav_panel("Risks", shiny::p(class = "small text-muted", help_text("results.tte_effect")), shiny::uiOutput(ns("effect"))),
          bslib::nav_panel("Table 1", gt::gt_output(ns("table1"))),
          bslib::nav_panel("Table 1, weighted", gt::gt_output(ns("table1w"))),
          bslib::nav_panel("Balance", shiny::p(class = "small text-muted", help_text("results.tte_balance")),
            shiny::plotOutput(ns("love"), height = "420px"), shiny::uiOutput(ns("balance"))),
          bslib::nav_panel("Diagnostics", shiny::plotOutput(ns("overlap"), height = "300px"), shiny::plotOutput(ns("weights"), height = "300px")),
          bslib::nav_panel("Protocol", shiny::uiOutput(ns("protocol")))), common_end)
      } else {
        c(list(
          bslib::nav_panel("Table 1", gt::gt_output(ns("table1"))),
          bslib::nav_panel("Regression", shiny::uiOutput(ns("regression")))), common_end)
      }
      do.call(bslib::navset_tab, unname(tabs))
    })
    output$effect <- shiny::renderUI({
      e <- r()$effect
      if (is.null(e$risks)) return(shiny::div(class = "alert alert-warning", e$reason %||% "Not run: a feasibility check failed."))
      tx <- out_effect_text(r(), lib_load(), exact_counts = TRUE)
      shiny::tagList(
        shiny::h5(tx$title),
        .html_table(out_effect(e, exact_counts = TRUE)),
        shiny::h6(class = "mt-3", "How to read this table"),
        shiny::tags$ul(class = "small", lapply(tx$notes, shiny::tags$li)))
    })
    output$table1w <- gt::render_gt({
      shiny::req(r()$table1_weighted$gt)
      gtsummary::as_gt(r()$table1_weighted$gt)
    })
    output$balance <- shiny::renderUI(.html_table(out_balance(r()$balance)))
    output$love <- shiny::renderPlot({ shiny::req(r()$plots$love); r()$plots$love })
    output$overlap <- shiny::renderPlot({ shiny::req(r()$plots$overlap); r()$plots$overlap })
    output$weights <- shiny::renderPlot({ shiny::req(r()$plots$weights); r()$plots$weights })
    output$protocol <- shiny::renderUI(.html_table(r()$protocol))
    output$table1 <- gt::render_gt({
      shiny::req(r()$table1$gt)
      gtsummary::as_gt(r()$table1$gt)
    })
    output$regression <- shiny::renderUI({
      m <- r()$model
      if (is.null(m$table)) return(shiny::div(class = "alert alert-warning", m$reason %||% "Not run: a feasibility check failed."))
      .html_table(out_regression(m, exact_counts = TRUE))
    })
    output$flow <- shiny::renderPlot({
      shiny::req(r()$flow)
      out_flow(r()$flow)
    })
    output$sensitivity <- shiny::renderUI({
      shiny::req(r()$sensitivity)
      .html_table(if (identical(r()$study$pathway, "tte")) out_sensitivity_tte(r()$sensitivity, exact_counts = TRUE) else
        out_sensitivity(r()$sensitivity, exact_counts = TRUE))
    })
    output$methods <- shiny::renderUI({
      shiny::req(r()$methods)
      shiny::tagList(lapply(strsplit(r()$methods, "\n\n")[[1]], shiny::p))
    })
    output$dir_text <- shiny::renderUI(if (!is.null(target())) shiny::tags$code(class = "small", target()))
    output$exact_warning <- shiny::renderUI(if (isTRUE(input$exact)) shiny::div(class = "alert alert-danger small", PE_EXACT_WARNING))
    shiny::observeEvent(input$export, {
      shiny::req(r(), target())
      dir <- target()
      res <- phi_handle_error(out_bundle(r(), dir, exact_counts = isTRUE(input$exact)), "export", .app_log(state))
      export_msg(if (res$ok) list(ok = TRUE, files = basename(res$value), dir = dir) else list(ok = FALSE, text = res$message))
    })
    output$export_msg <- shiny::renderUI({
      m <- export_msg()
      if (is.null(m)) return(NULL)
      if (!m$ok) return(shiny::div(class = "alert alert-danger mt-2", m$text))
      shiny::div(class = "alert alert-success mt-2", shiny::strong("Exported to "), shiny::tags$code(m$dir),
        shiny::tags$ul(class = "small mb-0", lapply(m$files, shiny::tags$li)))
    })
  })
}
