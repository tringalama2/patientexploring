# Screen 4: exposure (design spec 6, Fourati component 2). Pathway A: a
# characteristic known at admission. Pathway B (M5): the treatment strategy,
# its grace period and the new-user washout.

.grouped_choices <- function(x) {
  out <- list()
  for (g in unique(x$group)) {
    y <- x[x$group == g, ]
    out[[g]] <- stats::setNames(y$id, y$label)
  }
  out
}

# Apply a change to the study, reconcile the screens, clear stale results.
.app_edit <- function(state, f, lib) {
  s <- state$study
  s2 <- f(s)
  if (identical(s2, s)) return(invisible(FALSE))
  r <- study_reconcile(s2, lib)
  state$study <- r$study
  state$results <- NULL
  state$notes <- r$notes
  invisible(TRUE)
}

.about_var <- function(v) {
  if (is.null(v)) return(NULL)
  h <- timing_horizon(v)
  disch <- identical(v$anchor %||% "t0", "discharge")
  timing <- if ("outcome" %in% v$roles) {
    if (h == 0) "Measured during the index stay, from admission to discharge." else if (disch)
      sprintf("Counted from discharge: the outcome is looked for in the %d days after discharge, and an admission is kept only if those %d days after discharge fall inside the data.", h, h) else
      sprintf("Counted from admission (time zero): the outcome is looked for in the %d days after admission, and an admission is kept only if those days fall inside the data.", h)
  }
  shiny::div(class = "alert alert-light small",
    shiny::strong(v$label), shiny::br(),
    if (!is.null(timing)) shiny::tagList(timing, shiny::br()),
    if (!is.null(v$caveat)) shiny::em(v$caveat))
}

mod_exposure_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("body")),
    shiny::uiOutput(ns("about")),
    shiny::uiOutput(ns("pico")),
    shiny::conditionalPanel("output.pathway == 'association'", ns = ns,
      .builder_panel(ns, "build", "exposure_a", "Build your own exposure from diagnoses, medications or labs")),
    shiny::conditionalPanel("output.pathway == 'tte'", ns = ns,
      shiny::p(class = "small text-muted", help_text("builder.limit_treatment")),
      .builder_panel(ns, "build_treat", "treat", "Build your own treatment"),
      .builder_panel(ns, "build_control", "control", "Build your own comparison treatment"))
  )
}

#' Treatments offered in pathway B: code sets with `role: strategy`
#' @keywords internal
strategy_choices <- function(study) {
  cs <- .codesets_for(study)
  mine <- cs$role == "custom_medication"
  cs <- cs[cs$role == "strategy" | (mine & cs$id %in% c(study_definitions(study, "treat"), study$strategies$treat, study$strategies$control)), ]
  stats::setNames(cs$id, ifelse(cs$role == "strategy", cs$title, paste0(cs$title, " (your definition)")))
}

mod_exposure_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    slib <- shiny::reactive(lib_for_study(state$study, lib))
    strategy_msg <- shiny::reactiveVal(NULL)
    tte <- shiny::reactive(identical(state$study$pathway, "tte"))
    output$pathway <- shiny::renderText(if (tte()) "tte" else "association")
    shiny::outputOptions(output, "pathway", suspendWhenHidden = FALSE)
    mod_builder_server("build", state, "exposure_a")
    mod_builder_server("build_treat", state, "treat")
    mod_builder_server("build_control", state, "control")
    exposure_menu <- function(s) c(list("Choose an exposure" = ""), .grouped_choices(lib_choices(lib_for_study(s, lib), "exposure_a")))
    # A definition saved, renamed or deleted: refresh the menus, keep the rest.
    # Only then: refreshing on every edit sends an older choice back to a
    # quick clicker's menu, which can flip back and forth (M8 final review).
    defs <- shiny::reactiveVal(NULL)
    shiny::observe({
      d <- state$study[c("custom_variables", "custom_codesets")]
      if (!identical(d, shiny::isolate(defs()))) defs(d)
    })
    shiny::observeEvent(defs(), {
      s <- state$study
      if (!tte()) return(shiny::updateSelectInput(session, "exposure", choices = exposure_menu(s), selected = s$exposure$variable %||% ""))
      ch <- as.list(strategy_choices(s))
      shiny::updateSelectInput(session, "treat", choices = c(list("Choose a treatment" = ""), ch), selected = s$strategies$treat %||% "")
      shiny::updateSelectInput(session, "control", choices = c(list("No treatment" = "none"), ch), selected = s$strategies$control %||% "none")
    }, ignoreInit = TRUE, ignoreNULL = FALSE)
    # One body per pathway; rebuilt when the pathway changes or a study opens.
    output$body <- shiny::renderUI({
      state$study_rev
      s <- shiny::isolate(state$study)
      if (!tte()) {
        return(shiny::tagList(
          shiny::p(help_text("exposure.what")),
          shiny::p(class = "small text-muted", help_text("elig.no_season")),
          shiny::selectInput(session$ns("exposure"), "Exposure", choices = exposure_menu(s),
            selected = s$exposure$variable %||% "", width = "100%")))
      }
      st <- s$strategies %||% study_new("tte")$strategies
      shiny::tagList(
        shiny::p(help_text("strategy.what")),
        shiny::selectInput(session$ns("treat"), "Treatment strategy", choices = c(list("Choose a treatment" = ""), as.list(strategy_choices(s))),
          selected = st$treat %||% "", width = "100%"),
        # Active comparator (plan M7): no treatment, or a second strategy.
        shiny::selectInput(session$ns("control"), "Compare with",
          choices = c(list("No treatment" = "none"), as.list(strategy_choices(s))),
          selected = st$control %||% "none", width = "100%"),
        shiny::p(class = "small text-muted", help_text("strategy.control")),
        shiny::sliderInput(session$ns("grace"), "Grace period (days after admission)", min = 0, max = PE_GRACE_MAX,
          value = st$grace_days %||% PE_GRACE_DAYS, step = 1, width = "100%"),
        shiny::p(class = "small text-muted", help_text("strategy.grace")),
        shiny::numericInput(session$ns("new_user"), "New users: no treatment in this many days before admission",
          value = st$new_user_days %||% PE_NEW_USER_DAYS, min = 1, max = PE_LOOKBACK_DAYS * 5, step = 1, width = "320px"),
        shiny::p(class = "small text-muted", help_text("strategy.new_user")),
        shiny::uiOutput(session$ns("strategy_msg")))
    })
    shiny::observeEvent(input$exposure, {
      if (tte()) return()
      v <- input$exposure
      .app_edit(state, function(s) { s$exposure["variable"] <- list(if (nzchar(v)) v else NULL); s }, lib)
    })
    # Pathway B inputs -> study; an out-of-range number is refused in words.
    shiny::observeEvent(list(input$treat, input$control, input$grace, input$new_user), {
      if (!tte()) return()
      g <- input$grace; nu <- input$new_user
      if (is.null(g) || is.null(nu)) return()
      why <- timing_check_strategy(g, nu)
      strategy_msg(why)
      if (!is.null(why)) return()
      tr <- input$treat %||% ""
      .app_edit(state, function(s) {
        s$strategies$treat <- if (nzchar(tr)) tr else NULL
        s$strategies$control <- input$control %||% "none"
        s$strategies$grace_days <- as.integer(g)
        s$strategies$new_user_days <- as.integer(nu)
        s
      }, lib)
    })
    output$strategy_msg <- shiny::renderUI(if (!is.null(strategy_msg())) shiny::div(class = "alert alert-warning small", strategy_msg()))
    # P, I and C, counted live by the same SQL as the analysis (plan M6).
    pico_study <- shiny::debounce(shiny::reactive({
      s <- state$study
      if (tte() || is.null(s$exposure$variable) || is.null(s$eligibility$index_codeset)) NULL else .count_study(s)
    }), 500)
    output$pico <- shiny::renderUI({
      s <- pico_study()
      if (is.null(s) || is.null(state$con) || !study_validate(s, lib)$ok) return(NULL)
      r <- phi_handle_error(count_groups(state$con, s, lib), "exposure_count", .app_log(state))
      if (!r$ok) return(shiny::div(class = "alert alert-warning", r$message))
      pico_ui(r$value, slib()[[s$exposure$variable]])
    })
    output$about <- shiny::renderUI(if (!tte()) .about_var(slib()[[state$study$exposure$variable %||% ""]]))
  })
}

#' How the study population splits by the exposure, in words (plan M6)
#' @param counts from [count_groups()]
#' @param var the exposure's library entry
#' @return a list: `lines` (P, I and C), `warnings`
#' @keywords internal
pico_text <- function(counts, var) {
  fmt <- function(n) format(n, big.mark = ",", trim = TRUE, scientific = FALSE)
  total <- sum(counts$n)
  lines <- sprintf("Study population (P): %s admissions", fmt(total))
  if (all(is.na(counts$group))) return(list(lines = c(lines, "The exposure is a number, so admissions are compared across its values."), warnings = character(0)))
  known <- counts[counts$group != "Unknown", ]
  unknown <- sum(counts$n[counts$group == "Unknown"])
  if (identical(var$kind, "binary")) {
    n_i <- sum(known$n[known$group == "Yes"])
    n_c <- sum(known$n[known$group == "No"])
    lines <- c(lines, sprintf("Exposed (I), %s: %s", .text_label(var$label), fmt(n_i)),
      sprintf("Comparison group (C), everyone else in P: %s", fmt(n_c)))
    warn <- c(
      if (total > 0 && n_i == 0) help_text("pico.no_exposed"),
      if (total > 0 && n_c == 0) help_text("pico.no_comparison"),
      if ((n_i > 0 && n_i < PE_MIN_EXPOSED)) sprintf(help_text("pico.few_exposed"), PE_MIN_EXPOSED),
      if (n_c > 0 && n_c < PE_MIN_EXPOSED) sprintf(help_text("pico.few_comparison"), PE_MIN_EXPOSED))
  } else {
    lines <- c(lines, if (nrow(known)) sprintf("%s: %s%s", known$group, fmt(known$n), c(" (comparison group)", rep("", nrow(known) - 1L))))
    warn <- c(if (nrow(known) == 1L) help_text("pico.one_group"),
      if (nrow(known) > 1L && any(known$n < PE_MIN_EXPOSED)) sprintf(help_text("pico.few_group"), PE_MIN_EXPOSED))
  }
  list(lines = c(lines, if (unknown > 0) sprintf("Unknown: %s", fmt(unknown))), warnings = as.character(warn))
}

pico_ui <- function(counts, var) {
  x <- pico_text(counts, var)
  shiny::tagList(
    shiny::div(class = "alert alert-primary", id = "pico_counts", lapply(x$lines, shiny::div),
      shiny::p(class = "small mb-0 mt-1", help_text("pico.split"))),
    lapply(x$warnings, function(w) shiny::div(class = "alert alert-warning", role = "alert", w)))
}
