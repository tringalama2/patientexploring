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

.about_var <- function(v, study = NULL) {
  if (is.null(v)) return(NULL)
  h <- timing_horizon(v)
  disch <- identical(v$anchor %||% "t0", "discharge")
  timing <- if ("outcome" %in% v$roles) {
    if (.is_duration(study) && h > 0) sprintf(paste("Counted from the day treatment starts (time zero): the outcome is looked for in the %d days after treatment starts,",
      "and an admission is kept only if those days fall inside the data."), h) else if (h == 0) "Measured during the index stay, from admission to discharge." else if (disch)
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
    shiny::conditionalPanel("output.pathway != 'association'", ns = ns,
      shiny::p(class = "small text-muted", help_text("builder.limit_treatment")),
      .builder_panel(ns, "build_treat", "treat", "Build your own treatment")),
    shiny::conditionalPanel("output.pathway == 'tte'", ns = ns,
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
    output$pathway <- shiny::renderText(if (!tte()) "association" else if (.is_duration(state$study)) "duration" else "tte")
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
        shiny::radioButtons(session$ns("compare"), "What to compare", width = "100%",
          choiceNames = c("A treatment with no treatment, or with another treatment", "A shorter with a longer course of one treatment"),
          choiceValues = c("treatment", "duration"), selected = if (is.null(st$duration)) "treatment" else "duration"),
        shiny::conditionalPanel("input.compare == 'treatment'", ns = session$ns, shiny::p(help_text("strategy.what"))),
        shiny::conditionalPanel("input.compare == 'duration'", ns = session$ns, shiny::p(help_text("duration.what")),
          shiny::p(class = "small text-muted fst-italic", help_text("duration.when_not"))),
        shiny::selectInput(session$ns("treat"), "Treatment strategy", choices = c(list("Choose a treatment" = ""), as.list(strategy_choices(s))),
          selected = st$treat %||% "", width = "100%"),
        # Active comparator (plan M7): no treatment, or a second strategy.
        shiny::conditionalPanel("input.compare == 'treatment'", ns = session$ns,
          shiny::selectInput(session$ns("control"), "Compare with",
            choices = c(list("No treatment" = "none"), as.list(strategy_choices(s))),
            selected = st$control %||% "none", width = "100%"),
          shiny::p(class = "small text-muted", help_text("strategy.control"))),
        shiny::conditionalPanel("input.compare == 'duration'", ns = session$ns, .duration_inputs(session$ns, st$duration %||% duration_defaults())),
        shiny::sliderInput(session$ns("grace"), "Grace period (days after admission)", min = 0, max = PE_GRACE_MAX,
          value = st$grace_days %||% PE_GRACE_DAYS, step = 1, width = "100%"),
        .by_compare(session$ns, "strategy.grace", "duration.grace"),
        shiny::numericInput(session$ns("new_user"), "New users: no treatment in this many days before admission",
          value = st$new_user_days %||% PE_NEW_USER_DAYS, min = 1, max = PE_LOOKBACK_DAYS * 5, step = 1, width = "320px"),
        .by_compare(session$ns, "strategy.new_user", "duration.new_user"),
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
        s$strategies$control <- if (.is_duration(s)) "none" else input$control %||% "none"
        s$strategies$grace_days <- as.integer(g)
        s$strategies$new_user_days <- as.integer(nu)
        s
      }, lib)
    })
    # Shorter vs. longer course (plan M8 part 3). The study keeps what is
    # typed, so a range that doesn't work can't be run by mistake.
    shiny::observeEvent(list(input$compare, input$short_min, input$short_max, input$long_min, input$long_max, input$gap, input$rx_days), {
      if (!tte() || is.null(input$compare)) return()
      d <- NULL
      if (identical(input$compare, "duration")) {
        d <- state$study$strategies$duration %||% duration_defaults()
        for (k in PE_DURATION_FIELDS) if (k %in% names(input)) {
          v <- input[[k]]
          # whole numbers as integers; anything else stays for the check to refuse
          d[[k]] <- if (is.null(v) || is.na(v)) NULL else if (v == round(v)) as.integer(v) else v
        }
      }
      .app_edit(state, function(s) {
        # back to comparing treatments: the menu still shows the comparison
        if (is.null(d) && .is_duration(s)) s$strategies$control <- input$control %||% "none"
        s$strategies$duration <- d
        s
      }, lib)
    })
    output$duration_msg <- shiny::renderUI({
      s <- state$study
      if (!.is_duration(s)) return(NULL)
      p <- .duration_problems(s, slib())
      if (length(p)) shiny::div(class = "alert alert-warning small", lapply(p, shiny::div))
    })
    course_study <- shiny::debounce(shiny::reactive({
      s <- state$study
      if (!.is_duration(s) || is.null(s$strategies$treat) || is.null(s$eligibility$index_codeset)) NULL else s
    }), 800)
    output$course <- shiny::renderUI({
      s <- course_study()
      if (is.null(s) || is.null(state$con) || !study_validate(.count_study(s), lib)$ok) return(NULL)
      r <- phi_handle_error(course_preview(state$con, s, lib), "course_preview", .app_log(state))
      if (!r$ok) return(shiny::div(class = "alert alert-warning", r$message))
      course_preview_ui(r$value, s)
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

# Help text that depends on what is compared.
.by_compare <- function(ns, treatment, duration) shiny::tagList(
  shiny::conditionalPanel("input.compare != 'duration'", ns = ns, shiny::p(class = "small text-muted", help_text(treatment))),
  shiny::conditionalPanel("input.compare == 'duration'", ns = ns, shiny::p(class = "small text-muted", help_text(duration))))

# The day ranges of a duration comparison, and how a course is counted.
PE_DURATION_FIELDS <- c("short_min", "short_max", "long_min", "long_max", "gap", "rx_days")
.duration_inputs <- function(ns, d) {
  num <- function(id, label, value, min = 1) shiny::numericInput(ns(id), label, value = value %||% NA, min = min, step = 1, width = "100%")
  shiny::tagList(
    bslib::layout_columns(col_widths = c(6, 6),
      shiny::div(shiny::strong("Shorter course"), num("short_min", "From (days)", d$short_min), num("short_max", "To (days)", d$short_max)),
      shiny::div(shiny::strong("Longer course"), num("long_min", "From (days)", d$long_min), num("long_max", "To (days; leave blank for no limit)", d$long_max))),
    shiny::uiOutput(ns("duration_msg")),
    shiny::uiOutput(ns("course")),
    bslib::accordion(open = FALSE, bslib::accordion_panel("How days are counted",
      shiny::p(class = "small", help_text("duration.counting")),
      num("gap", "Days without an order that don't end a course", d$gap, min = 0),
      num("rx_days", "Longest discharge prescription to count (days)", d$rx_days))),
    shiny::p(class = "small text-muted fst-italic mt-2", help_text("limits.duration")))
}

course_preview_ui <- function(p, study) {
  top <- max(p$days$patients, 1)
  shiny::div(class = "alert alert-primary small", id = "course_preview",
    lapply(course_preview_text(p, study), shiny::div),
    if (p$patients) shiny::tags$table(class = "mt-2", shiny::tags$caption(class = "small", "Patients by known days of treatment"),
      shiny::tags$tbody(lapply(seq_len(max(which(p$days$patients > 0))), function(i) shiny::tags$tr(
        shiny::tags$td(class = "pe-2 text-end text-nowrap", p$days$days[i]),
        shiny::tags$td(style = "width: 240px", shiny::div(style = sprintf("height: 10px; background: #0d6efd; width: %.0f%%", 100 * p$days$patients[i] / top))),
        shiny::tags$td(class = "ps-2", p$days$patients[i]))))),
    shiny::p(class = "mb-0 mt-1", help_text("duration.preview")))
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
