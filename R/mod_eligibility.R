# Screen 2: who is in the study (design spec 6, Fourati component 1). Every
# change re-counts the cohort, debounced by 500 ms (dev spec 5.4). The count is
# exact on screen; only exports suppress small cells.

# A study the engine can count before an exposure or outcome is chosen. The
# units step doesn't depend on them; in-hospital death has no follow-up
# window, so the count covers the whole enrollment window until the resident
# picks an outcome that shortens it.
# The live count needs only cohort steps, so it fills stand-ins for the rest.
# Pathway B has no exposure; before a treatment is chosen it counts the
# eligible index admissions, after that the new users among them.
.count_study <- function(study) {
  # a duration study needs an outcome with a date (plan M8 part 3)
  study$outcome$variable <- study$outcome$variable %||% if (.is_duration(study)) "death_30d" else "inhospital_death"
  study$covariates <- list()
  study$describe <- list()
  if (identical(study$pathway, "tte")) {
    if (!is.null(study$strategies$treat)) return(study)
    study$pathway <- "association"
    study$strategies <- NULL
    study$analysis <- NULL
    study$unit <- "index_admission"
  }
  study$exposure$variable <- study$exposure$variable %||% "admission_year"
  study
}

.index_choices <- function(study) {
  cs <- .codesets_for(study)
  cs <- cs[cs$role %in% c("condition", "custom"), ]
  stats::setNames(cs$id, ifelse(cs$role == "custom", paste0(cs$title, " (your list)"), cs$title))
}

mod_eligibility_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("unit_ui")),
    shiny::selectInput(ns("index_set"), "Qualifying diagnosis", choices = c("Choose a qualifying diagnosis" = ""), width = "100%"),
    shiny::p(class = "small text-muted", help_text("elig.index")),
    bslib::accordion(open = FALSE,
      bslib::accordion_panel("Make a custom code set", mod_codepicker_ui(ns("pick_index")))),
    shiny::radioButtons(ns("dx_position"), "The condition must be",
      choiceNames = c("Coded and present on admission (any position)", "The principal diagnosis"),
      choiceValues = c("poa_any", "principal"), width = "100%"),
    shiny::p(class = "small text-muted", help_text("elig.dx_position")),
    shiny::p(class = "small text-muted fst-italic", help_text("limits.principal")),
    shiny::checkboxInput(ns("include_observation"), "Include observation stays", FALSE),
    shiny::div(class = "d-flex gap-3",
      shiny::numericInput(ns("age_min"), "Youngest age", 18, min = 0, max = PE_AGE_CAP, step = 1, width = "150px"),
      shiny::numericInput(ns("age_max"), "Oldest age (blank = no limit)", NA, min = 0, max = PE_AGE_CAP, step = 1, width = "220px")),
    shiny::radioButtons(ns("icu_admission"), "ICU admission (the unit the stay was admitted to)",
      choiceNames = c("Keep all stays", "Only stays admitted to the ICU", "Leave out stays admitted to the ICU"),
      choiceValues = c("any", "icu_only", "no_icu"), inline = TRUE, width = "100%"),
    shiny::radioButtons(ns("admission_types"), "Type of admission",
      choiceNames = c("Keep all admissions", "Leave out elective admissions"),
      choiceValues = c("all", "nonelective"), inline = TRUE, width = "100%"),
    shiny::p(class = "small text-muted", help_text("elig.admission_types")),
    shiny::selectizeInput(ns("exclusions"), "Leave out admissions with (present on admission)", choices = NULL,
      multiple = TRUE, width = "100%", options = list(placeholder = "No exclusions")),
    bslib::accordion(open = FALSE,
      bslib::accordion_panel("Make a custom exclusion code set", mod_codepicker_ui(ns("pick_excl")))),
    shiny::uiOutput(ns("defs_ui")),
    .builder_panel(ns, "build", "eligibility", "Keep or leave out admissions by a lab, a medication or a combination"),
    shiny::p(class = "small mt-2 mb-0", shiny::strong(shiny::textOutput(ns("window"), inline = TRUE))),
    shiny::p(class = "small text-muted", help_text("elig.window")),
    shiny::uiOutput(ns("count"))
  )
}

mod_eligibility_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    mod_codepicker_server("pick_index", state, "index")
    mod_codepicker_server("pick_excl", state, "exclusion")
    mod_builder_server("build", state, "eligibility")
    # Only a real change touches the study (and clears old results).
    edit <- function(f) {
      s <- state$study
      s2 <- f(s)
      if (identical(s2, s)) return(invisible(FALSE))
      state$study <- s2
      state$results <- NULL
      invisible(TRUE)
    }

    # Pathway B uses the first qualifying admission only (design spec 5), so
    # the unit choice is shown for pathway A alone.
    output$unit_ui <- shiny::renderUI({
      if (identical(state$study$pathway, "tte")) {
        return(shiny::p(class = "small", shiny::strong("Admissions: "), help_text("elig.unit_tte")))
      }
      shiny::tagList(
        shiny::radioButtons(session$ns("unit"), "Which admissions count?",
          choiceNames = c("Each patient's first qualifying admission (one row per patient)",
            "Every qualifying admission (like the National Inpatient Sample)"),
          choiceValues = c("index_admission", "all_admissions"), selected = shiny::isolate(state$study$unit), width = "100%"),
        shiny::p(class = "small text-muted", help_text("elig.unit")))
    })
    # study -> inputs (new study opened, custom list added)
    # Only a changed list of choices updates the dropdowns: updating them on
    # every edit closed the exclusion dropdown after each pick (Steve,
    # 2026-12-21).
    choices <- shiny::reactiveVal(NULL)
    shiny::observe({
      ch <- .index_choices(state$study)
      if (!identical(ch, shiny::isolate(choices()))) choices(ch)
    })
    shiny::observe({
      e <- shiny::isolate(state$study$eligibility)
      shiny::updateSelectInput(session, "index_set", choices = c("Choose a condition" = "", choices()), selected = e$index_codeset %||% "")
      shiny::updateSelectizeInput(session, "exclusions", choices = choices(), selected = as.character(unlist(e$exclusions)))
    })
    shiny::observeEvent(state$study_rev, {
      s <- state$study
      e <- s$eligibility
      shiny::updateRadioButtons(session, "unit", selected = s$unit)
      shiny::updateRadioButtons(session, "dx_position", selected = e$dx_position)
      shiny::updateCheckboxInput(session, "include_observation", value = isTRUE(e$include_observation))
      shiny::updateNumericInput(session, "age_min", value = e$age_min %||% NA)
      shiny::updateNumericInput(session, "age_max", value = e$age_max %||% NA)
      shiny::updateRadioButtons(session, "icu_admission", selected = e$icu_admission %||% "any")
      shiny::updateRadioButtons(session, "admission_types", selected = e$admission_types %||% "all")
    }, ignoreInit = TRUE)

    # inputs -> study
    shiny::observeEvent(input$unit, if (!identical(state$study$pathway, "tte")) edit(function(s) { s$unit <- input$unit; s }))
    shiny::observeEvent(input$index_set, {
      v <- input$index_set
      edit(function(s) { s$eligibility$index_codeset <- if (nzchar(v)) v else NULL; s })
    })
    shiny::observeEvent(input$dx_position, edit(function(s) { s$eligibility$dx_position <- input$dx_position; s }))
    shiny::observeEvent(input$include_observation, edit(function(s) { s$eligibility$include_observation <- isTRUE(input$include_observation); s }))
    age <- function(x) if (is.null(x) || is.na(x)) NULL else x
    shiny::observeEvent(input$age_min, edit(function(s) { s$eligibility$age_min <- age(input$age_min); s }))
    shiny::observeEvent(input$age_max, edit(function(s) { s$eligibility$age_max <- age(input$age_max); s }))
    shiny::observeEvent(input$icu_admission, edit(function(s) { s$eligibility$icu_admission <- input$icu_admission; s }))
    shiny::observeEvent(input$admission_types, edit(function(s) { s$eligibility$admission_types <- input$admission_types; s }))
    shiny::observeEvent(input$exclusions, edit(function(s) { s$eligibility$exclusions <- as.list(input$exclusions %||% character(0)); s }),
      ignoreNULL = FALSE)

    # Definitions the investigator built (plan M8 part 2). Redrawn only when
    # the definitions or their use changed elsewhere, not on each pick here.
    # `draw` makes every redraw count, even back to what was shown before.
    defs <- shiny::reactiveVal(NULL)
    shiny::observe({
      s <- state$study
      x <- list(choices = study_definitions(s, "eligibility"), require = as.character(unlist(s$eligibility$require_vars)),
        exclude = as.character(unlist(s$eligibility$exclude_vars)))
      now <- shiny::isolate(defs())
      here <- shiny::isolate(list(as.character(input$require_vars), as.character(input$exclude_vars)))
      if (is.null(now) || !identical(x$choices, now$choices) || !identical(list(x$require, x$exclude), here)) {
        defs(c(x, list(draw = (now$draw %||% 0) + 1)))
      }
    })
    output$defs_ui <- shiny::renderUI({
      d <- defs()
      if (!length(d$choices)) return(NULL)
      pick <- function(id, label, sel) shiny::selectizeInput(session$ns(id), label, choices = d$choices, selected = sel, multiple = TRUE,
        width = "100%", options = list(placeholder = "None"))
      shiny::div(`data-draw` = d$draw,
        pick("require_vars", "Keep only admissions with (your definitions)", d$require),
        pick("exclude_vars", "Leave out admissions with (your definitions)", d$exclude),
        shiny::p(class = "small text-muted", help_text("elig.definitions")))
    })
    set_defs <- function(k) function(s) {
      s$eligibility[[k]] <- as.list(input[[k]] %||% character(0))
      s
    }
    for (k in c("require_vars", "exclude_vars")) local({
      k <- k
      shiny::observeEvent(input[[k]], if (!identical(as.character(input[[k]]), as.character(unlist(state$study$eligibility[[k]])))) edit(set_defs(k)),
        ignoreNULL = FALSE, ignoreInit = TRUE)
    })

    # live count
    count_message <- shiny::reactiveVal(NULL)
    elig <- shiny::debounce(shiny::reactive(list(state$study$eligibility, state$study$unit, state$study$outcome$variable,
      state$study$custom_codesets, state$study$custom_variables)), 500)
    shiny::observe({
      elig()
      s <- shiny::isolate(state$study)
      con <- shiny::isolate(state$con)
      if (is.null(con) || is.null(s$eligibility$index_codeset)) {
        state$count <- NULL
        count_message(NULL)
        return()
      }
      cs <- .count_study(s)
      v <- study_validate(cs, lib)
      if (!v$ok) {
        state$count <- NULL
        count_message(paste(v$errors, collapse = " "))
        return()
      }
      r <- phi_handle_error(count_units(con, cs, lib), "eligibility", .app_log(state))
      state$count <- if (r$ok) r$value else NULL
      count_message(if (r$ok) NULL else r$message)
    })
    output$window <- shiny::renderText(enrollment_window_text(state$study, lib))
    output$count <- shiny::renderUI({
      if (!is.null(count_message())) return(shiny::div(class = "alert alert-warning", count_message()))
      n <- state$count
      if (is.null(n)) return(NULL)
      shiny::div(class = "alert alert-primary",
        shiny::strong(sprintf("%s admissions (%s patients)", format(n[["units"]], big.mark = ","), format(n[["patients"]], big.mark = ","))),
        " meet these rules. This is your study population (P).",
        shiny::p(class = "small mb-0 mt-1", help_text("pico.population")),
        if (n[["units"]] == 0) shiny::p(class = "mb-0", help_text("elig.empty")))
    })
  })
}

.fmt_date_long <- function(d) paste0(format(d, "%B "), as.integer(format(d, "%d")), format(d, ", %Y"))

#' The study's enrollment window in words (screen 2)
#'
#' Time zero runs from PE_ENROLL_START to PE_DATA_END minus the outcome's
#' follow-up period, the same bounds the compiled study uses.
#' @keywords internal
enrollment_window_text <- function(study, lib) {
  lib <- lib_for_study(study, lib)
  start <- .fmt_date_long(PE_ENROLL_START)
  end <- .fmt_date_long(PE_DATA_END)
  ov <- lib[[study$outcome$variable %||% ""]]
  if (is.null(ov)) {
    return(sprintf("Enrollment window: %s to %s, minus the follow-up period of the outcome you choose in step 5.", start, end))
  }
  h <- timing_horizon(ov)
  lab <- .text_label(ov$label)
  if (identical(ov$anchor %||% "t0", "discharge")) {
    return(sprintf("Enrollment window: %s to %s; the admission must also end at least %d days before %s so %s can be followed.",
      start, end, h, end, tolower(lab)))
  }
  if (h == 0L) return(sprintf("Enrollment window: %s to %s (%s is followed to discharge).", start, end, tolower(lab)))
  sprintf("Enrollment window: %s to %s (the data end, %s, minus the %d-day follow-up of %s).",
    start, .fmt_date_long(timing_t0_bounds(h)[2]), end, h, tolower(lab))
}
