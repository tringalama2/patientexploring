# Screen 7: check and run (design spec 6, Fourati components 6 and 7). Pathway
# A has nothing to pick here: the screen summarises the study, refuses one with
# problems, runs it, and shows the feasibility checks (hard failures block the
# regression, soft ones are flagged in the output).
#
# The run happens in the app's own R process, not a worker: the DuckDB file
# takes one writer at a time and the app already holds it, and a pathway A run
# takes seconds even on the full-size synthetic export (spike: Table 1 on 50k
# in 3 s).

.status_badge <- function(s) {
  switch(s,
    pass = shiny::span(class = "badge text-bg-success", "OK"),
    soft_fail = shiny::span(class = "badge text-bg-warning", "Check"),
    hard_fail = shiny::span(class = "badge text-bg-danger", "Blocks the model"),
    shiny::span(class = "badge text-bg-secondary", s))
}

.study_summary <- function(study, lib) {
  lib <- lib_for_study(study, lib)
  cs <- .codesets_for(study)
  lab <- function(id) lib[[id]]$label %||% id
  e <- study$eligibility
  shiny::tags$dl(class = "row small",
    shiny::tags$dt(class = "col-sm-4", "Admissions"), shiny::tags$dd(class = "col-sm-8",
      if (identical(study$unit, "all_admissions")) "Every qualifying admission" else "First qualifying admission per patient"),
    shiny::tags$dt(class = "col-sm-4", "Qualifying diagnosis"), shiny::tags$dd(class = "col-sm-8",
      sprintf("%s, %s%s", cs$title[match(e$index_codeset %||% "", cs$id)] %||% "not chosen",
        if (identical(e$dx_position, "principal")) "principal diagnosis" else "coded and present on admission",
        if (identical(e$admission_types, "nonelective")) "; elective admissions left out" else "")),
    if (length(.elig_vars(study))) shiny::tagList(
      shiny::tags$dt(class = "col-sm-4", "Also"), shiny::tags$dd(class = "col-sm-8", .uc_first(.elig_words(study, lib)))),
    if (.is_duration(study)) {
      l <- .duration_labels(study)
      shiny::tagList(
        shiny::tags$dt(class = "col-sm-4", "Durations"), shiny::tags$dd(class = "col-sm-8", if (is.null(study$strategies$treat)) "treatment not chosen" else
          sprintf("%s for %s vs. %s, started within %s of admission (new users: none in the %d days before)", .strategy_label(study), l[["short"]], l[["long"]],
            .n_days(study$strategies$grace_days), as.integer(study$strategies$new_user_days))),
        shiny::tags$dt(class = "col-sm-4", "Estimand"), shiny::tags$dd(class = "col-sm-8",
          "Effect of following each duration (per protocol), by cloning, censoring and weighting"))
    } else if (identical(study$pathway, "tte")) {
      st <- study$strategies
      shiny::tagList(
        shiny::tags$dt(class = "col-sm-4", "Strategies"), shiny::tags$dd(class = "col-sm-8",
          if (is.null(st$treat)) "treatment not chosen" else
            sprintf("%s vs. %s, %s (new users: none in the %d days before)", .strategy_label(study), .lc_first(.control_label(study)),
              if (.tz_discharge(study)) "during the stay or at discharge" else paste("within", .n_days(st$grace_days), "of admission"),
              as.integer(st$new_user_days))),
        shiny::tags$dt(class = "col-sm-4", "Estimand"), shiny::tags$dd(class = "col-sm-8",
          "Average treatment effect, intention to treat; stabilized inverse probability of treatment weights"))
    } else {
      shiny::tagList(shiny::tags$dt(class = "col-sm-4", "Exposure"), shiny::tags$dd(class = "col-sm-8", lab(study$exposure$variable %||% "not chosen")))
    },
    shiny::tags$dt(class = "col-sm-4", "Outcome"), shiny::tags$dd(class = "col-sm-8", lab(study$outcome$variable %||% "not chosen")),
    shiny::tags$dt(class = "col-sm-4", "Adjusted for"), shiny::tags$dd(class = "col-sm-8",
      if (length(study$covariates)) paste(vapply(unlist(study$covariates), lab, ""), collapse = ", ") else "nothing"))
}

mod_analysis_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("what")),
    shiny::uiOutput(ns("summary")),
    shiny::uiOutput(ns("extras")),
    shiny::uiOutput(ns("problems")),
    shiny::actionButton(ns("run"), "Run the analysis", class = "btn-primary"),
    shiny::uiOutput(ns("run_msg")),
    shiny::uiOutput(ns("feasibility"))
  )
}

mod_analysis_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    lib <- lib_load()
    run_msg <- shiny::reactiveVal(NULL)
    problems <- shiny::reactive(study_validate(state$study, lib)$errors)
    output$summary <- shiny::renderUI(.study_summary(state$study, lib))
    output$what <- shiny::renderUI(shiny::p(help_text(if (.is_duration(state$study)) "analysis.duration" else if (identical(state$study$pathway, "tte")) "analysis.tte" else "analysis.what")))
    # Optional reports (plan M6), each shown only where it applies.
    offers <- shiny::reactive(c(
      if (!identical(state$study$pathway, "tte") && identical(state$study$outcome$variable, "los")) "mean_difference",
      if (!identical(state$study$pathway, "tte") && identical(state$study$exposure$variable, "admission_year")) "trend"))
    output$extras <- shiny::renderUI({
      state$study_rev
      labels <- c(mean_difference = "Also report the difference in average length of stay, in days",
        trend = "Add a p for trend across admission years to Table 1 (yes/no rows)")
      rep <- shiny::isolate(state$study$report)
      lapply(offers(), function(k) shiny::checkboxInput(session$ns(k), labels[[k]], isTRUE(rep[[k]]), width = "100%"))
    })
    lapply(c("mean_difference", "trend"), function(k) shiny::observeEvent(input[[k]], {
      if (identical(isTRUE(state$study$report[[k]]), isTRUE(input[[k]]))) return()
      s <- state$study
      s$report[[k]] <- isTRUE(input[[k]])
      state$study <- s
      state$results <- NULL
    }))
    output$problems <- shiny::renderUI({
      p <- problems()
      if (!length(p)) return(NULL)
      shiny::div(class = "alert alert-warning", shiny::strong("Fix these first:"), shiny::tags$ul(lapply(p, shiny::tags$li)))
    })
    shiny::observeEvent(input$run, {
      if (length(problems())) return()
      if (is.null(state$con)) return(run_msg("Load the data on the first screen, then run the analysis."))
      dur <- .is_duration(state$study)
      r <- shiny::withProgress(message = "Running the analysis", value = if (dur) 0 else 0.3,
        detail = if (dur) "Resampling patients for the confidence intervals; this usually takes a minute or two, and longer with thousands of patients.",
        phi_handle_error(pe_run_study(state$con, state$study, lib, progress = if (dur) shiny::setProgress), "analysis", .app_log(state)))
      if (r$ok) {
        state$results <- r$value
        run_msg(NULL)
      } else {
        state$results <- NULL
        run_msg(r$message)
      }
    })
    output$run_msg <- shiny::renderUI(if (!is.null(run_msg())) shiny::div(class = "alert alert-danger mt-2", run_msg()))
    output$feasibility <- shiny::renderUI({
      f <- state$results$feasibility
      if (is.null(f)) return(NULL)
      shiny::tagList(
        shiny::h5(class = "mt-3", "Feasibility checks"),
        shiny::tags$table(class = "table table-sm",
          shiny::tags$tbody(lapply(seq_len(nrow(f)), function(i) shiny::tags$tr(
            shiny::tags$td(.status_badge(f$status[i])), shiny::tags$td(f$message[i]))))),
        if (pe_feasible(f)) shiny::p(class = "text-success", help_text("analysis.done")) else
          shiny::p(class = "text-danger", help_text("analysis.blocked"))
      )
    })
  })
}
