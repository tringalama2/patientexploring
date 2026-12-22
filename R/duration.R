# Comparing a shorter with a longer course of one treatment (plan M8 part 3,
# design section 7): the choices, their words, and what the data can support.
# The course itself is counted in inst/sql/study/course.sql and the groups are
# compared in R/an_ccw.R.

# Choices kept in `strategies$duration`: two ranges of days (`long_max` left
# out when open), `gap` days that don't end a course, and the longest
# discharge prescription taken at its word. `hospital_only` is set by the run
# itself, never saved.
duration_defaults <- function() {
  list(short_min = 1L, short_max = 3L, long_min = 5L, gap = PE_COURSE_GAP, rx_days = PE_MAX_DISCHARGE_RX_DAYS)
}
.is_duration <- function(study) identical(study$pathway, "tte") && !is.null(study$strategies$duration)

.duration_plans <- function(study) {
  d <- study$strategies$duration
  list(short = as.numeric(c(d$short_min, d$short_max)), long = as.numeric(c(d$long_min, d$long_max %||% Inf)))
}

# "3 days or less", "5 days or more", "2 to 3 days"; "in hospital" when only
# hospital days are counted.
.duration_labels <- function(study) {
  one <- function(p) {
    x <- if (p[1] <= 1 && is.finite(p[2])) { if (p[2] == 1) "1 day" else sprintf("%d days or less", as.integer(p[2])) } else
      if (is.infinite(p[2])) sprintf("%d days or more", as.integer(p[1])) else
      if (p[1] == p[2]) .n_days(p[1]) else sprintf("%d to %d days", as.integer(p[1]), as.integer(p[2]))
    if (isTRUE(study$strategies$duration$hospital_only)) paste(x, "in hospital") else x
  }
  vapply(.duration_plans(study), one, "")
}

# Outcomes with a date the app can count from the day treatment started.
.has_event_date <- function(var) identical(var$template, "death_within")

#' Problems with a duration comparison, in words
#' @keywords internal
.duration_problems <- function(study, lib) {
  d <- study$strategies$duration
  whole <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x) && x == round(x)
  if (!is.list(d) || !whole(d$short_min) || !whole(d$short_max) || !whole(d$long_min) || !(is.null(d$long_max) || whole(d$long_max))) {
    return("Enter whole numbers of days for the shorter and the longer course.")
  }
  err <- character(0)
  if (d$short_min < 1 || d$short_min > d$short_max || (!is.null(d$long_max) && d$long_min > d$long_max)) {
    err <- c(err, "Each range of days must start at 1 or more, and its first number can't be above its second.")
  }
  if (d$short_max >= d$long_min) err <- c(err, "The two ranges of days overlap; the longer course must start after the shorter one ends.")
  if (!whole(d$gap) || d$gap < 0 || d$gap > 7) err <- c(err, "The gap that doesn't end a course must be 0 to 7 days.")
  if (!whole(d$rx_days) || d$rx_days < 1 || d$rx_days > PE_LOOKBACK_DAYS) {
    err <- c(err, sprintf("The longest discharge prescription must be 1 to %d days.", PE_LOOKBACK_DAYS))
  }
  if (.active_comparator(study)) err <- c(err, "A duration comparison has one treatment; clear the comparison treatment.")
  if (!identical(study$time_zero$anchor, "treatment_start")) err <- c(err, "A duration comparison starts on the day treatment starts.")
  ov <- lib[[study$outcome$variable %||% ""]]
  if (!is.null(ov)) {
    if (!.has_event_date(ov)) {
      err <- c(err, sprintf("%s can't be used to compare durations; choose death within 30 or 90 days.", ov$label))
    } else if (max(d$short_max, d$long_min, d$long_max %||% 0) >= timing_horizon(ov)) {
      err <- c(err, sprintf("The ranges of days must end before the %d-day follow-up does.", timing_horizon(ov)))
    }
  }
  err
}

# Days of follow-up a study needs after admission: a duration study starts the
# clock up to a grace period later.
.study_horizon <- function(study, var) {
  timing_horizon(var) + if (.is_duration(study)) as.integer(study$strategies$grace_days %||% 0L) else 0L
}

# The course and cohort SQL of a duration study.
.duration_sql <- function(study, med_match) {
  d <- study$strategies$duration
  list(
    course = .fill(.pe_sql("course", "study"), list(med_match = med_match, gap = as.integer(d$gap), rx_days = as.integer(d$rx_days),
      use_rx = if (isTRUE(d$hospital_only)) "false" else "true", home = PE_HOME_DISPOSITION_REGEX, not_home = PE_NOT_HOME_DISPOSITION_REGEX)),
    received = sprintf(paste0("-- received: only patients who started the treatment within the grace period.\n",
      "create or replace temp table s_units as\nselect u.* from s_units_nu u\n",
      "join s_course c using (unit_id)\nwhere c.start_day <= %d"), as.integer(study$strategies$grace_days)))
}
.DURATION_COLS <- c("c.start_day", "c.known_days", "c.reason as course_reason", "c.death_day", "c.hosp_known", "c.home_on_drug", "c.n_rx", "c.n_rx_ok")

# ---- Preview on screen 4 --------------------------------------------------

#' How long courses last, before anything is compared
#'
#' Course lengths and what isn't known about them; never the outcome.
#' @inheritParams build_analytic
#' @return a list: `patients`, `days` (tibble: days, patients; the longest
#'   lengths together), `unknown` (patients whose full length isn't known),
#'   `home_unusable` (too few discharge prescriptions have a usable end),
#'   `fits` (patients whose course fits each range)
#' @keywords internal
course_preview <- function(con, study, lib = lib_load()) {
  study <- .count_study(study)
  steps <- c("cand", "units", "units_all", "new_user", "course", "received", "at_risk_pre", "at_risk")
  d <- .with_study(con, study, lib, list(), steps = steps, collect = function(sql) DBI::dbGetQuery(con,
    "select c.unit_id, c.known_days, c.reason, null::integer as death_day, c.n_rx, c.n_rx_ok from s_units join s_course c using (unit_id)"))
  top <- PE_COURSE_PREVIEW_DAYS
  n <- tabulate(pmin(d$known_days, top), top)
  list(patients = nrow(d), days = tibble::tibble(days = c(as.character(seq_len(top - 1L)), paste(top, "or more")), patients = n),
    unknown = sum(d$reason == "unknown"), home_unusable = !.rx_usable(d),
    fits = if (nrow(d)) ccw_counts(d, .duration_plans(study), 10000, as.integer(study$strategies$duration$gap))$arms$n else c(0, 0))
}

#' The preview in words
#' @param p from [course_preview()]
#' @param study the study it was made for
#' @return character
#' @keywords internal
course_preview_text <- function(p, study) {
  if (!p$patients) return("No patients start this treatment within the grace period.")
  l <- .duration_labels(study)
  pct <- function(n) sprintf("%.0f%%", 100 * n / p$patients)
  c(sprintf("%s patients start this treatment within the grace period.", format(p$patients, big.mark = ",")),
    sprintf("Treated for %s: %s. Treated for %s: %s. Some fit neither (in between, or the length isn't known), and a few can fit both.", l[["short"]], pct(p$fits[1]), l[["long"]], pct(p$fits[2])),
    sprintf("For %s the full length isn't known, mostly because treatment may have gone on after discharge. They count up to the last day that is known.", pct(p$unknown)),
    if (p$home_unusable) sprintf("Fewer than %d%% of the discharge prescriptions have a usable end date, so the analysis will count hospital days only.", as.integer(100 * PE_MIN_RX_STOP_SHARE)))
}

# ---- Building and checking (runs while the study's tables exist) ----------

# The outcome counted from the day treatment starts. A recorded death with no
# usable day, or one dated before treatment, leaves the outcome unknown.
.duration_outcome <- function(data, study, lib) {
  v <- study$outcome$variable
  dead <- data$death_day <= timing_horizon(lib[[v]]) + 1L
  data[[v]] <- ifelse(is.na(data$death_day), ifelse(data[[v]] %in% TRUE, NA, FALSE), dead)
  data
}

# Is the last day of treatment in hospital known for enough patients? Names
# the drugs whose orders have no stop date, unless fewer than 11 patients had
# them (as in `.set_drug_checks()`).
.known_course_check <- function(con, study, data) {
  if (!nrow(data)) return(NULL)
  share <- mean(data$hosp_known)
  need <- as.integer(100 * PE_MIN_KNOWN_COURSE)
  if (share >= PE_MIN_KNOWN_COURSE) {
    return(.feas_row("known_course", round(100 * share), need, "pass",
      sprintf("The last day of treatment in hospital is known for at least %d%% of patients.", need)))
  }
  d <- DBI::dbGetQuery(con, sprintf(paste0(
    "select %s as drug, count(distinct m.patient_id)::double as n from s_units u join s_course c using (unit_id)\n",
    "join std_medication_orders m on m.patient_id = u.patient_id and m.medication_orders_encounter_id = u.encounter_id\n",
    "where not c.hosp_known and %s and upper(trim(m.medication_order_mode)) = 'INPATIENT'\n",
    "  and m.medication_order_end_date is null and m.medication_order_discontinued_date is null\n",
    "group by 1 order by n desc, drug"), .drug_expr("m"), .med_match_for(study, study$strategies$treat)))
  d$drug[d$n <= PE_SMALL_CELL_MAX] <- NA_character_
  .feas_row("known_course", round(100 * share), need, "hard_fail", paste0(
    sprintf("Fewer than %d%% of patients have a known last day of treatment in hospital, so durations can't be compared.", need),
    if (nrow(d)) sprintf(" Orders with no stop date: %s.", .shared_words(d$drug)) else ""))
}

# Discharge prescriptions for the treatment: do enough have a usable end?
.rx_usable <- function(data) {
  n <- sum(data$n_rx)
  n == 0 || sum(data$n_rx_ok) / n >= PE_MIN_RX_STOP_SHARE
}

# ---- Analysis --------------------------------------------------------------

# Complete cases and covariates ready for the weight models. Categories with
# fewer than PE_MIN_LEVEL_PER_ARM patients are combined, and covariates with
# one value left out, as for the other target trial analyses.
.duration_data <- function(d, study, lib) {
  p <- an_prepare(d, study, lib)
  x <- p$df
  need <- c(p$covariates[p$kinds[p$covariates] != "categorical"], p$outcome)
  x <- x[stats::complete.cases(x[, need, drop = FALSE]), , drop = FALSE]
  merged <- list()
  for (v in p$covariates[p$kinds[p$covariates] == "categorical"]) {
    if (!isTRUE(lib[[v]]$ordered)) {
      tab <- table(x[[v]])
      small <- names(tab)[tab < PE_MIN_LEVEL_PER_ARM]
      if (length(small)) {
        x[[v]][x[[v]] %in% small] <- PE_SMALL_GROUP_LABEL
        merged[[v]] <- small
      }
    }
    # the largest category first, as the reference
    x[[v]] <- factor(x[[v]], levels = names(sort(table(x[[v]]), decreasing = TRUE)))
  }
  for (v in p$covariates[p$kinds[p$covariates] == "binary"]) x[[v]] <- as.integer(x[[v]] %in% TRUE)
  constant <- p$covariates[vapply(p$covariates, function(v) length(unique(x[[v]])) < 2L, TRUE)]
  list(data = x, covs = as.data.frame(x)[setdiff(p$covariates, constant)], merged = merged, constant = constant,
    course = data.frame(unit_id = x$unit_id, known_days = x$known_days, reason = x$course_reason, death_day = x$death_day))
}

# Checks before anything is estimated. Messages quote limits, never counts.
.duration_feas <- function(d, counts, study, labels) {
  st <- study$strategies$duration
  n <- nrow(d)
  pct <- function(x) as.integer(100 * x)
  unk <- if (n) mean(d$course_reason == "unknown") else 0
  home <- if (n) mean(d$home_on_drug) else 0
  small <- !n || min(counts$arms$n) < PE_MIN_EXPOSED
  dead <- counts$arms$events
  rbind(
    if (isTRUE(st$hospital_only)) .feas_row("discharge_rx", 0, pct(PE_MIN_RX_STOP_SHARE), "soft_fail", sprintf(paste(
      "Fewer than %d%% of the discharge prescriptions for the treatment have an end date within %d days, so only hospital days are counted.",
      "The question is now about days of treatment in hospital."), pct(PE_MIN_RX_STOP_SHARE), as.integer(st$rx_days))),
    if (isTRUE(st$hospital_only)) .feas_row("home_on_drug", round(100 * home), pct(PE_MAX_HOME_ON_DRUG),
      if (home > PE_MAX_HOME_ON_DRUG) "hard_fail" else "pass",
      if (home > PE_MAX_HOME_ON_DRUG) sprintf("More than %d%% of patients went home still on the treatment, so too few courses are seen to the end.", pct(PE_MAX_HOME_ON_DRUG)) else
        sprintf("No more than %d%% of patients went home still on the treatment.", pct(PE_MAX_HOME_ON_DRUG))),
    .feas_row("unknown_course", round(100 * unk), pct(1 - PE_MIN_KNOWN_COURSE), if (unk > 1 - PE_MIN_KNOWN_COURSE) "soft_fail" else "pass",
      if (unk > 1 - PE_MIN_KNOWN_COURSE) sprintf(paste("For more than %d%% of patients the full length of treatment isn't known, mostly because it may have gone on after discharge.",
        "They count only up to the last day that is known."), pct(1 - PE_MIN_KNOWN_COURSE)) else
        sprintf("The full length of treatment is known for at least %d%% of patients.", pct(PE_MIN_KNOWN_COURSE))),
    .feas_row("followed", if (n) min(counts$arms$n) else 0, PE_MIN_EXPOSED, if (small) "hard_fail" else "pass",
      if (small) sprintf("Fewer than %d patients had a course that fits at least one of the two groups (%s); each needs %d or more. Try different ranges of days.",
        PE_MIN_EXPOSED, .fmt_list(unname(labels)), PE_MIN_EXPOSED) else
        sprintf("At least %d patients had a course that fits each group.", PE_MIN_EXPOSED)),
    .feas_row("events", counts$events, PE_MIN_EVENTS, if (counts$events < PE_MIN_EVENTS) "hard_fail" else "pass",
      if (counts$events < PE_MIN_EVENTS) sprintf("Fewer than %d patients had the outcome; at least %d are needed for a reliable estimate.", PE_MIN_EVENTS, PE_MIN_EVENTS) else
        sprintf("At least %d patients had the outcome.", PE_MIN_EVENTS)),
    if (!small && any(dead == 0 | dead == counts$arms$n)) .feas_row("zero_events", 0, 1, "hard_fail",
      "One of the groups has no patients with the outcome (or no patients without it), so risks can't be compared.")
  )
}

.duration_weight_feas <- function(e) {
  rbind(
    .feas_row("max_weight", round(e$weights$max, 1), PE_MAX_STAB_WEIGHT, if (e$weights$max > PE_MAX_STAB_WEIGHT) "soft_fail" else "pass",
      if (e$weights$max > PE_MAX_STAB_WEIGHT) sprintf("Some patients get a weight over %d before the largest are cut off, so a few patients could drive the result; check the weight plot.",
        as.integer(PE_MAX_STAB_WEIGHT)) else sprintf("No weight is over %d.", as.integer(PE_MAX_STAB_WEIGHT))),
    if (e$weights$warned) .feas_row("weight_model", 0, 1, "soft_fail",
      "Some patients were almost certain to stay in, or leave, a group given their covariates, so the weights may be unstable. Try fewer covariates."),
    if (e$failed > 0) .feas_row("resamples", e$failed, 0, "soft_fail",
      "Some resamples gave no estimate and were left out, so the confidence intervals may be too narrow.")
  )
}

.analyse_duration <- function(b, study, lib, known_washout = FALSE, reps = PE_CCW_REPS, progress = NULL) {
  d <- b$data
  if (known_washout) d <- d[d$washout_covered %in% TRUE, , drop = FALSE]
  x <- .duration_data(d, study, lib)
  plans <- .duration_plans(study)
  gap <- as.integer(study$strategies$duration$gap)
  h <- timing_horizon(lib[[study$outcome$variable]])
  labels <- .duration_labels(study)
  counts <- ccw_counts(x$course, plans, h, gap)
  feas <- rbind(b$checks, .duration_feas(x$data, counts, study, labels))
  e <- NULL
  if (pe_feasible(feas)) {
    e <- tryCatch(ccw_effect(x$course, x$covs, plans, h, gap, reps = reps, progress = progress), error = function(e) NULL)
    feas <- rbind(feas, if (is.null(e)) .feas_row("effect", 0, 1, "hard_fail",
      "The risks could not be estimated from the weighted data; try fewer or different covariates.") else .duration_weight_feas(e))
  }
  named <- function(z) { z$arm <- unname(labels[z$arm]); z }
  if (!is.null(e)) for (k in c("risks", "curve")) e[[k]] <- named(e[[k]])
  if (!is.null(e)) e$weights$arm <- unname(labels[e$weights$arm])
  q <- if (nrow(x$course)) stats::quantile(x$course$known_days, c(0.5, 0.25, 0.75), names = FALSE) else rep(NA_real_, 3)
  list(data = d, feasibility = feas, effect = e, arms = named(counts$arms), censored = named(counts$censored),
    n = nrow(x$course), events = counts$events, days = q, merged = x$merged, constant = x$constant)
}

.duration_plots <- function(e) {
  if (is.null(e)) return(list())
  lv <- unique(e$curve$arm)
  start <- data.frame(arm = lv, day = 0, risk = 0)
  curve <- rbind(start, e$curve[c("arm", "day", "risk")])
  curve$arm <- factor(curve$arm, lv)
  w <- data.frame(arm = factor(e$weights$arm, lv), w = e$weights$values)
  # Densities, not histograms: a bar can hold 1 to 10 patients.
  cols <- c("#1B9E77", "#D95F02")
  list(
    risk_curve = ggplot2::ggplot(curve, ggplot2::aes(x = .data$day, y = 100 * .data$risk, colour = .data$arm, linetype = .data$arm)) +
      ggplot2::geom_step(linewidth = 0.9) +
      ggplot2::scale_colour_manual(values = cols, name = NULL) + ggplot2::scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
      ggplot2::scale_y_continuous(limits = c(0, NA)) +
      ggplot2::labs(x = "Days since treatment started", y = "Weighted risk of death (%)") +
      ggplot2::theme_minimal(base_size = 11) + ggplot2::theme(legend.position = "bottom"),
    weights = ggplot2::ggplot(w, ggplot2::aes(x = .data$w, fill = .data$arm)) + ggplot2::geom_density(alpha = 0.5, colour = NA) +
      ggplot2::scale_fill_manual(values = cols, name = NULL) + ggplot2::labs(x = "Weight", y = "Density") +
      ggplot2::theme_minimal(base_size = 11) + ggplot2::theme(legend.position = "bottom")
  )
}

PE_SENS_HOSPITAL <- "Hospital days only"
.sens_gap <- function(g) if (g) sprintf("A gap of up to %s allowed within a course", .n_days(g)) else "No gap allowed within a course"

# A pathway B study that compares durations (plan M8 task 14).
.run_duration <- function(con, study, lib, reps = PE_CCW_REPS, progress = NULL) {
  with_choice <- function(s, ...) { s$strategies$duration <- utils::modifyList(s$strategies$duration, list(...)); s }
  used <- study
  b <- build_analytic(con, used, lib)
  fallback <- !.rx_usable(b$data)
  if (fallback) { # hospital days only (design section 7)
    used <- with_choice(study, hospital_only = TRUE)
    b <- build_analytic(con, used, lib)
  }
  # the second analyses: what to run, and what to call it
  rule_text <- function(s) paste(if (identical(s$eligibility$dx_position, "principal")) "Principal diagnosis" else "Coded and present on admission", "cohort")
  other <- .other_rule(used)
  again <- c(
    list(list(study = other, text = rule_text(other))),
    lapply(setdiff(c(0L, 2L), as.integer(used$strategies$duration$gap)), function(g) list(study = with_choice(used, gap = g), text = .sens_gap(g))),
    if (!fallback && sum(b$data$n_rx) > 0) list(list(study = with_choice(used, hospital_only = TRUE), text = PE_SENS_HOSPITAL)),
    if (nrow(b$data) && any(!(b$data$washout_covered %in% TRUE))) list(list(study = used, known = TRUE,
      text = sprintf("Only patients with medication history covering the %d-day washout", as.integer(study$strategies$new_user_days)))))
  k <- length(again) + 1L
  step <- function(i) if (!is.null(progress)) function(share) progress((i - 1 + share) / k)
  main <- .analyse_duration(b, used, lib, reps = reps, progress = step(1L))
  rows <- lapply(seq_along(again), function(i) {
    a <- again[[i]]
    r <- tryCatch(.analyse_duration(if (isTRUE(a$known)) b else build_analytic(con, a$study, lib), a$study, lib, isTRUE(a$known),
      min(reps, PE_CCW_REPS_SENS), step(i + 1L)), error = function(e) list(effect = NULL, n = NA_real_, events = NA_real_, arms = data.frame(n = NA_real_, events = NA_real_)))
    .sens_tte_row(r, "Sensitivity", a$text)
  })
  flow <- b$flow
  flow <- rbind(flow, tibble::tibble(step_order = max(flow$step_order) + 1L, step = "Outcome and covariates recorded (analysed)",
    n_units = as.double(main$n), n_patients = as.double(main$n), reason = "Outcome or a covariate not recorded")[names(flow)])
  cs <- .codesets_for(study)
  effect <- main$effect %||% list(risks = NULL, reason = "Not run: a feasibility check failed.")
  effect$arms <- main$arms
  effect$censored <- main$censored
  effect$weights <- NULL # one per patient: only the figure needs them
  effect$deaths <- sum(main$data[[study$outcome$variable]] %in% TRUE) # as in Table 1
  results <- list(
    study = study, used_study = used, fallback = fallback,
    flow = flow, flow_groups = NULL,
    table1 = an_table1(main$data, used, lib),
    effect = effect, course_days = main$days,
    plots = .duration_plots(main$effect),
    model = NULL,
    feasibility = main$feasibility,
    sensitivity = do.call(rbind, c(list(.sens_tte_row(main, "Main", rule_text(used))), rows)),
    protocol = out_protocol_table(used, lib),
    codesets = cs[cs$id %in% .study_codesets(study, lib), c("id", "title", "version", "draft")],
    definitions = study_definitions_table(con, study),
    sql = b$sql, warnings = character(0), merged = main$merged, constant = main$constant
  )
  results$methods <- out_methods(used, lib, results)
  structure(results, class = "pe_results")
}
