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
