# The time-zero picture (design spec 6, screen 3), styled after Fourati et al.
# 2026 Fig 2: when covariates are measured, time zero, the index stay and the
# outcome window, on one line. Schematic, not to scale.

#' Draw the study timeline
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @return a ggplot
#' @keywords internal
timeline_plot <- function(study, lib) {
  lib <- lib_for_study(study, lib)
  ov <- if (is.null(study$outcome$variable)) NULL else lib[[study$outcome$variable]]
  stay_end <- 60 # schematic discharge position
  bars <- data.frame(
    row = c(3, 2), start = c(-120, 0), end = c(0, stay_end),
    label = c(sprintf("Covariates: %d days before admission, plus conditions present on admission", PE_LOOKBACK_DAYS),
      "Index admission (time zero to discharge)"),
    fill = c("#8DA0CB", "#66C2A5")
  )
  if (!is.null(ov)) {
    h <- timing_horizon(ov)
    disch <- identical(ov$anchor %||% "t0", "discharge")
    out <- if (h == 0) c(0, stay_end) else if (disch) c(stay_end, stay_end + 80) else c(0, 140)
    lab <- if (h == 0) sprintf("Outcome: %s (during the stay)", ov$label) else
      sprintf("Outcome: %s (%d days from %s)", ov$label, h, if (disch) "discharge" else if (.is_duration(study)) "the start of treatment" else "admission")
    bars <- rbind(bars, data.frame(row = 1, start = out[1], end = out[2], label = lab, fill = "#FC8D62"))
  }
  # Time zero at discharge (plan M7): the stay is the treatment window.
  tz_d <- identical(study$pathway, "tte") && .tz_discharge(study)
  if (tz_d) bars$label[2] <- "Index admission (treatment window: admission to discharge)"
  # Comparing durations (plan M8 part 3): the day treatment starts.
  dur <- .is_duration(study)
  if (dur) {
    bars$label[2] <- "Index admission (treatment starts within the grace period)"
    if (nrow(bars) > 2L) bars[3L, c("start", "end")] <- bars[3L, c("start", "end")] + 12
  }
  tz_x <- if (tz_d) stay_end else if (dur) 12 else 0
  ggplot2::ggplot(bars) +
    ggplot2::geom_rect(ggplot2::aes(xmin = .data$start, xmax = .data$end, ymin = .data$row - 0.3, ymax = .data$row + 0.3, fill = .data$fill)) +
    ggplot2::geom_text(ggplot2::aes(x = .data$start, y = .data$row + 0.45, label = .data$label), hjust = 0, size = 3.5) +
    ggplot2::geom_vline(xintercept = tz_x, linewidth = 1) +
    ggplot2::annotate("text", x = tz_x * dur, y = 0.35, label = if (tz_d) "Admission" else if (dur) "Time zero: treatment starts" else "Time zero: admission date",
      fontface = if (tz_d) "plain" else "bold", size = if (tz_d) 3.2 else 3.5, hjust = if (dur) 0.85 else 0.5) +
    ggplot2::annotate("text", x = stay_end, y = 0.35, hjust = if (dur) 0 else 0.5, label = if (tz_d) "Time zero: discharge date" else "Discharge",
      fontface = if (tz_d) "bold" else "plain", size = if (tz_d) 3.5 else 3.2) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_y_continuous(limits = c(0.2, 3.8)) +
    ggplot2::scale_x_continuous(limits = c(-130, 230)) +
    ggplot2::theme_void()
}
