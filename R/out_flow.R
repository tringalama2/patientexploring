# Cohort flow diagram (design spec 7.1; dev spec 8): one box per step with
# arrows down and the number excluded beside each arrow. ggplot2 only.

#' Draw the cohort flow diagram
#' @param flow `build_analytic()$flow`, or [out_suppress_flow()] output for export
#' @return a ggplot
#' @keywords internal
out_flow <- function(flow) {
  f <- flow[order(flow$step_order), ]
  k <- nrow(f)
  fmt <- function(x) ifelse(is.na(x), "<11", format(x, big.mark = ",", trim = TRUE))
  boxes <- data.frame(
    x = 0, y = rev(seq_len(k)) * 2,
    label = sprintf("%s\n%s admissions, %s patients", f$step, fmt(f$n_units), fmt(f$n_patients))
  )
  excl <- if (k > 1) {
    d <- f$n_units[-k] - f$n_units[-1]
    data.frame(x = 0.9, y = boxes$y[-k] - 1, label = sprintf("Excluded: %s", fmt(d)))
  } else data.frame(x = numeric(0), y = numeric(0), label = character(0))
  arrows <- if (k > 1) data.frame(x = 0, y = boxes$y[-k] - 0.55, yend = boxes$y[-1] + 0.55) else
    data.frame(x = numeric(0), y = numeric(0), yend = numeric(0))
  ggplot2::ggplot() +
    ggplot2::geom_label(data = boxes, ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
      size = 3.2, label.padding = ggplot2::unit(0.4, "lines")) +
    ggplot2::geom_segment(data = arrows, ggplot2::aes(x = .data$x, xend = .data$x, y = .data$y, yend = .data$yend),
      arrow = ggplot2::arrow(length = ggplot2::unit(0.15, "cm"))) +
    ggplot2::geom_text(data = excl, ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
      hjust = 0, size = 3) +
    ggplot2::xlim(-1.6, 2.2) +
    ggplot2::theme_void()
}
