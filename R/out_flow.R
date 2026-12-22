# Cohort flow diagram (design spec 7.1; dev spec 8), drawn the way STROBE and
# CONSORT diagrams are (Steve, 2026-12-21): the remaining cohort runs down
# the left; at each step an arrow points right to a box with the number
# excluded and why; the analysed admissions split into the study groups at
# the foot. ggplot2 only. Coordinates are inches on a 6.5-inch-wide page, so
# the text stays inside its boxes when drawn at the size `height_in` gives.

.flow_n <- function(x) ifelse(is.na(x), "<11", format(x, big.mark = ",", trim = TRUE))

.flow_wrap <- function(x, width) {
  vapply(x, function(s) paste(unlist(lapply(strsplit(s, "\n", fixed = TRUE)[[1]], strwrap, width = width)), collapse = "\n"), "")
}

.flow_lines <- function(x) lengths(strsplit(x, "\n", fixed = TRUE))

#' Draw the cohort flow diagram
#' @param flow `results$flow`, or [out_suppress_flow()] output for export
#'   (step_order, step, n_units, n_patients, and `reason`: why the admissions
#'   dropped at that step were excluded)
#' @param groups `results$flow_groups` (group, n), or [out_suppress_groups()]
#'   output; NULL draws no split
#' @return a ggplot with attribute `height_in`, the height in inches at
#'   [PE_FLOW_WIDTH_IN] wide
#' @keywords internal
out_flow <- function(flow, groups = NULL) {
  # layout, in inches: line height of size-3 (8.5 pt) text, box padding, and
  # the x extents of the cohort and exclusion columns
  .FLOW_LINE <- 0.15; .FLOW_PAD <- 0.14
  .FLOW_MAIN <- c(0.1, 3.5); .FLOW_EXCL <- c(3.9, PE_FLOW_WIDTH_IN - 0.1)
  f <- flow[order(flow$step_order), ]
  k <- nrow(f)
  reason <- if ("reason" %in% names(f)) f$reason else rep("", k)
  reason[is.na(reason)] <- ""
  main_lab <- .flow_wrap(sprintf("%s\n%s admissions, %s patients", f$step, .flow_n(f$n_units), .flow_n(f$n_patients)), 52)
  main_h <- .flow_lines(main_lab) * .FLOW_LINE + .FLOW_PAD

  excl_lab <- character(0)
  if (k > 1) {
    excl_lab <- vapply(2:k, function(i) {
      a <- f$n_units[i - 1]; b <- f$n_units[i]
      n <- if (is.na(a)) "<11" else if (is.na(b)) sprintf("at least %s", format(a - PE_SMALL_CELL_MAX, big.mark = ",", trim = TRUE)) else
        format(a - b, big.mark = ",", trim = TRUE)
      r <- strsplit(reason[i], "\n", fixed = TRUE)[[1]]
      if (!length(r)) r <- sprintf("Did not meet: %s", f$step[i])
      if (length(r) > 1) r <- paste0("\u2022 ", r)
      paste(c(sprintf("Excluded: %s admissions", n), .flow_wrap(r, 40)), collapse = "\n")
    }, "")
  }
  excl_h <- .flow_lines(excl_lab) * .FLOW_LINE + .FLOW_PAD

  # place the boxes top down (y negative), then shift so the bottom is 0
  boxes <- list(); texts <- list(); segs <- list()
  add_box <- function(x, top, h, label, hjust = 0.5) {
    boxes[[length(boxes) + 1]] <<- data.frame(xmin = x[1], xmax = x[2], ymin = top - h, ymax = top)
    tx <- if (hjust == 0) x[1] + 0.08 else mean(x)
    texts[[length(texts) + 1]] <<- data.frame(x = tx, y = top - h / 2, label = label, hjust = hjust)
  }
  seg <- function(x, y, xend, yend, arrow) segs[[length(segs) + 1]] <<- data.frame(x = x, y = y, xend = xend, yend = yend, arrow = arrow)
  cx <- mean(.FLOW_MAIN)
  y <- 0
  for (i in seq_len(k)) {
    add_box(.FLOW_MAIN, y, main_h[i], main_lab[i])
    y <- y - main_h[i]
    if (i < k) {
      gap <- max(excl_h[i] + 0.3, 0.5)
      mid <- y - gap / 2
      add_box(.FLOW_EXCL, mid + excl_h[i] / 2, excl_h[i], excl_lab[i], hjust = 0)
      seg(cx, y, cx, y - gap, TRUE)
      seg(cx, mid, .FLOW_EXCL[1], mid, TRUE)
      y <- y - gap
    }
  }
  g <- groups
  if (!is.null(g) && nrow(g) > 1) {
    n_txt <- ifelse(.flow_hidden(g) == "secondary", PE_SECONDARY_MARK, .flow_n(g$n))
    lab <- sprintf("%s\n%s admissions", g$group, n_txt)
    if (nrow(g) <= 4) {
      w <- (diff(c(.FLOW_MAIN[1], .FLOW_EXCL[2])) - 0.2 * (nrow(g) - 1)) / nrow(g)
      xs <- .FLOW_MAIN[1] + (seq_len(nrow(g)) - 1) * (w + 0.2)
      lab <- .flow_wrap(lab, floor(w / 0.065))
      h <- max(.flow_lines(lab)) * .FLOW_LINE + .FLOW_PAD
      centers <- xs + w / 2
      seg(cx, y, cx, y - 0.2, FALSE)
      seg(min(centers), y - 0.2, max(centers), y - 0.2, FALSE)
      for (j in seq_along(xs)) {
        seg(centers[j], y - 0.2, centers[j], y - 0.45, TRUE)
        add_box(c(xs[j], xs[j] + w), y - 0.45, h, lab[j])
      }
      y <- y - 0.45 - h
    } else {
      lab <- paste(c("Analysed, by group", sprintf("%s: %s", g$group, n_txt)), collapse = "\n")
      h <- .flow_lines(lab) * .FLOW_LINE + .FLOW_PAD
      seg(cx, y, cx, y - 0.3, TRUE)
      add_box(.FLOW_MAIN, y - 0.3, h, lab)
      y <- y - 0.3 - h
    }
  }
  height <- -y + 0.2
  shift <- function(d, cols) { for (cl in cols) d[[cl]] <- d[[cl]] + height - 0.1; d }
  boxes <- shift(do.call(rbind, boxes), c("ymin", "ymax"))
  texts <- shift(do.call(rbind, texts), "y")
  segs <- if (length(segs)) shift(do.call(rbind, segs), c("y", "yend")) else
    data.frame(x = numeric(0), y = numeric(0), xend = numeric(0), yend = numeric(0), arrow = logical(0))
  aes <- ggplot2::aes
  p <- ggplot2::ggplot() +
    ggplot2::geom_rect(data = boxes, aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax),
      fill = "white", colour = "black", linewidth = 0.4) +
    ggplot2::geom_text(data = texts, aes(x = .data$x, y = .data$y, label = .data$label, hjust = .data$hjust),
      size = 3, lineheight = 0.95) +
    ggplot2::geom_segment(data = segs[segs$arrow, ], aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend),
      arrow = ggplot2::arrow(length = ggplot2::unit(0.08, "inches"), type = "closed"), linewidth = 0.4) +
    ggplot2::geom_segment(data = segs[!segs$arrow, ], aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend),
      linewidth = 0.4) +
    ggplot2::coord_fixed(xlim = c(0, PE_FLOW_WIDTH_IN), ylim = c(0, height), expand = FALSE) +
    ggplot2::theme_void()
  attr(p, "height_in") <- height
  p
}
