# Small-cell suppression for exports (design spec 7; dev spec 8). Counts 1
# to PE_SMALL_CELL_MAX show as "<11" and lose their percentage. Secondary
# suppression stops a hidden count being recovered by subtraction: within a
# column (variable x group) and within a row across the exposure groups
# (whose sum is the Overall column), a lone suppressed cell takes the next
# smallest nonzero cell with it. Runs in the export path only.

.sup_small <- function(n, max) !is.na(n) & n >= 1 & n <= max

# Mark cells so that no block of `keys` has exactly one hidden cell.
.sup_secondary <- function(hide, n, blocks) {
  for (b in split(seq_along(n), blocks, drop = TRUE)) {
    if (sum(hide[b]) == 1L) {
      cand <- b[!hide[b] & !is.na(n[b]) & n[b] > 0]
      if (length(cand)) hide[cand[which.min(n[cand])]] <- TRUE
    }
  }
  hide
}

#' Suppress small cells in a Table 1 long table
#' @param data `pe_table1$data`-shaped tibble (variable, level, group, n,
#'   pct, median, q1, q3, missing, ...)
#' @param max largest count to hide
#' @return the same tibble with `n` and `missing` as character; "<11" marks
#'   a small count and `PE_SECONDARY_MARK` a cell hidden to protect one
#' @keywords internal
out_suppress <- function(data, max = PE_SMALL_CELL_MAX) {
  n <- data$n
  primary <- .sup_small(n, max)
  hide <- primary
  # a binary row's complement (non-missing minus Yes) of 1 to 10 could be
  # recovered by subtraction (final review, finding 3)
  if ("denom" %in% names(data)) hide <- hide | (data$level == "Yes" & .sup_small(data$denom - n, max))
  col_block <- paste(data$variable, data$group, sep = "\r")
  # continuous rows (level "") count non-missing values: no secondary pass,
  # their small groups just lose the median
  in_groups <- data$group != "Overall" & data$level != ""
  row_block <- ifelse(in_groups, paste(data$variable, data$level, sep = "\r"), NA)
  repeat {
    before <- hide
    cb <- which(data$level != "")
    hide[cb] <- .sup_secondary(hide[cb], n[cb], col_block[cb])
    rb <- which(in_groups)
    hide[rb] <- .sup_secondary(hide[rb], n[rb], row_block[rb])
    if (identical(before, hide)) break
  }
  # "<11" for a small count; "*" for a cell hidden only so that a small
  # count elsewhere can't be worked out (final review, finding 2)
  data$n <- ifelse(primary, sprintf("<%d", max + 1L), ifelse(hide, PE_SECONDARY_MARK,
    format(n, trim = TRUE, scientific = FALSE)))
  data$pct[hide] <- NA_real_
  # a percentage of the measured patients gives their number away, and with it
  # how few were not measured (M8 part 2 review, finding 4)
  if ("missing" %in% names(data)) data$pct[data$level == "Yes" & .sup_small(data$missing, max)] <- NA_real_
  # a median of fewer than max + 1 patients describes too few people
  small_group <- hide & !is.na(data$median)
  for (cl in intersect(c("median", "q1", "q3"), names(data))) data[[cl]][small_group] <- NA_real_
  if ("missing" %in% names(data)) {
    m <- data$missing
    data$missing <- ifelse(.sup_small(m, max), sprintf("<%d", max + 1L), format(m, trim = TRUE, scientific = FALSE))
  }
  data
}

#' Flow table for export: merge boxes so that no step excludes 1 to 10
#' @param flow `build_analytic()$flow` (step_order, step, n_units, n_patients)
#' @param max largest exclusion to hide
#' @param full Table 1's N (admissions). Its box keeps its count and takes in
#'   a neighbour too close to it; otherwise the flow and Table 1 together would
#'   show the small difference (M8 part 2 review, finding 4).
#' @return the flow with small-exclusion steps merged into the next one
#' @keywords internal
out_suppress_flow <- function(flow, max = PE_SMALL_CELL_MAX, full = NULL) {
  f <- flow[order(flow$step_order), ]
  f$.t1 <- if (is.null(full)) FALSE else f$n_units %in% full & !duplicated(f$n_units, fromLast = TRUE)
  repeat {
    k <- nrow(f)
    if (k < 2) break
    du <- -diff(f$n_units); dp <- -diff(f$n_patients)
    bad <- which(.sup_small(du, max) | .sup_small(dp, max))
    if (!length(bad)) break
    i <- bad[1] + 1L # the box that excludes too few: merge into the next box
    # the kept box excludes for both steps' reasons (one per line)
    both <- function(a, b) paste(c(a, b)[nzchar(c(a, b))], collapse = "\n")
    if (f$.t1[i]) { # Table 1's box takes in the one before it
      f$step[i] <- paste(f$step[i - 1L], f$step[i], sep = "; ")
      if ("reason" %in% names(f)) f$reason[i] <- both(f$reason[i - 1L], f$reason[i])
      f <- f[-(i - 1L), ]
    } else if (i < k) {
      f$step[i + 1L] <- paste(f$step[i], f$step[i + 1L], sep = "; ")
      if ("reason" %in% names(f)) f$reason[i + 1L] <- both(f$reason[i], f$reason[i + 1L])
      f <- f[-i, ]
    } else {
      f$step[i - 1L] <- paste(f$step[i - 1L], f$step[i], sep = "; ")
      if (f$.t1[i - 1L]) { # keeps its count, and says a few more left
        f$step[i - 1L] <- sprintf("%s, after fewer than %d more were left out", f$step[i - 1L], max + 1L)
      } else {
        if ("reason" %in% names(f)) f$reason[i - 1L] <- both(f$reason[i - 1L], f$reason[i])
        f$n_units[i - 1L] <- f$n_units[i]; f$n_patients[i - 1L] <- f$n_patients[i]
      }
      f <- f[-i, ]
    }
  }
  f$.t1 <- NULL
  # small totals themselves
  for (cl in c("n_units", "n_patients")) f[[cl]][.sup_small(f[[cl]], max)] <- NA
  f
}

#' Group counts at the foot of the flow diagram, for export
#'
#' Counts of 1 to `max` are hidden. The groups add up to the analysed total,
#' so when only one group is hidden the next smallest is hidden too
#' (secondary suppression); a hidden total hides every group.
#' @param groups `results$flow_groups` (group, n)
#' @param total the analysed admissions (NA when hidden)
#' @param max largest count to hide
#' @param full Table 1's N per group (`n_by_group`); a group analysed with 1 to
#'   `max` fewer is hidden, since Table 1 would give the difference away
#' @return `groups` with `n` NA where hidden and `hidden` = "", "small" or
#'   "secondary"
#' @keywords internal
out_suppress_groups <- function(groups, total, max = PE_SMALL_CELL_MAX, full = NULL) {
  if (is.null(groups) || !nrow(groups)) return(groups)
  g <- groups
  g$hidden <- ifelse(.sup_small(g$n, max), "small", ifelse(.near_full(g$n, g$group, full, max), "secondary", ""))
  if (is.na(total) || .sup_small(total, max)) {
    g$hidden[g$hidden == "" & !is.na(g$n) & g$n > 0] <- "small"
  } else if (sum(g$hidden != "") == 1L && any(g$hidden == "" & g$n > 0)) {
    open <- which(g$hidden == "" & g$n > 0)
    g$hidden[open[which.min(g$n[open])]] <- "secondary"
  }
  g$n[g$hidden != ""] <- NA
  g
}

# Which analysed counts are 1 to `max` below Table 1's N for the same patients.
# `names` are Table 1's group names, or end in them ("Sex: Female").
.near_full <- function(n, names, full, max = PE_SMALL_CELL_MAX) {
  if (is.null(full)) return(rep(FALSE, length(n)))
  full <- full[order(-nchar(names(full)))]
  of <- vapply(names, function(g) {
    k <- which(names(full) == g | endsWith(g, paste0(": ", names(full))))
    if (length(k)) as.numeric(full[[k[1]]]) else NA_real_
  }, 0, USE.NAMES = FALSE)
  .sup_small(of - n, max)
}

# Which flow-group counts are hidden: "", "small" or "secondary".
.flow_hidden <- function(g) if (!is.null(g) && "hidden" %in% names(g)) g$hidden else rep("", NROW(g))

#' Marker for a cell hidden by secondary suppression
#' @keywords internal
PE_SECONDARY_MARK <- "*"
PE_SECONDARY_NOTE <- "* Hidden so that a count under 11 elsewhere cannot be worked out."
