# Comparing treatment durations by cloning, censoring and weighting (plan M8
# task 14, design section 7): Hernan, BMJ 2018;360:k182, with the steps of the
# tutorial by Maringe et al., Int J Epidemiol 2020;49:1719-29. Every patient is
# copied into both groups, a copy is dropped on the day its patient departs
# from that group's plan, and the copies left are weighted for the chance of
# staying. Day 1 is the day treatment starts.
#
# A course is one row per patient: `unit_id`, `known_days` (last day known to
# be on treatment), `reason` (what happened next: "stopped", "died" or
# "unknown") and `death_day` (NA when alive at the end of follow-up). A plan is
# c(fewest, most) days of treatment, the most Inf when open.

#' The day each copy departs from its plan
#' @param course one row per patient (see above)
#' @param plans list(short = c(lo, hi), long = c(lo, hi))
#' @param gap days without treatment that don't end a course
#' @return a list of numeric vectors, one per plan: the first day the copy no
#'   longer counts, or NA
#' @keywords internal
ccw_censor_day <- function(course, plans, gap = PE_COURSE_GAP) {
  k <- course$known_days
  lapply(plans, function(p) {
    over <- ifelse(k > p[2], p[2] + 1, NA_real_)
    # stopped too early: known once the allowed gap has passed
    short <- ifelse(course$reason == "stopped" & k < p[1], k + gap + 1, NA_real_)
    # how long it went on isn't known: that matters unless the known days
    # already meet a plan with no upper limit
    lost <- ifelse(course$reason == "unknown" & k <= p[2] & !(is.infinite(p[2]) & k >= p[1]), k + 1, NA_real_)
    pmin(over, short, lost, na.rm = TRUE)
  })
}

# The last day a copy can be dropped: the "decision period" ends there.
.ccw_last_day <- function(censor, horizon) {
  as.integer(min(max(c(unlist(censor), 1), na.rm = TRUE), horizon + 1L))
}

#' One row per copy per day of the decision period
#' @inheritParams ccw_censor_day
#' @param horizon days of follow-up after the day treatment starts
#' @return a data.frame: `row` (the patient's row in `course`), `unit_id`,
#'   `arm`, `day`, `censored`, `event`; attributes `last_day` and `tail` (the
#'   deaths after the decision period, among copies still in)
#' @keywords internal
ccw_expand <- function(course, plans, horizon, gap = PE_COURSE_GAP) {
  cens <- ccw_censor_day(course, plans, gap)
  last <- .ccw_last_day(cens, horizon)
  death <- ifelse(is.na(course$death_day) | course$death_day > horizon + 1, Inf, course$death_day)
  one <- lapply(names(plans), function(a) {
    cd <- ifelse(is.na(cens[[a]]), Inf, cens[[a]])
    end <- pmin(cd, death, last)
    row <- rep.int(seq_along(end), end)
    day <- sequence(end)
    dropped <- day == cd[row]
    data.frame(row = row, unit_id = course$unit_id[row], arm = a, day = day, censored = as.integer(dropped),
      event = as.integer(!dropped & day == death[row]))
  })
  x <- do.call(rbind, one)
  tail <- do.call(rbind, lapply(names(plans), function(a) {
    cd <- ifelse(is.na(cens[[a]]), Inf, cens[[a]])
    i <- which(cd > last & death > last)
    data.frame(row = i, arm = rep(a, length(i)), death = death[i])
  }))
  structure(x, last_day = last, tail = tail, arms = names(plans), horizon = as.integer(horizon))
}

#' Weights for the chance of staying in, by copy and day
#'
#' In each group, a logistic model of staying on each day a copy can be
#' dropped, on baseline covariates and day. Days on which nobody is dropped
#' count as certain. Stabilized by the same day's overall share, and truncated
#' at the percentiles in `PE_CCW_TRUNCATE`.
#' @param x from [ccw_expand()]
#' @param covs a data.frame of baseline covariates, one row per patient, or
#'   NULL
#' @param freq how often each patient is counted (resampling)
#' @param start `coef` from an earlier fit on the same rows, to start from
#' @return a list: `weights` (one per row of `x`), `warned` (a model didn't
#'   settle), `raw_max`, `coef` (by group)
#' @keywords internal
ccw_weights <- function(x, covs = NULL, freq = NULL, design = .ccw_design(x, covs), start = NULL) {
  f <- if (is.null(freq)) rep(1, nrow(x)) else freq[x$row]
  ratio <- rep(1, nrow(x))
  warned <- FALSE
  coefs <- list()
  for (a in names(design)) {
    d <- design[[a]]
    fi <- f[d$i]
    use <- fi > 0
    stay <- 1 - x$censored[d$i]
    day <- x$day[d$i]
    drop_days <- as.integer(names(which(tapply(fi * (1 - stay), day, sum) > 0)))
    in_model <- use & day %in% drop_days
    if (!any(in_model)) next
    share <- tapply(fi * stay, day, sum) / tapply(fi, day, sum)
    m <- d$m[in_model, , drop = FALSE]
    cols <- colSums(abs(m)) > 0
    m <- m[, cols, drop = FALSE]
    fit <- withCallingHandlers(
      stats::glm.fit(m, stay[in_model], weights = fi[in_model], start = start[[a]][cols], family = stats::quasibinomial()),
      warning = function(w) { warned <<- TRUE; invokeRestart("muffleWarning") })
    if (!isTRUE(fit$converged)) warned <- TRUE
    coefs[[a]] <- numeric(length(cols))
    coefs[[a]][cols] <- ifelse(is.na(fit$coefficients), 0, fit$coefficients)
    r <- rep(1, length(fi))
    r[in_model] <- as.numeric(share[as.character(day[in_model])]) / pmax(fit$fitted.values, 1e-6)
    ratio[d$i] <- r
  }
  # the weight on a day is the product over the copy's days so far
  id <- paste(x$arm, x$row)
  w <- exp(stats::ave(log(pmax(ratio, 1e-12)), id, FUN = cumsum))
  keep <- x$censored == 0 & f > 0
  raw_max <- max(w[keep])
  for (a in attr(x, "arms")) {
    i <- which(x$arm == a)
    lim <- .weighted_quantile(w[i][keep[i]], f[i][keep[i]], PE_CCW_TRUNCATE)
    w[i] <- pmin(pmax(w[i], lim[1]), lim[2])
  }
  list(weights = w, warned = warned, raw_max = raw_max, coef = coefs)
}

.weighted_quantile <- function(v, f, p) {
  o <- order(v)
  cum <- cumsum(f[o]) / sum(f)
  vapply(p, function(q) v[o][which(cum >= q - 1e-12)[1]], 0)
}

# The model matrix of each group, made once and reused by every resample.
.ccw_design <- function(x, covs) {
  lapply(stats::setNames(nm = attr(x, "arms")), function(a) {
    i <- which(x$arm == a)
    days <- sort(unique(x$day[i][x$censored[i] == 1L]))
    d <- outer(x$day[i], days, `==`) + 0
    m <- if (is.null(covs) || !ncol(covs)) NULL else stats::model.matrix(~ ., covs)[, -1, drop = FALSE]
    list(i = i, m = if (is.null(m)) d else cbind(d, m[x$row[i], , drop = FALSE]))
  })
}

#' Weighted risk by day in each group
#' @param x from [ccw_expand()]
#' @param w weights, one per row of `x`
#' @param tail `attr(x, "tail")`
#' @inheritParams ccw_weights
#' @return a list: `risk` (by the end of follow-up, named by group) and
#'   `curve` (arm, day, risk)
#' @keywords internal
ccw_risk <- function(x, w, tail = attr(x, "tail"), freq = NULL) {
  f <- if (is.null(freq)) rep(1, nrow(x)) else freq[x$row]
  last <- attr(x, "last_day")
  end <- attr(x, "horizon") + 1L
  risk <- numeric(0)
  curve <- list()
  for (a in attr(x, "arms")) {
    i <- which(x$arm == a & x$censored == 0L)
    wf <- w[i] * f[i]
    by_day <- function(v) { s <- numeric(last); t <- tapply(v, x$day[i], sum); s[as.integer(names(t))] <- t; s }
    h <- by_day(wf * x$event[i]) / by_day(wf)
    if (end > last) {
      t <- tail[tail$arm == a, ]
      # a copy keeps the weight it had when the decision period ended
      j <- which(x$arm == a & x$day == last)
      wt <- (w * f)[j][match(t$row, x$row[j])]
      days <- (last + 1L):end
      died <- vapply(days, function(k) sum(wt[t$death == k]), 0)
      h <- c(h, died / (sum(wt) - c(0, utils::head(cumsum(died), -1))))
    }
    h[!is.finite(h)] <- 0
    r <- 1 - cumprod(1 - h)
    risk[[a]] <- r[length(r)]
    curve[[a]] <- data.frame(arm = a, day = seq_along(r), risk = r)
  }
  list(risk = risk, curve = do.call(rbind, unname(curve)))
}

#' How many patients follow each plan, and why the others leave
#' @inheritParams ccw_expand
#' @return a list: `arms` (arm, n [copies that never leave], events among
#'   them), `censored` (arm, copies, departed [left the plan], unknown [course
#'   not known]), `events` (deaths among patients who follow either plan)
#' @keywords internal
ccw_counts <- function(course, plans, horizon, gap = PE_COURSE_GAP) {
  cens <- ccw_censor_day(course, plans, gap)
  death <- ifelse(is.na(course$death_day) | course$death_day > horizon + 1, Inf, course$death_day)
  lost <- lapply(cens, function(cd) !is.na(cd) & cd <= pmin(death, horizon + 1))
  unknown <- lapply(names(plans), function(a) lost[[a]] & course$reason == "unknown" & course$known_days <= plans[[a]][2])
  s <- function(l) unname(vapply(l, sum, 0))
  arm <- names(plans)
  list(
    arms = data.frame(arm = arm, n = s(lapply(lost, `!`)), events = s(lapply(lost, function(x) !x & is.finite(death)))),
    censored = data.frame(arm = arm, copies = nrow(course), departed = s(Map(function(l, u) l & !u, lost, unknown)), unknown = s(unknown)),
    events = sum(!Reduce(`&`, lost) & is.finite(death))
  )
}

#' Compare two durations
#'
#' Confidence intervals are percentiles over resampled patients, so a
#' patient's two copies stay together; the weights are fitted again each time.
#' @inheritParams ccw_expand
#' @inheritParams ccw_weights
#' @param reps number of resamples
#' @param progress called with the share done, or NULL
#' @return a list: `risks` (arm, risk, lo, hi), `rd` and `rr` (estimate, lo,
#'   hi; the longer group minus, or over, the shorter), `curve`, `censored` and
#'   `arms` (from [ccw_counts()]), `weights`, `failed` (resamples that gave
#'   no estimate)
#' @keywords internal
ccw_effect <- function(course, covs, plans, horizon, gap = PE_COURSE_GAP, reps = PE_CCW_REPS, progress = NULL) {
  x <- ccw_expand(course, plans, horizon, gap)
  design <- .ccw_design(x, covs)
  w <- ccw_weights(x, covs, design = design)
  main <- ccw_risk(x, w$weights)
  arms <- attr(x, "arms")
  n <- nrow(course)
  boot <- .with_seed(PE_CCW_SEED, vapply(seq_len(reps), function(b) {
    f <- tabulate(sample.int(n, n, replace = TRUE), n)
    if (!is.null(progress) && b %% 10L == 0L) progress(b / reps)
    tryCatch(unname(ccw_risk(x, ccw_weights(x, covs, f, design, w$coef)$weights, freq = f)$risk[arms]), error = function(e) c(NA_real_, NA_real_))
  }, numeric(2)))
  ci <- function(v) {
    v <- v[is.finite(v)]
    if (length(v)) stats::quantile(v, c(0.025, 0.975), names = FALSE) else c(NA_real_, NA_real_)
  }
  est <- function(e, v) { q <- ci(v); list(estimate = e, lo = q[1], hi = q[2]) }
  r <- main$risk[arms]
  bands <- apply(boot, 1, ci)
  last <- attr(x, "last_day")
  counts <- ccw_counts(course, plans, horizon, gap)
  list(
    risks = data.frame(arm = arms, risk = unname(r), lo = bands[1, ], hi = bands[2, ]),
    rd = est(r[[2]] - r[[1]], boot[2, ] - boot[1, ]),
    rr = est(r[[2]] / r[[1]], boot[2, ] / boot[1, ]),
    curve = main$curve,
    censored = counts$censored,
    arms = counts$arms,
    weights = list(max = w$raw_max, warned = w$warned, values = w$weights[x$censored == 0L & x$day == last], arm = x$arm[x$censored == 0L & x$day == last]),
    last_day = last, failed = sum(!is.finite(boot[1, ]))
  )
}

# Run `code` with a fixed seed, and give the session its random state back.
.with_seed <- function(seed, code) {
  old <- if (exists(".Random.seed", globalenv(), inherits = FALSE)) get(".Random.seed", globalenv())
  on.exit(if (is.null(old)) suppressWarnings(rm(".Random.seed", envir = globalenv())) else assign(".Random.seed", old, globalenv()))
  set.seed(seed)
  code
}
