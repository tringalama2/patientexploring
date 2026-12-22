# Shape the analytic tibble for the analysis layer (dev spec 7): exposure
# groups and their reference, Unknown as a category, library labels.

# Reference group rules (plan M3, decision 6): binary -> "No"; admission
# year -> earliest year; a category with a natural order (library `levels`,
# plan M6) -> its first level present; others -> the largest group (ties by name).
.an_exposure_groups <- function(x, id, kind, natural = NULL) {
  if (kind == "continuous") return(list(g = NULL, levels = character(0)))
  if (kind == "binary") {
    g <- ifelse(is.na(x), "Unknown", ifelse(x, "Yes", "No"))
    lv <- c("No", "Yes", if (anyNA(x)) "Unknown")
  } else if (id == "admission_year") {
    g <- ifelse(is.na(x), "Unknown", as.character(x))
    lv <- c(as.character(sort(unique(stats::na.omit(x)))), if (anyNA(x)) "Unknown")
  } else {
    g <- ifelse(is.na(x), "Unknown", as.character(x))
    lv <- .level_order(g, natural)
  }
  list(g = factor(g, levels = lv), levels = lv)
}

# Category levels, comparison level first and "Unknown" last: the natural
# order when the library gives one, else largest first (ties by name).
.level_order <- function(g, natural = NULL) {
  tab <- table(g[g != "Unknown"])
  lv <- if (length(tab)) names(tab)[order(-tab, names(tab))]
  c(intersect(as.character(unlist(natural)), lv), setdiff(lv, as.character(unlist(natural))), if (any(g == "Unknown")) "Unknown")
}

#' Prepare analytic data for tables and models
#' @param df from [build_analytic()]`$data`
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @return a list: `df` (categorical NA -> "Unknown"; `.group` factor of
#'   exposure groups unless the exposure is continuous), `exposure`,
#'   `exposure_kind`, `groups`, `outcome`, `outcome_kind`, `covariates`,
#'   `describe` (Table 1 only, never in a model),
#'   `kinds`, `labels` and `levels` (named by variable id; `levels` is the
#'   library's natural order, or NULL), `unknown` (what Table 1 calls a
#'   missing value, or NULL for "Unknown")
#' @keywords internal
an_prepare <- function(df, study, lib) {
  lib <- lib_for_study(study, lib)
  if (identical(study$pathway, "tte")) return(.an_prepare_tte(df, study, lib))
  exposure <- study$exposure$variable
  outcome <- study$outcome$variable
  covariates <- setdiff(as.character(unlist(study$covariates)), c(exposure, outcome))
  describe <- setdiff(as.character(unlist(study$describe)), c(exposure, outcome, covariates))
  vars <- c(exposure, covariates, describe, outcome)
  kinds <- vapply(vars, function(v) lib[[v]]$kind, "")
  labels <- vapply(vars, function(v) lib[[v]]$label, "")
  u <- .unknown_as_category(df, vars, c(covariates, describe), kinds, lib)
  df <- u$df; kinds <- u$kinds
  eg <- .an_exposure_groups(df[[exposure]], exposure, kinds[[exposure]], lib[[exposure]]$levels)
  if (!is.null(eg$g)) df$.group <- eg$g
  list(
    df = df, exposure = exposure, exposure_kind = kinds[[exposure]], groups = eg$levels,
    outcome = outcome, outcome_kind = kinds[[outcome]], covariates = covariates, describe = describe,
    kinds = kinds, labels = labels, levels = lapply(lib[vars], `[[`, "levels"),
    unknown = lapply(lib[vars], `[[`, "unknown_label")
  )
}

# A missing category becomes "Unknown". So does a missing yes/no covariate
# whose library entry says unknown is an answer (`unknown_ok`: medication
# history a limited download doesn't cover, plan M8), instead of dropping
# the patient or counting them as "no".
.unknown_as_category <- function(df, vars, baseline, kinds, lib) {
  for (v in baseline[vapply(baseline, function(v) isTRUE(lib[[v]]$unknown_ok) && anyNA(df[[v]]), TRUE)]) {
    df[[v]] <- ifelse(is.na(df[[v]]), NA_character_, ifelse(df[[v]], "Yes", "No"))
    kinds[[v]] <- "categorical"
  }
  for (v in vars[kinds == "categorical"]) df[[v]] <- ifelse(is.na(df[[v]]), "Unknown", as.character(df[[v]]))
  list(df = df, kinds = kinds)
}

# Table 1 says "Not measured" for a lab with no result (plan M8 part 2). The
# models and the treatment weights keep the plain "Unknown" level.
.name_unknown <- function(x, label) {
  if (is.null(label)) return(x)
  f <- as.character(x)
  lv <- if (is.factor(x)) levels(x) else c(sort(setdiff(unique(f), "Unknown")), intersect("Unknown", f))
  factor(ifelse(f == "Unknown", label, f), levels = ifelse(lv == "Unknown", label, lv))
}
.name_unknown_rows <- function(data, unknown) {
  for (v in names(unknown)) if (!is.null(unknown[[v]])) data$level[data$variable == v & data$level == "Unknown"] <- unknown[[v]]
  data
}

# The treatment's short name: its code set title without the bracketed codes.
.strategy_label <- function(study) .set_label(study, study$strategies$treat)

# A strategy code set's short name (its title without the bracketed codes).
.set_label <- function(study, id) {
  cs <- .codesets_for(study)
  t <- cs$title[cs$id == (id %||% "")]
  if (!length(t)) return("Treatment")
  if (startsWith(cs$role[cs$id == id][1], "custom")) return(.custom_label(t[1]))
  trimws(sub("\\s*\\([^)]*\\)\\s*$", "", t[1]))
}

# An investigator's name for something, safe where shipped titles lose their
# trailing brackets: "Iron (IV)" reads "Iron, IV", so two names stay apart.
.custom_label <- function(title) {
  x <- sub("^\\(([^()]*)\\)$", "\\1", trimws(title))
  sub("\\s*\\(([^()]*)\\)$", ", \\1", x)
}

# The comparison group's name: "No treatment", or the active comparator's
# name (plan M7).
.control_label <- function(study) {
  if (.active_comparator(study)) .set_label(study, study$strategies$control) else "No treatment"
}

# "1 day", "2 days".
.n_days <- function(n) sprintf("%d day%s", as.integer(n), if (as.integer(n) == 1L) "" else "s")

# Pathway B: the groups are the arms, the comparison group ("No treatment",
# or the active comparator) first (the reference).
.an_prepare_tte <- function(df, study, lib) {
  outcome <- study$outcome$variable
  covariates <- setdiff(as.character(unlist(study$covariates)), outcome)
  describe <- setdiff(as.character(unlist(study$describe)), c(outcome, covariates))
  vars <- c(covariates, describe, outcome)
  kinds <- vapply(vars, function(v) lib[[v]]$kind, "")
  labels <- vapply(vars, function(v) lib[[v]]$label, "")
  u <- .unknown_as_category(df, vars, c(covariates, describe), kinds, lib)
  df <- u$df; kinds <- u$kinds
  # every patient is in both groups of a duration comparison (plan M8 part 3)
  dur <- .is_duration(study)
  lv <- if (dur) character(0) else c(.control_label(study), .strategy_label(study))
  if (!dur) df$.group <- factor(ifelse(df$treated %in% TRUE, lv[2], lv[1]), levels = lv)
  list(
    df = df, exposure = "treated", exposure_kind = "binary", groups = lv,
    outcome = outcome, outcome_kind = kinds[[outcome]], covariates = covariates, describe = describe,
    kinds = kinds, labels = labels, levels = lapply(lib[vars], `[[`, "levels"),
    unknown = lapply(lib[vars], `[[`, "unknown_label")
  )
}

# Lower-case a label's first letter unless it starts an abbreviation
# ("Oral iron" -> "oral iron", "IV iron" stays).
.lc_first <- function(x) ifelse(grepl("^[A-Z][a-z]", x), paste0(tolower(substr(x, 1, 1)), substring(x, 2)), x)

.uc_first <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

# Words for a pathway B design (plan M7), shared by the methods, protocol,
# risk table and screens: the two strategies, when treatment is assigned,
# and what time zero is.
.tte_words <- function(study) {
  st <- study$strategies
  active <- .active_comparator(study)
  disch <- .tz_discharge(study)
  treat <- .lc_first(.strategy_label(study))
  when <- if (disch) "during the hospital stay" else sprintf("within %s of admission", .n_days(st$grace_days))
  list(
    active = active, disch = disch, treat = treat,
    control = if (active) .lc_first(.set_label(study, st$control)) else paste("no", treat),
    when = when, tz = if (disch) "discharge" else "admission"
  )
}
