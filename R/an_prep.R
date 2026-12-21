# Shape the analytic tibble for the analysis layer (dev spec 7): exposure
# groups and their reference, Unknown as a category, library labels.

# Reference group rules (plan M3, decision 6): binary -> "No"; admission
# year -> earliest year; other categories -> the largest group (ties by name).
.an_exposure_groups <- function(x, id, kind) {
  if (kind == "continuous") return(list(g = NULL, levels = character(0)))
  if (kind == "binary") {
    g <- ifelse(is.na(x), "Unknown", ifelse(x, "Yes", "No"))
    lv <- c("No", "Yes", if (anyNA(x)) "Unknown")
  } else if (id == "admission_year") {
    g <- ifelse(is.na(x), "Unknown", as.character(x))
    lv <- c(as.character(sort(unique(stats::na.omit(x)))), if (anyNA(x)) "Unknown")
  } else {
    g <- ifelse(is.na(x), "Unknown", as.character(x))
    tab <- table(g[g != "Unknown"])
    lv <- c(if (length(tab)) names(tab)[order(-tab, names(tab))], if (any(g == "Unknown")) "Unknown")
  }
  list(g = factor(g, levels = lv), levels = lv)
}

#' Prepare analytic data for tables and models
#' @param df from [build_analytic()]`$data`
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @return a list: `df` (categorical NA -> "Unknown"; `.group` factor of
#'   exposure groups unless the exposure is continuous), `exposure`,
#'   `exposure_kind`, `groups`, `outcome`, `outcome_kind`, `covariates`,
#'   `describe` (Table 1 only, never in a model),
#'   `kinds` and `labels` (named by variable id)
#' @keywords internal
an_prepare <- function(df, study, lib) {
  if (identical(study$pathway, "tte")) return(.an_prepare_tte(df, study, lib))
  exposure <- study$exposure$variable
  outcome <- study$outcome$variable
  covariates <- setdiff(as.character(unlist(study$covariates)), c(exposure, outcome))
  describe <- setdiff(as.character(unlist(study$describe)), c(exposure, outcome, covariates))
  vars <- c(exposure, covariates, describe, outcome)
  kinds <- vapply(vars, function(v) lib[[v]]$kind, "")
  labels <- vapply(vars, function(v) lib[[v]]$label, "")
  for (v in vars[kinds == "categorical"]) {
    df[[v]] <- ifelse(is.na(df[[v]]), "Unknown", as.character(df[[v]]))
  }
  eg <- .an_exposure_groups(df[[exposure]], exposure, kinds[[exposure]])
  if (!is.null(eg$g)) df$.group <- eg$g
  list(
    df = df, exposure = exposure, exposure_kind = kinds[[exposure]], groups = eg$levels,
    outcome = outcome, outcome_kind = kinds[[outcome]], covariates = covariates, describe = describe,
    kinds = kinds, labels = labels
  )
}

# The treatment's short name: its code set title without the bracketed codes.
.strategy_label <- function(study) {
  cs <- .codesets_for(study)
  t <- cs$title[cs$id == study$strategies$treat]
  if (!length(t)) return("Treatment")
  trimws(sub("\\s*\\([^)]*\\)\\s*$", "", t[1]))
}

# TRUE when the study's treatment set is a medication set (plan M5b): its
# text says "ordered" and "inpatient medication orders", not "billed".
.strategy_is_med <- function(study) {
  cs <- .codesets_for(study)
  identical(cs$kind[match(study$strategies$treat %||% "", cs$id)], "medication")
}

# "1 day", "2 days".
.n_days <- function(n) sprintf("%d day%s", as.integer(n), if (as.integer(n) == 1L) "" else "s")

# Pathway B: the groups are the arms, "No treatment" first (the reference).
.an_prepare_tte <- function(df, study, lib) {
  outcome <- study$outcome$variable
  covariates <- setdiff(as.character(unlist(study$covariates)), outcome)
  describe <- setdiff(as.character(unlist(study$describe)), c(outcome, covariates))
  vars <- c(covariates, describe, outcome)
  kinds <- vapply(vars, function(v) lib[[v]]$kind, "")
  labels <- vapply(vars, function(v) lib[[v]]$label, "")
  for (v in vars[kinds == "categorical"]) {
    df[[v]] <- ifelse(is.na(df[[v]]), "Unknown", as.character(df[[v]]))
  }
  lv <- c("No treatment", .strategy_label(study))
  df$.group <- factor(ifelse(df$treated %in% TRUE, lv[2], lv[1]), levels = lv)
  list(
    df = df, exposure = "treated", exposure_kind = "binary", groups = lv,
    outcome = outcome, outcome_kind = kinds[[outcome]], covariates = covariates, describe = describe,
    kinds = kinds, labels = labels
  )
}
