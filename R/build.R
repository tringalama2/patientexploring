# Run a compiled study and collect the analytic data and flow counts
# (dev spec 5.3, 5.4). Only aggregate-sized results leave DuckDB.

.normalize_codeset <- function(df) {
  if (all(c("label", "group") %in% names(df))) {
    return(data.frame(label = trimws(df$label), group = trimws(df$group), stringsAsFactors = FALSE))
  }
  if (.is_labset(df)) {
    return(data.frame(field = tolower(trimws(df$field)), value = toupper(trimws(df$value)), stringsAsFactors = FALSE))
  }
  if (all(c("field", "value") %in% names(df))) { # a medication set (plan M5b)
    out <- data.frame(field = tolower(trimws(df$field)), value = toupper(trimws(df$value)),
      match = tolower(trimws(df$match)), stringsAsFactors = FALSE)
    if (!is.null(df$include)) out$include <- df$include # a set built in the app (plan M8)
    return(out)
  }
  if (!"code" %in% names(df)) return(df) # a table (weights, measures)
  out <- data.frame(
    code = toupper(gsub(".", "", trimws(df$code), fixed = TRUE)),
    match = tolower(trimws(df$match)),
    stringsAsFactors = FALSE
  )
  # comorbidity code sets carry what each code maps to
  for (cl in intersect(c("label", "condition", "weight"), names(df))) out[[cl]] <- trimws(df[[cl]])
  out
}

# Register the study's code sets, run `steps`, clean up on exit (in the
# caller's frame via withr-free on.exit chaining).
.with_study <- function(con, study, lib, codesets, steps, collect) {
  lib <- lib_for_study(study, lib)
  codesets <- c(codesets, study_custom_codesets(study))
  sql <- compile_study(study, lib, names(codesets))
  ids <- .study_codesets(study, lib)
  registered <- character(0)
  on.exit({
    for (t in c("s_analytic", paste0("s_var_", .with_parts(study, .study_vars(study))),
                paste0("s_elig_", .with_parts(study, .elig_vars(study))), "s_elig_units", "s_hfrs", "s_charlson", "s_elix",
                "s_dx_base", "s_flow", "s_reach", "s_units", "s_units_all", "s_units_pre_risk", "s_units_nu", "s_course", "s_var_strategy", "s_cand")) {
      try(DBI::dbExecute(con, sprintf("drop table if exists %s", t)), silent = TRUE)
    }
    for (r in registered) try(duckdb::duckdb_unregister(con, r), silent = TRUE)
  }, add = TRUE)
  for (id in ids) {
    df <- codesets[[id]] %||% lib_codeset(id)
    duckdb::duckdb_register(con, .cs_table(id), .normalize_codeset(df))
    registered <- c(registered, .cs_table(id))
  }
  # `cand` brings its eligibility definitions with it (plan M8 part 2)
  if ("cand" %in% steps) steps <- append(steps, grep("^elig_", names(sql), value = TRUE), match("cand", steps))
  for (s in sql[intersect(steps, names(sql))]) DBI::dbExecute(con, s)
  collect(sql)
}

#' Build a study's analytic data
#'
#' @param con a connection from [pe_build_db()]
#' @param study a valid `pe_study`
#' @param lib from [lib_load()]
#' @param codesets optional named list of extra code sets (tests)
#' @return a list: `data` (tibble, one row per unit; column per variable),
#'   `flow` (tibble: step_order, step, n_units, n_patients), `sql`, `checks`
#'   (feasibility rows that need the orders themselves, pathway B; or NULL)
#' @keywords internal
build_analytic <- function(con, study, lib = lib_load(), codesets = list()) {
  lib <- lib_for_study(study, lib)
  .with_study(con, study, lib, codesets, steps = NULL, collect = function(sql) {
    for (s in sql) DBI::dbExecute(con, s)
    data <- tibble::as_tibble(DBI::dbGetQuery(con, "select * from s_analytic order by patient_id, t0, unit_id"))
    flow <- tibble::as_tibble(DBI::dbGetQuery(con, "select * from s_flow order by step_order"))
    if ("insurance" %in% .study_vars(study)) {
      src <- DBI::dbGetQuery(con, "select source, count(*)::double as n from s_var_insurance group by 1")
      attr(data, "insurance_source") <- vapply(c("admission", "lookback", "none"), function(k) {
        sum(src$n[src$source == k])
      }, 0)
    }
    checks <- .set_drug_checks(con, study, lib)
    if (.is_duration(study)) {
      data <- .duration_outcome(data, study, lib)
      checks <- rbind(checks, .known_course_check(con, study, data))
    }
    ov <- lib[[study$outcome$variable]]
    if (identical(ov$template, "med_start_after") && nrow(data)) {
      open <- DBI::dbGetQuery(con, "select unit_id from s_units where discharge_date is null")$unit_id
      data$started_early <- is.na(data[[study$outcome$variable]]) & (!is.null(ov$params$days) | !data$unit_id %in% open)
      checks <- rbind(checks, .early_start_check(data, study, lib))
    }
    if (isTRUE(ov$marks_early) && nrow(data)) {
      early <- DBI::dbGetQuery(con, sprintf("select unit_id from s_var_%s where early", ov$id))$unit_id
      data$started_early <- data$unit_id %in% early
      checks <- rbind(checks, .early_start_check(data, study, lib))
    }
    if (identical(study$eligibility$admission_types, "nonelective")) checks <- rbind(checks, .admission_type_check(con))
    if (identical(study$pathway, "tte") && nrow(data)) {
      reach <- .washout_reach(con, study$strategies$new_user_days)
      data$washout_covered <- reach$covered[match(data$unit_id, reach$unit_id)]
      checks <- rbind(checks, .washout_check(data$washout_covered))
    }
    list(data = data, flow = flow, sql = sql, checks = checks)
  })
}

# Non-elective only keeps admissions with no usable type (plan M6, call 6):
# say so when they are more than a few.
.admission_type_check <- function(con) {
  share <- DBI::dbGetQuery(con, sprintf(paste(
    "select avg((m.label is null)::integer)::double as s from s_units u join std_encounters e using (encounter_id)",
    "left join (select distinct upper(trim(label)) as label from %s) m on m.label = upper(trim(e.encounter_admission_type))"),
    .cs_table(PE_ADMISSION_TYPE_SET)))$s
  if (is.na(share)) return(NULL)
  bad <- share > PE_MAX_UNKNOWN_TYPE_SHARE
  pct <- as.integer(100 * PE_MAX_UNKNOWN_TYPE_SHARE)
  .feas_row("admission_type", round(100 * share, 1), pct, if (bad) "soft_fail" else "pass",
    if (bad) sprintf(paste("More than %d%% of admissions have no usable admission type. They were kept, so some elective admissions may be included."), pct) else
      sprintf("An admission type is recorded for at least %d%% of admissions.", 100L - pct))
}

#' Count a study's admissions by exposure group (screen 4, plan M6)
#'
#' The same compiled SQL as the analysis, so P, I and C can't be defined
#' twice. Exposure groups only: never the outcome.
#' @inheritParams build_analytic
#' @return a tibble: `group`, `n`, comparison group first; `group` is NA when
#'   the exposure is a number, so there is one row
#' @keywords internal
count_groups <- function(con, study, lib = lib_load(), codesets = list()) {
  study$describe <- list()
  lib <- lib_for_study(study, lib)
  ex <- study$exposure$variable
  steps <- c("cand", "units", "at_risk_pre", "at_risk", PE_COMORB_STEPS, "reach", paste0("var_", .with_parts(study, ex)))
  .with_study(con, study, lib, codesets, steps = steps, collect = function(sql) {
    d <- DBI::dbGetQuery(con, sprintf("select value from s_units left join s_var_%s using (unit_id)", ex))
    g <- .an_exposure_groups(d$value, ex, lib[[ex]]$kind, lib[[ex]]$levels)
    if (is.null(g$g)) return(tibble::tibble(group = NA_character_, n = as.double(nrow(d))))
    tibble::tibble(group = g$levels, n = as.double(table(g$g)))
  })
}

#' Count a study's units (the live count on the eligibility screen)
#'
#' @inheritParams build_analytic
#' @return a named numeric vector: `units`, `patients`
#' @keywords internal
count_units <- function(con, study, lib = lib_load(), codesets = list()) {
  .with_study(con, study, lib, codesets, steps = c("cand", "units", "units_all", "new_user", "course", "received", "at_risk_pre", "at_risk"), collect = function(sql) {
    r <- DBI::dbGetQuery(con, "select count(*)::double as units, count(distinct patient_id)::double as patients from s_units")
    c(units = r$units, patients = r$patients)
  })
}
