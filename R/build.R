# Run a compiled study and collect the analytic data and flow counts
# (dev spec 5.3, 5.4). Only aggregate-sized results leave DuckDB.

.normalize_codeset <- function(df) {
  if (all(c("label", "group") %in% names(df))) {
    return(data.frame(label = trimws(df$label), group = trimws(df$group), stringsAsFactors = FALSE))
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
    for (t in c("s_analytic", paste0("s_var_", .study_vars(study)), "s_hfrs", "s_charlson", "s_elix",
                "s_dx_base", "s_flow", "s_reach", "s_units", "s_units_all", "s_units_pre_risk", "s_units_nu", "s_var_strategy", "s_cand")) {
      try(DBI::dbExecute(con, sprintf("drop table if exists %s", t)), silent = TRUE)
    }
    for (r in registered) try(duckdb::duckdb_unregister(con, r), silent = TRUE)
  }, add = TRUE)
  for (id in ids) {
    df <- codesets[[id]] %||% lib_codeset(id)
    duckdb::duckdb_register(con, .cs_table(id), .normalize_codeset(df))
    registered <- c(registered, .cs_table(id))
  }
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
    ov <- lib[[study$outcome$variable]]
    if (identical(ov$template, "med_start_after") && nrow(data)) {
      open <- DBI::dbGetQuery(con, "select unit_id from s_units where discharge_date is null")$unit_id
      data$started_early <- is.na(data[[study$outcome$variable]]) & (!is.null(ov$params$days) | !data$unit_id %in% open)
      checks <- rbind(checks, .early_start_check(data, study, lib))
    }
    if (identical(study$pathway, "tte") && nrow(data)) {
      reach <- .washout_reach(con, study$strategies$new_user_days)
      data$washout_covered <- reach$covered[match(data$unit_id, reach$unit_id)]
      checks <- rbind(checks, .washout_check(data$washout_covered))
    }
    list(data = data, flow = flow, sql = sql, checks = checks)
  })
}

#' Count a study's units (the live count on the eligibility screen)
#'
#' @inheritParams build_analytic
#' @return a named numeric vector: `units`, `patients`
#' @keywords internal
count_units <- function(con, study, lib = lib_load(), codesets = list()) {
  .with_study(con, study, lib, codesets, steps = c("cand", "units", "units_all", "new_user", "at_risk_pre", "at_risk"), collect = function(sql) {
    r <- DBI::dbGetQuery(con, "select count(*)::double as units, count(distinct patient_id)::double as patients from s_units")
    c(units = r$units, patients = r$patients)
  })
}
