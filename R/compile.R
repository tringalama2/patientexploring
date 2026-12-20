# Compile a study into SQL text, run nothing (dev spec 5.3). The SQL can be
# snapshot-tested, shown to a reviewer, and saved with an export.

.cs_table <- function(id) {
  if (!.lib_id_ok(id)) stop("bad code set id: ", id)
  paste0("codeset_", id)
}
# Join condition between a registered code set (alias c) and a code column.
.cs_match <- function(col) {
  sprintf("((c.match = 'prefix' and starts_with(%s, c.code)) or (c.match = 'exact' and %s = c.code))", col, col)
}
.fill <- function(sql, vals) {
  as.character(glue::glue(sql, .envir = list2env(vals), .open = "{{", .close = "}}"))
}

# Variables a study needs, in run order: exposure, outcome, covariates.
.study_vars <- function(study) {
  unique(c(study$exposure$variable, study$outcome$variable, as.character(unlist(study$covariates))))
}

# Code sets a study needs: index, exclusions, and those of its variables.
.study_codesets <- function(study, lib) {
  vs <- unlist(lapply(.study_vars(study), function(v) lib[[v]]$params$codeset))
  unique(c(study$eligibility$index_codeset, as.character(unlist(study$eligibility$exclusions)), vs))
}

#' Compile a study to SQL
#'
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @param extra_codesets ids of code sets supplied at run time (tests)
#' @return a named character vector of SQL statements in run order:
#'   `cand`, `units`, `flow`, `var_<id>` for each variable, `analytic`
#' @keywords internal
compile_study <- function(study, lib = lib_load(), extra_codesets = character()) {
  v <- study_validate(study, lib, extra_codesets)
  if (!v$ok) {
    stop(structure(
      class = c("pe_invalid_study", "error", "condition"),
      list(message = paste(c("The study has problems:", paste("-", v$errors)), collapse = "\n"),
           call = NULL, errors = v$errors)
    ))
  }
  e <- study$eligibility
  bounds <- timing_t0_bounds(timing_horizon(lib[[study$outcome$variable]]))
  excl <- as.character(unlist(e$exclusions))
  excl_sql <- if (length(excl)) {
    paste(sprintf(
      "select x.encounter_id from d_admission_dx x join %s c on %s where x.poa_present",
      vapply(excl, .cs_table, ""), .cs_match("x.icd10_norm")
    ), collapse = "\n  union\n  ")
  } else {
    "select null::varchar as encounter_id where false"
  }
  index_only <- identical(study$unit, "index_admission")

  out <- c(
    cand = .fill(.pe_sql("cand", "study"), list(
      index_set = .cs_table(e$index_codeset), match_x = .cs_match("x.icd10_norm"),
      excl_sql = excl_sql,
      rule_expr = if (identical(e$dx_position, "principal")) "coded.any_principal" else "coded.any_poa",
      include_obs = if (isTRUE(e$include_observation)) "true" else "false",
      t0_min = format(bounds[1]), t0_max = format(bounds[2]),
      age_min = as.integer(e$age_min %||% 0L), age_max = as.integer(e$age_max %||% 999L)
    )),
    units = .fill(.pe_sql("units", "study"), list(index_filter = if (index_only) "rn = 1" else "true")),
    flow = .fill(.pe_sql("flow", "study"), list(
      type_label = if (isTRUE(e$include_observation)) "Admission or observation stay" else "Inpatient admission",
      last_step = if (index_only) {
        "union all\nselect 7, 'First qualifying admission per patient', count(*), count(distinct patient_id)\nfrom s_units"
      } else {
        ""
      }
    ))
  )

  ids <- .study_vars(study)
  for (id in ids) {
    var <- lib[[id]]
    p <- var$params
    body <- .fill(.pe_sql(var$template, "var"), list(
      units = "s_units", lookback = PE_LOOKBACK_DAYS, age_cap = PE_AGE_CAP,
      days = as.integer(p$days %||% 0L),
      codeset = if (!is.null(p$codeset)) .cs_table(p$codeset) else "",
      match_x = .cs_match("x.icd10_norm"), match_d = .cs_match("d.icd10_norm")
    ))
    out[[paste0("var_", id)]] <- sprintf("create or replace temp table s_var_%s as\n%s", id, body)
  }

  cols <- vapply(ids, function(id) sprintf('v_%s.value as "%s"', id, id), "")
  joins <- vapply(ids, function(id) sprintf("left join s_var_%s v_%s using (unit_id)", id, id), "")
  out[["analytic"]] <- paste0(
    "create or replace temp table s_analytic as\nselect u.unit_id, u.patient_id, u.t0,\n       ",
    paste(cols, collapse = ",\n       "), "\nfrom s_units u\n", paste(joins, collapse = "\n")
  )
  structure(out, class = c("pe_sql", "character"))
}
