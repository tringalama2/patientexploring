# Compile a study into SQL text, run nothing (dev spec 5.3). The SQL can be
# snapshot-tested, shown to a reviewer, and saved with an export.

.cs_table <- function(id) {
  if (!.lib_id_ok(id)) stop("bad code set id: ", id)
  paste0("codeset_", id)
}
# Where-clause for medication orders (alias m) that match a medication code
# set (plan M5b): a class or generic-name row, and a route row when the set has
# any; labels trimmed and upper-cased; a start date; not cancelled (discontinued
# before its start date).
.med_match <- function(set) {
  sprintf(paste0(
    "m.medication_order_start_date is not null\n",
    "    and (m.medication_order_discontinued_date is null or m.medication_order_discontinued_date >= m.medication_order_start_date)\n",
    "    and exists (select 1 from %1$s c where (c.field = 'pharm_class' and c.value = upper(trim(m.medication_pharmaceutical_class)))\n",
    "      or (c.field = 'generic_name' and c.value = upper(trim(m.medication_generic_name))))\n",
    "    and (not exists (select 1 from %1$s c where c.field = 'route')\n",
    "      or exists (select 1 from %1$s c where c.field = 'route' and c.value = upper(trim(m.medication_route))))"
  ), set)
}

# The new-user and arm SQL for a pathway B strategy, by the treatment code
# set's kind: billed CPT (`codes`) or medication orders (`medication`).
.strategy_sql <- function(strat) {
  cs <- lib_codesets()
  kind <- cs$kind[match(strat$treat, cs$id)]
  set <- .cs_table(strat$treat)
  if (identical(kind, "medication")) {
    m <- .med_match(set)
    list(
      new_user = .fill(.pe_sql("new_user_med", "study"), list(
        treat_set = set, med_match = m, new_user_days = as.integer(strat$new_user_days))),
      var_strategy = .fill(.pe_sql("strategy_med", "study"), list(
        treat_set = set, med_match = m, grace_days = as.integer(strat$grace_days)))
    )
  } else {
    match_b <- .cs_match("upper(trim(b.billing_procedure_code))")
    list(
      new_user = .fill(.pe_sql("new_user", "study"), list(
        treat_set = set, match_b = match_b, new_user_days = as.integer(strat$new_user_days))),
      var_strategy = .fill(.pe_sql("strategy", "study"), list(
        treat_set = set, match_b = match_b, grace_days = as.integer(strat$grace_days)))
    )
  }
}

# Join condition between a registered code set (alias c) and a code column.
.cs_match <- function(col) {
  sprintf("((c.match = 'prefix' and starts_with(%s, c.code)) or (c.match = 'exact' and %s = c.code))", col, col)
}
# A template parameter that is pasted into SQL must match `pattern`.
.param_ok <- function(x, pattern) {
  if (is.null(x)) return("")
  if (!is.character(x) || length(x) != 1L || !grepl(pattern, x)) stop("bad template parameter: ", x)
  x
}
.fill <- function(sql, vals) {
  as.character(glue::glue(sql, .envir = list2env(vals), .open = "{{", .close = "}}"))
}

# Variables a study needs, in run order: exposure, outcome, covariates, then
# Table-1-only variables (`describe`).
.study_vars <- function(study) {
  unique(c(study$exposure$variable, study$outcome$variable, as.character(unlist(study$covariates)),
    as.character(unlist(study$describe))))
}

# Shared comorbidity steps (plan M3 task 2): run once when any chosen
# variable has `needs: comorb`, in this order, with these code sets.
PE_COMORB_STEPS <- c("comorb_base", "comorb_elix", "comorb_charlson", "comorb_hfrs")
PE_COMORB_CODESETS <- c(
  elix_codes = "elix_ahrq_v2025", elix_measures = "elix_ahrq_v2025_measures",
  charlson_codes = "charlson_quan2005", charlson_weights = "charlson_weights",
  hfrs_codes = "hfrs_gilbert2018"
)
.study_needs_comorb <- function(study, lib) {
  any(vapply(.study_vars(study), function(v) identical(lib[[v]]$needs, "comorb"), TRUE))
}

# Code sets a study needs: index, exclusions, and those of its variables.
.study_codesets <- function(study, lib) {
  vs <- unlist(lapply(.study_vars(study), function(v) lib[[v]]$params$codeset))
  cm <- if (.study_needs_comorb(study, lib)) unname(PE_COMORB_CODESETS)
  unique(c(study$eligibility$index_codeset, as.character(unlist(study$eligibility$exclusions)), vs, cm,
    if (identical(study$pathway, "tte")) study$strategies$treat))
}

# Follow-up rule for the outcome (plan M3, decision 9): outcomes anchored at
# discharge need their whole window inside the data, counted from discharge.
.followup_sql <- function(var) {
  if (!identical(var$anchor %||% "t0", "discharge")) return("true")
  sprintf("coalesce(a.discharge_date + %d <= date '%s', false)", timing_horizon(var), format(PE_DATA_END))
}

#' Compile a study to SQL
#'
#' @param study a `pe_study`
#' @param lib from [lib_load()]
#' @param extra_codesets ids of code sets supplied at run time (tests)
#' @return a named character vector of SQL statements in run order:
#'   `cand`, `units`, `flow`, the comorbidity steps when needed,
#'   `var_<id>` for each variable, `analytic`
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
  ovar <- lib[[study$outcome$variable]]
  anchored_t0 <- !identical(ovar$anchor %||% "t0", "discharge")
  bounds <- timing_t0_bounds(if (anchored_t0) timing_horizon(ovar) else 0L)
  excl <- as.character(unlist(e$exclusions))
  excl_sql <- if (length(excl)) {
    paste(sprintf(
      "select x.encounter_id from d_admission_dx x join %s c on %s where x.poa_not_no",
      vapply(excl, .cs_table, ""), .cs_match("x.icd10_norm")
    ), collapse = "\n  union\n  ")
  } else {
    "select null::varchar as encounter_id where false"
  }
  index_only <- identical(study$unit, "index_admission")
  tte <- identical(study$pathway, "tte")
  strat <- study$strategies
  match_b <- .cs_match("upper(trim(b.billing_procedure_code))")

  out <- c(
    cand = .fill(.pe_sql("cand", "study"), list(
      index_set = .cs_table(e$index_codeset), match_x = .cs_match("x.icd10_norm"),
      excl_sql = excl_sql,
      rule_expr = if (!identical(e$dx_position, "principal")) "coded.any_poa"
        else if (identical(study$pathway, "tte")) "coded.any_principal_poa" else "coded.any_principal",
      include_obs = if (isTRUE(e$include_observation)) "true" else "false",
      t0_min = format(bounds[1]), t0_max = format(bounds[2]), followup = .followup_sql(ovar),
      age_min = as.integer(e$age_min %||% 0L), age_max = as.integer(e$age_max %||% 999L)
    )),
    units = .fill(.pe_sql("units", "study"), list(index_filter = if (index_only) "rn = 1" else "true"))
  )
  if (tte) {
    # Pathway B: new users only (dev spec 4.5), counted as flow step 8.
    out[["units_all"]] <- "create or replace temp table s_units_all as select * from s_units"
    strat_sql <- .strategy_sql(strat)
    out[["new_user"]] <- strat_sql[["new_user"]]
  }
  out[["flow"]] <- .fill(.pe_sql("flow", "study"), list(
    type_label = if (isTRUE(e$include_observation)) "Admission or observation stay" else "Inpatient admission",
    last_step = if (tte) {
      sprintf(paste0(
        "union all\nselect 7, 'First qualifying admission per patient', count(*), count(distinct patient_id)\nfrom s_units_all\n",
        "union all\nselect 8, 'New users: no treatment in the %d days before admission', count(*), count(distinct patient_id)\nfrom s_units"
      ), as.integer(strat$new_user_days))
    } else if (index_only) {
      "union all\nselect 7, 'First qualifying admission per patient', count(*), count(distinct patient_id)\nfrom s_units"
    } else {
      ""
    }
  ))

  if (.study_needs_comorb(study, lib)) {
    cs <- as.list(vapply(PE_COMORB_CODESETS, .cs_table, ""))
    for (st in PE_COMORB_STEPS) out[[st]] <- .fill(.pe_sql(st, "study"), c(cs, list(lookback = PE_LOOKBACK_DAYS)))
  }

  ids <- .study_vars(study)
  for (id in ids) {
    var <- lib[[id]]
    p <- var$params
    body <- .fill(.pe_sql(var$template, "var"), list(
      units = "s_units", lookback = PE_LOOKBACK_DAYS, age_cap = PE_AGE_CAP,
      days = as.integer(p$days %||% 0L),
      codeset = if (!is.null(p$codeset)) .cs_table(p$codeset) else "",
      measure = .param_ok(p$measure, "^[A-Z_]+$"), weight = .param_ok(p$weight, "^[a-z][a-z0-9_]*$"),
      elix_measures = .cs_table(PE_COMORB_CODESETS[["elix_measures"]]),
      charlson_weights = .cs_table(PE_COMORB_CODESETS[["charlson_weights"]]),
      match_x = .cs_match("x.icd10_norm"), match_d = .cs_match("d.icd10_norm"),
      match_b = match_b
    ))
    out[[paste0("var_", id)]] <- sprintf("create or replace temp table s_var_%s as\n%s", id, body)
  }

  if (tte) {
    out[["var_strategy"]] <- strat_sql[["var_strategy"]]
  }
  cols <- vapply(ids, function(id) sprintf('v_%s.value as "%s"', id, id), "")
  joins <- vapply(ids, function(id) sprintf("left join s_var_%s v_%s using (unit_id)", id, id), "")
  if (tte) {
    cols <- c("v_strategy.treated", "v_strategy.treated_day", "v_strategy.died_in_grace", cols)
    joins <- c("left join s_var_strategy v_strategy using (unit_id)", joins)
  }
  out[["analytic"]] <- paste0(
    "create or replace temp table s_analytic as\nselect u.unit_id, u.patient_id, u.t0,\n       ",
    paste(cols, collapse = ",\n       "), "\nfrom s_units u\n", paste(joins, collapse = "\n")
  )
  structure(out, class = c("pe_sql", "character"))
}
