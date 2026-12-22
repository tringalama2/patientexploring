# Compile a study into SQL text, run nothing (dev spec 5.3). The SQL can be
# snapshot-tested, shown to a reviewer, and saved with an export.

.cs_table <- function(id) {
  if (!.lib_id_ok(id)) stop("bad code set id: ", id)
  paste0("codeset_", id)
}
# Where-clause for medication orders (alias m) that match a medication code
# set (plan M5b): a class or generic-name row, and a route row when the set has
# any; labels trimmed and upper-cased; a start date; not cancelled (discontinued
# before its start date). A generic-name row matches exactly or, with match
# "prefix", the start of the name (real names can carry strength and form,
# e.g. the PEDB dictionary's "propofol 10 mg/mL intravenous emulsion"). When
# the generic name is blank the order name stands in: IV and compounded
# orders in the Fresno export have a blank generic name, with the drug only in
# medication_name (cocci-cohort 04_treatment.sql).
.med_match <- function(set) {
  gen <- "upper(trim(coalesce(nullif(trim(m.medication_generic_name), ''), m.medication_name)))"
  sprintf(paste0(
    "m.medication_order_start_date is not null\n",
    "    and (m.medication_order_discontinued_date is null or m.medication_order_discontinued_date >= m.medication_order_start_date)\n",
    "    and exists (select 1 from %1$s c where (c.field = 'pharm_class' and c.value = upper(trim(m.medication_pharmaceutical_class)))\n",
    "      or (c.field = 'generic_name' and (c.value = %2$s or (c.match = 'prefix' and starts_with(%2$s, c.value)))))\n",
    "    and (not exists (select 1 from %1$s c where c.field = 'route')\n",
    "      or exists (select 1 from %1$s c where c.field = 'route' and c.value = upper(trim(m.medication_route))))"
  ), set, gen)
}

# The same, for a set the investigator built (plan M8): classes at any level
# or drugs (names without strength and form, .drug_expr()), minus the ones
# left out, and only the routes ticked (or all but the ones left out). A left-out drug wins over an included
# class.
.med_match_custom <- function(set) {
  blank <- function(col) sprintf("coalesce(nullif(upper(trim(m.%s)), ''), '%s')", col, PE_NO_CLASS)
  drug <- .drug_expr("m")
  route <- sprintf("coalesce(nullif(upper(trim(m.medication_route)), ''), '%s')", PE_NO_ROUTE)
  hit <- paste0(
    "((c.field = 'therapeutic_class' and c.value = ", blank("medication_therapeutic_class"), ")\n",
    "      or (c.field = 'pharm_class' and c.value = ", blank("medication_pharmaceutical_class"), ")\n",
    "      or (c.field = 'pharm_subclass' and c.value = ", blank("medication_pharmaceutical_subclass"), ")\n",
    "      or (c.field = 'drug' and (c.value = ", drug, "\n        or (c.match = 'prefix' and starts_with(", drug, ", c.value)))))")
  paste0(
    "m.medication_order_start_date is not null\n",
    "    and (m.medication_order_discontinued_date is null or m.medication_order_discontinued_date >= m.medication_order_start_date)\n",
    "    and exists (select 1 from ", set, " c where c.include and ", hit, ")\n",
    "    and not exists (select 1 from ", set, " c where c.field <> 'route' and not c.include and ", hit, ")\n",
    "    and not exists (select 1 from ", set, " c where c.field = 'route' and not c.include and c.value = ", route, ")\n",
    "    and (not exists (select 1 from ", set, " c where c.field = 'route' and c.include)\n",
    "      or exists (select 1 from ", set, " c where c.field = 'route' and c.include and c.value = ",
    route, "))")
}

# The matching rule for one of a study's medication sets, shipped or custom.
.med_match_for <- function(study, id) {
  cs <- .codesets_for(study)
  i <- match(id, cs$id)
  if (!identical(cs$kind[i], "medication")) stop("not a medication set: ", id)
  if (identical(cs$role[i], "custom_medication")) .med_match_custom(.cs_table(id)) else .med_match(.cs_table(id))
}

# The new-user and arm SQL for a pathway B strategy. Strategies are medication
# sets only: Fresno billing dates are all the admission day, so a billed
# procedure can't be timed (checks 19-20; TAVR removed, Steve 2026-12-21).
.strategy_sql <- function(study, disch = FALSE) {
  strat <- study$strategies
  set <- .cs_table(strat$treat)
  m <- .med_match_for(study, strat$treat)
  ctl <- strat$control %||% "none"
  active <- !identical(ctl, "none")
  if (!active && !disch) {
    return(list(
      new_user = .fill(.pe_sql("new_user_med", "study"), list(
        treat_set = set, med_match = m, new_user_days = as.integer(strat$new_user_days))),
      var_strategy = .fill(.pe_sql("strategy_med", "study"), list(
        treat_set = set, med_match = m, grace_days = as.integer(strat$grace_days)))
    ))
  }
  # Plan M7: an active comparator and/or time zero at discharge.
  m_ctl <- if (active) .med_match_for(study, ctl)
  grace <- as.integer(strat$grace_days)
  m_all <- if (active) sprintf("((%s)\n    or (%s))", m, m_ctl) else m
  out <- list(
    new_user = .fill(.pe_sql("new_user_med", "study"), list(
      treat_set = set, med_match = m_all, new_user_days = as.integer(strat$new_user_days))),
    var_strategy = .fill(.pe_sql("strategy_med2", "study"), list(
      treat_hits = .med_hits(m, "s_units", disch, grace),
      grace_death = if (disch) "false" else sprintf(paste0(
        "(coalesce(a.inhospital_death, false) and a.discharge_date <= u.t0 + %1$d)\n",
        "         or coalesce(p.death_date >= u.t0 and p.death_date <= u.t0 + %1$d, false)"), grace)))
  )
  if (active) {
    out$new_user <- sub("create or replace temp table s_units as", "create or replace temp table s_units_nu as", out$new_user, fixed = TRUE)
    out$received <- paste0(
      "-- received: an active comparator keeps only units that received one of the\n",
      "-- two strategies in the treatment window (plan M7, call 1).\n",
      "create or replace temp table s_units as\nselect u.* from s_units_nu u\nwhere u.unit_id in (\n",
      "select unit_id from (\n", .med_hits(m, "s_units_nu", disch, grace), "\n) h1\nunion\n",
      "select unit_id from (\n", .med_hits(m_ctl, "s_units_nu", disch, grace), "\n) h2\n)")
  }
  out
}

# Units with an order matching `m` in the treatment window, and the first day
# (from admission) of such an order. Time zero at admission: an inpatient
# order on the admission starting in [T0, T0 + grace]. Time zero at discharge
# (plan M7, call 2): any order on the admission encounter, inpatient or a
# discharge prescription, that starts in the stay or was ordered in it.
.med_hits <- function(m, units, disch, grace) {
  if (disch) {
    sprintf(paste0(
      "  select u.unit_id, min(date_diff('day', u.t0, m.medication_order_start_date)) as day\n",
      "  from %s u\n",
      "  join std_medication_orders m on m.patient_id = u.patient_id and m.medication_orders_encounter_id = u.encounter_id\n",
      "  where %s\n",
      "    and m.medication_order_start_date >= u.t0\n",
      "    and (m.medication_order_start_date <= u.discharge_date\n",
      "      or m.medication_order_ordered_date between u.t0 and u.discharge_date)\n",
      "  group by u.unit_id"), units, m)
  } else {
    sprintf(paste0(
      "  select u.unit_id, min(date_diff('day', u.t0, m.medication_order_start_date)) as day\n",
      "  from %s u\n",
      "  join std_medication_orders m on m.patient_id = u.patient_id and m.medication_orders_encounter_id = u.encounter_id\n",
      "  where upper(trim(m.medication_order_mode)) = 'INPATIENT'\n",
      "    and %s\n",
      "    and m.medication_order_start_date >= u.t0\n",
      "  group by u.unit_id\n",
      "  having min(date_diff('day', u.t0, m.medication_order_start_date)) <= %d"), units, m, grace)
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

# Why each eligibility step drops admissions, in plain words, for the side
# boxes of the flow diagram (STROBE item 13; Steve, 2026-12-21).
.flow_reasons <- function(study, bounds, tte) {
  e <- study$eligibility
  day <- function(d) sub(" 0", " ", format(as.Date(d), "%B %d, %Y"))
  amin <- as.integer(e$age_min %||% 0L)
  amax <- as.integer(e$age_max %||% 999L)
  age <- if (amin > 0 && amax < 999) sprintf("Younger than %d or older than %d years", amin, amax) else
    if (amin > 0) sprintf("Younger than %d years", amin) else
    if (amax < 999) sprintf("Older than %d years", amax) else "Age not recorded"
  excl <- as.character(unlist(e$exclusions))
  cs <- .codesets_for(study)
  title_of <- function(id) {
    t <- cs$title[cs$id == id]
    if (length(t) && nzchar(t[1])) trimws(sub("\\s*\\([^)]*\\)\\s*$", "", t[1])) else id
  }
  titles <- vapply(excl, title_of, "")
  also <- as.character(unlist(e$also_required))
  principal <- identical(e$dx_position, "principal")
  list(
    rule_reason = if (!principal) "Index code not present on admission" else if (tte)
      "Index code not the principal diagnosis present on admission" else "Index code not the principal diagnosis",
    type_reason = if (isTRUE(e$include_observation)) "Not an inpatient admission or observation stay" else
      "Observation stay, not an inpatient admission",
    window_reason = sprintf("Admitted outside the study window (%s to %s)", day(bounds[1]), day(bounds[2])),
    age_reason = age,
    excl_reason = if (length(excl)) sprintf("Exclusion diagnosis present on admission (%s)", paste(titles, collapse = "; ")) else
      "Exclusion diagnosis present on admission",
    first = "Later admissions of the same patient (only the first qualifying admission counts)",
    new_user = if (!tte) "" else if (.active_comparator(study)) sprintf("%s or %s running in the %d days before admission (not new users)",
      .set_label(study, study$strategies$treat), .lc_first(.set_label(study, study$strategies$control)), as.integer(study$strategies$new_user_days)) else
      sprintf("Treated in the %d days before admission (not new users)", as.integer(study$strategies$new_user_days)),
    received = if (tte && .active_comparator(study)) sprintf("Received neither %s nor %s %s",
      .lc_first(.set_label(study, study$strategies$treat)), .lc_first(.set_label(study, study$strategies$control)),
      if (.tz_discharge(study)) "during the stay" else sprintf("within %s of admission", .n_days(study$strategies$grace_days))) else "",
    disch = "Died in hospital or discharged to hospice",
    also_titles = paste(.lc_first(vapply(also, title_of, "")), collapse = " and ")
  )
}

# Variables a study needs, in run order: exposure, outcome, covariates, then
# Table-1-only variables (`describe`).
.study_vars <- function(study) {
  unique(c(study$exposure$variable, study$outcome$variable, as.character(unlist(study$covariates)),
    as.character(unlist(study$describe))))
}

# Definitions that decide who is in the study (plan M8 part 2, screen 2).
.elig_vars <- function(study) {
  unique(as.character(unlist(c(study$eligibility$require_vars, study$eligibility$exclude_vars))))
}
.study_and_eligibility_vars <- function(study) unique(c(.study_vars(study), .elig_vars(study)))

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
  vs <- unlist(lapply(.with_parts(study, .study_and_eligibility_vars(study)), function(v) lib[[v]]$params$codeset))
  cm <- if (.study_needs_comorb(study, lib)) unname(PE_COMORB_CODESETS)
  unique(c(study$eligibility$index_codeset,
    if (identical(study$eligibility$admission_types, "nonelective")) PE_ADMISSION_TYPE_SET, as.character(unlist(study$eligibility$exclusions)),
    as.character(unlist(study$eligibility$also_required)), vs, cm,
    if (identical(study$pathway, "tte")) study$strategies$treat,
    if (identical(study$pathway, "tte") && .active_comparator(study)) study$strategies$control))
}

# Requiring or excluding a definition (plan M8 task 11). Each one is worked out
# for the admissions that pass every other rule, then added to s_cand as two
# flags: known, and met. "Not measured" is its own flow step, so a reader sees
# how many were lost for want of a result and how many didn't qualify.
.eligibility_sql <- function(study, lib, ids, before, var_sql) {
  build <- .with_parts(study, ids)
  q <- function(x) gsub("'", "''", x)
  sql <- c(elig_units = paste0("create or replace temp table s_elig_units as\n",
    "select encounter_id as unit_id, patient_id, encounter_id, t0, discharge_date\nfrom s_cand where ", before))
  if (any(vapply(build, function(v) identical(lib[[v]]$needs, "reach"), TRUE))) sql[["elig_reach"]] <- .reach_sql(PE_LOOKBACK_DAYS, "s_elig_units")
  for (id in build) sql[[paste0("elig_", id)]] <- sprintf("create or replace temp table s_elig_%s as\n%s", id, var_sql(id, "s_elig_units", "s_elig_"))
  excluded <- ids %in% as.character(unlist(study$eligibility$exclude_vars))
  met <- sprintf(ifelse(excluded, "coalesce(not e_%s.value, false)", "coalesce(e_%s.value, false)"), ids)
  sql[["elig_cand"]] <- paste0("create or replace temp table s_cand as\nselect c.*,\n       ",
    paste(sprintf("e_%1$s.value is not null as %1$s_known, %2$s as %1$s_ok", ids, met), collapse = ",\n       "),
    ",\n       ", paste(met, collapse = " and "), " as elig_ok\nfrom s_cand c\n",
    paste(sprintf("left join s_elig_%1$s e_%1$s on e_%1$s.unit_id = c.encounter_id", ids), collapse = "\n"))
  flow <- ""
  passed <- before
  n <- 0L
  add <- function(step, reason, flag) {
    passed <<- paste0(passed, " and ", flag)
    n <<- n + 1L
    flow <<- paste0(flow, sprintf("\nunion all\nselect %.3f, '%s', count(*), count(distinct patient_id), '%s'\nfrom s_cand where %s",
      6.8 + n / 1000, q(step), q(reason), passed))
  }
  for (i in seq_along(ids)) {
    v <- lib[[ids[i]]]
    t <- sprintf("\u201c%s\u201d", v$label)
    if (isTRUE(v$unknown_ok)) add(sprintf("%s could be worked out", t), sprintf("%s: %s", v$unknown_label %||% "Not known", t), paste0(ids[i], "_known"))
    if (excluded[i]) add(sprintf("Did not have %s", t), sprintf("Had %s", t), paste0(ids[i], "_ok")) else
      add(sprintf("Had %s", t), sprintf("Did not have %s", t), paste0(ids[i], "_ok"))
  }
  list(sql = sql, flow = flow)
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
  lib <- lib_for_study(study, lib)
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
  bounds <- timing_t0_bounds(if (anchored_t0) .study_horizon(study, ovar) else 0L)
  excl <- as.character(unlist(e$exclusions))
  also <- as.character(unlist(e$also_required))
  excl_sql <- if (length(excl)) {
    paste(sprintf(
      "select x.encounter_id from d_admission_dx x join %s c on %s where x.poa_not_no",
      vapply(excl, .cs_table, ""), .cs_match("x.icd10_norm")
    ), collapse = "\n  union\n  ")
  } else {
    "select null::varchar as encounter_id where false"
  }
  # ICU admission as an eligibility rule (Steve, 2026-12-21): from the
  # admitting unit in DEPARTMENTS. A stay with no admitting unit can't be
  # placed, so either limit drops it.
  icu_rule <- e$icu_admission %||% "any"
  icu_join <- if (identical(icu_rule, "any")) "" else .fill(paste0(
    "left join (\n  select departments_encounter_id as encounter_id,\n",
    "         bool_or(regexp_matches(upper(department_name), '{{icu_regex}}')) as is_icu\n",
    "  from std_departments where upper(trim(department_type)) = '{{admit_type}}'\n",
    "  group by 1\n) icu using (encounter_id)"
  ), list(icu_regex = PE_ICU_UNIT_REGEX, admit_type = PE_DEPT_ADMIT_TYPE))
  icu_expr <- switch(icu_rule, any = "true", icu_only = "coalesce(icu.is_icu, false)",
    no_icu = "coalesce(not icu.is_icu, false)")
  # Non-elective only (plan M6): the admission type's label through a mapping.
  # A blank or unmapped type stays in, and .admission_type_check() warns when
  # there are many.
  nonelective <- identical(e$admission_types %||% "all", "nonelective")
  atype_and <- if (nonelective) " and atype_ok" else ""
  elig <- .elig_vars(study)
  index_only <- identical(study$unit, "index_admission")
  tte <- identical(study$pathway, "tte")
  disch <- tte && .tz_discharge(study)
  active <- tte && .active_comparator(study)
  duration <- .is_duration(study)
  strat <- study$strategies

  dept_slots <- list(icu_regex = PE_ICU_UNIT_REGEX, admit_type = PE_DEPT_ADMIT_TYPE)
  # Slots of the medication templates (plan M8); empty for other variables.
  med_slots <- function(var) {
    med <- startsWith(var$template, "med_")
    p <- var$params
    list(
      med_match = if (med) .med_match_for(study, p$codeset) else "",
      active_at_t0 = .fill(.pe_sql("med_active_rule", "study"), list(lookback = PE_LOOKBACK_DAYS)),
      reach_ok = .reach_ok_sql(PE_LOOKBACK_DAYS), from_day = as.integer(p$from_day %||% 0L),
      # "within N days" counts any order; "during the stay" counts inpatient
      # orders, since a prescription written to go home with isn't in-hospital use
      window_end = if (is.null(p$days)) "u.discharge_date" else sprintf("u.t0 + %d", as.integer(p$days)),
      mode_rule = if (is.null(p$days)) "upper(trim(m.medication_order_mode)) = 'INPATIENT'" else "true")
  }
  # A variable's SQL over `units`. `prefix` names the tables of the parts a
  # combined definition is built from.
  var_sql <- function(id, units = "s_units", prefix = "s_var_") {
    var <- lib[[id]]
    p <- var$params
    lab <- startsWith(var$template, "lab_") || identical(var$template, "aki_kdigo")
    # A kidney injury counts from the day after admission; in a treatment
    # question, from the day after the grace period, like every lab outcome.
    if (identical(var$template, "aki_kdigo")) p$from_day <- if (tte) as.integer(strat$grace_days) + 1L else 1L
    combine <- identical(var$template, "combine")
    .fill(.pe_sql(var$template, "var"), utils::modifyList(med_slots(var), c(if (lab) .lab_slots(study, p, units), list(
      units = units, lookback = PE_LOOKBACK_DAYS, age_cap = PE_AGE_CAP,
      days = as.integer(p$days %||% 0L),
      codeset = if (!is.null(p$codeset)) .cs_table(p$codeset) else "",
      measure = .param_ok(p$measure, "^[A-Z_]+$"), weight = .param_ok(p$weight, "^[a-z][a-z0-9_]*$"),
      elix_measures = .cs_table(PE_COMORB_CODESETS[["elix_measures"]]),
      charlson_weights = .cs_table(PE_COMORB_CODESETS[["charlson_weights"]]),
      match_x = .cs_match("x.icd10_norm"), match_d = .cs_match("d.icd10_norm"),
      icu_regex = dept_slots$icu_regex, admit_type = dept_slots$admit_type,
      readmit_rule = if (identical(p$rule$position, "poa_any")) "x.poa_not_no" else "x.is_principal",
      combine_expr = if (combine) paste(sprintf("p_%s.value", p$parts), collapse = sprintf(" %s ", p$op)) else "",
      combine_early = if (combine) paste(ifelse(vapply(p$parts, function(q) isTRUE(lib[[q]]$marks_early), TRUE), sprintf("p_%s.early", p$parts), "false"),
        collapse = sprintf(" %s ", p$op)) else "",
      combine_joins = if (combine) paste(sprintf("left join %1$s%2$s p_%2$s using (unit_id)", prefix, p$parts), collapse = "\n") else "",
      aki_rise = .num_sql(PE_AKI_RISE), aki_ratio = .num_sql(PE_AKI_RATIO), aki_days = PE_AKI_DAYS
    ))))
  }

  out <- c(
    cand = .fill(.pe_sql("cand", "study"), list(
      index_set = .cs_table(e$index_codeset), match_x = .cs_match("x.icd10_norm"),
      excl_sql = excl_sql,
      rule_expr = if (!identical(e$dx_position, "principal")) "coded.any_poa"
        else if (identical(study$pathway, "tte")) "coded.any_principal_poa" else "coded.any_principal",
      include_obs = if (isTRUE(e$include_observation)) "true" else "false",
      t0_min = format(bounds[1]), t0_max = format(bounds[2]), followup = .followup_sql(ovar),
      age_min = as.integer(e$age_min %||% 0L), age_max = as.integer(e$age_max %||% 999L),
      icu_join = icu_join, icu_expr = icu_expr,
      atype_join = if (nonelective) sprintf(paste0("\nleft join (\n  select e.encounter_id, any_value(m.\"group\") as grp\n",
        "  from std_encounters e\n  join %s m on upper(trim(m.label)) = upper(trim(e.encounter_admission_type))\n",
        "  group by 1\n) atype using (encounter_id)"), .cs_table(PE_ADMISSION_TYPE_SET)) else "",
      atype_col = if (nonelective) ",\n       coalesce(atype.grp, 'unknown') <> 'elective' as atype_ok" else "",
      also_col = if (length(also)) paste0(",\n       ", paste(sprintf(
        "a.encounter_id in (select x.encounter_id from d_admission_dx x join %s c on %s where x.poa_not_no)",
        vapply(also, .cs_table, ""), .cs_match("x.icd10_norm")), collapse = "\n         and "), " as also_ok") else "",
      disch_col = if (disch) sprintf(paste0(",\n       (not coalesce(a.inhospital_death, false)\n",
        "        and not coalesce(regexp_matches(upper(a.discharge_disposition), '%s'), false)) as disch_ok"),
        PE_HOSPICE_DISPOSITION_REGEX) else ""
    )),
    units = .fill(.pe_sql("units", "study"), list(index_filter = if (index_only) "rn = 1" else "true",
      disch_filter = paste0(atype_and, if (length(also)) " and also_ok" else "", if (disch) " and disch_ok" else "",
        if (length(elig)) " and elig_ok" else "")))
  )
  if (length(elig)) {
    before <- paste0("rule_ok and type_ok and t0_ok and age_ok and excl_ok and icu_ok", atype_and,
      if (length(also)) " and also_ok" else "", if (disch) " and disch_ok" else "")
    es <- .eligibility_sql(study, lib, elig, before, var_sql)
    i <- match("cand", names(out))
    out <- c(out[seq_len(i)], es$sql, out[-seq_len(i)])
  }
  if (tte) {
    # Pathway B: new users only (dev spec 4.5), counted as flow step 8.
    out[["units_all"]] <- "create or replace temp table s_units_all as select * from s_units"
    strat_sql <- .strategy_sql(study, disch)
    out[["new_user"]] <- strat_sql[["new_user"]]
    if (duration) { # who started, and for how long (plan M8 part 3)
      out[["new_user"]] <- sub("create or replace temp table s_units as", "create or replace temp table s_units_nu as", out[["new_user"]], fixed = TRUE)
      dsql <- .duration_sql(study, .med_match_for(study, strat$treat))
      out[["course"]] <- dsql$course
      out[["received"]] <- dsql$received
    }
    if (active) out[["received"]] <- strat_sql[["received"]]
  }
  at_risk <- ovar$at_risk
  if (!is.null(at_risk)) {
    out[["at_risk_pre"]] <- "create or replace temp table s_units_pre_risk as select * from s_units"
    out[["at_risk"]] <- paste0(
      "delete from s_units where unit_id in (\n",
      .fill(.pe_sql(at_risk$template, "var"), c(list(units = "s_units"), dept_slots, med_slots(ovar))), "\n)"
    )
  }
  rs <- .flow_reasons(study, bounds, tte)
  q <- function(x) gsub("'", "''", x)
  first_adm <- sprintf(
    "union all\nselect 7, 'First qualifying admission per patient', count(*), count(distinct patient_id), '%s'\nfrom ",
    q(rs$first))
  out[["flow"]] <- .fill(.pe_sql("flow", "study"), c(lapply(rs[c("rule_reason", "type_reason", "window_reason", "age_reason", "excl_reason")], q), list(
    atype_step = if (!nonelective) "" else paste0(
      "union all\nselect 6.4, 'Non-elective admission', count(*), count(distinct patient_id), 'Elective admission'\n",
      "from s_cand where rule_ok and type_ok and t0_ok and age_ok and excl_ok and atype_ok\n"),
    icu_step = if (identical(icu_rule, "any")) "" else sprintf(paste0(
      "union all\nselect 6.5, '%s', count(*), count(distinct patient_id), '%s'\n",
      "from s_cand where rule_ok and type_ok and t0_ok and age_ok and excl_ok and icu_ok", atype_and
    ), if (identical(icu_rule, "icu_only")) "Admitted to the ICU" else "Not admitted to the ICU",
      q(if (identical(icu_rule, "icu_only")) "Not admitted to the ICU, or admitting unit not recorded" else
        "Admitted to the ICU, or admitting unit not recorded")),
    disch_step = paste0(
      if (!length(also)) "" else sprintf(paste0(
        "\nunion all\nselect 6.6, '%s', count(*), count(distinct patient_id), '%s'\n",
        "from s_cand where rule_ok and type_ok and t0_ok and age_ok and excl_ok and icu_ok", atype_and, " and also_ok"),
        q(sprintf("Also coded with %s", rs$also_titles)), q(sprintf("No %s present on admission", rs$also_titles))),
      if (!disch) "" else sprintf(paste0(
        "\nunion all\nselect 6.7, 'Alive at discharge, not to hospice', count(*), count(distinct patient_id), '%s'\n",
        "from s_cand where rule_ok and type_ok and t0_ok and age_ok and excl_ok and icu_ok%s and disch_ok"), q(rs$disch),
        paste0(atype_and, if (length(also)) " and also_ok" else "")),
      if (length(elig)) es$flow else ""),
    type_label = if (isTRUE(e$include_observation)) "Admission or observation stay" else "Inpatient admission",
    last_step = if (tte) {
      paste0(first_adm, "s_units_all\n", sprintf(
        "union all\nselect 8, 'New users: no %s in the %d days before admission', count(*), count(distinct patient_id), '%s'\nfrom %s",
        if (active) "treatment with either strategy" else "treatment", as.integer(strat$new_user_days), q(rs$new_user),
        if (active || duration) "s_units_nu" else "s_units"),
        if (duration) sprintf("\nunion all\nselect 8.5, '%s', count(*), count(distinct patient_id), '%s'\nfrom s_units",
          q(sprintf("Started %s within %s of admission", .lc_first(.strategy_label(study)), .n_days(strat$grace_days))),
          q(sprintf("Didn't start %s within %s of admission", .lc_first(.strategy_label(study)), .n_days(strat$grace_days)))) else "",
        if (active) sprintf(
          "\nunion all\nselect 8.5, 'Received one of the two strategies', count(*), count(distinct patient_id), '%s'\nfrom s_units",
          q(rs$received)) else "")
    } else if (index_only) {
      paste0(first_adm, "s_units")
    } else {
      ""
    }
  )))
  if (!is.null(at_risk)) {
    n_last <- if (active || duration) 9L else if (tte) 8L else if (index_only) 7L else 6L
    # the steps before this one count the units before the at-risk drop
    out[["flow"]] <- sub("from s_units\\s*$", "from s_units_pre_risk", out[["flow"]])
    out[["flow"]] <- paste0(out[["flow"]], sprintf(
      "\nunion all\nselect %d, '%s', count(*), count(distinct patient_id), '%s'\nfrom s_units",
      n_last + 1L, q(at_risk$label), q(at_risk$excluded %||% "Could not have the outcome")
    ))
  }
  out[["flow"]] <- paste0(
    "create or replace temp table s_flow as\n",
    "select (row_number() over (order by step_order))::integer as step_order, step, n_units, n_patients, reason\nfrom (\n",
    out[["flow"]], "\n) f"
  )

  if (.study_needs_comorb(study, lib)) {
    cs <- as.list(vapply(PE_COMORB_CODESETS, .cs_table, ""))
    for (st in PE_COMORB_STEPS) out[[st]] <- .fill(.pe_sql(st, "study"), c(cs, list(lookback = PE_LOOKBACK_DAYS)))
  }

  ids <- .study_vars(study)
  build <- .with_parts(study, ids) # each part before what is built from it
  if (any(vapply(build, function(v) identical(lib[[v]]$needs, "reach"), TRUE))) out[["reach"]] <- .reach_sql(PE_LOOKBACK_DAYS)
  for (id in build) {
    out[[paste0("var_", id)]] <- sprintf("create or replace temp table s_var_%s as\n%s", id, var_sql(id))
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
  if (duration) {
    cols <- c(.DURATION_COLS, cols)
    joins <- c("left join s_course c using (unit_id)", joins)
  }
  out[["analytic"]] <- paste0(
    "create or replace temp table s_analytic as\nselect u.unit_id, u.patient_id, u.t0,\n       ",
    paste(cols, collapse = ",\n       "), "\nfrom s_units u\n", paste(joins, collapse = "\n")
  )
  structure(out, class = c("pe_sql", "character"))
}
