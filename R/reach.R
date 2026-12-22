# Table reach (M8 design section 6, rule 9): does this download hold the
# medication history a baseline or washout needs? A limited export hides
# earlier orders, and "not found" must then read "not known", never "no".

# One row: where medication orders start, and whether enough patients have an
# order from a clinic encounter. The encounter kind comes from the order's own
# flag, or the encounters table when the flag is blank.
.reach_sql <- function() {
  sprintf(paste0(
    "create or replace temp table s_reach as\n",
    "with enc as (\n",
    "  select encounter_id, bool_or(coalesce(encounter_is_inpatient, false) or coalesce(is_ed_visit, false)) as hospital\n",
    "  from std_encounters where encounter_id is not null group by 1\n),\n",
    "clinic as (\n",
    "  select count(distinct m.patient_id)::double as n\n",
    "  from std_medication_orders m left join enc e on e.encounter_id = m.medication_orders_encounter_id\n",
    "  where not coalesce(m.medication_orders_encounter_is_inpatient, false) and not coalesce(e.hospital, false)\n),\n",
    "pts as (select count(distinct patient_id)::double as n from std_medication_orders)\n",
    "select (select quantile_disc(medication_order_start_date, %s) from std_medication_orders) as med_start,\n",
    "       coalesce(clinic.n / nullif(pts.n, 0), 0) as clinic_share,\n",
    "       coalesce(clinic.n / nullif(pts.n, 0), 0) >= %s as has_clinic\n",
    "from clinic, pts"), PE_REACH_QUANTILE, PE_MIN_CLINIC_SHARE)
}

# TRUE when the `days` before unit u's time zero are covered (s_reach r).
.reach_ok_sql <- function(days) {
  sprintf("coalesce(r.has_clinic and r.med_start <= u.t0 - %d, false)", as.integer(days))
}

# Pathway B: how many study units have a washout the download doesn't cover.
# Runs after the study's steps, while s_units exists.
.washout_reach <- function(con, days) {
  DBI::dbExecute(con, .reach_sql())
  on.exit(try(DBI::dbExecute(con, "drop table if exists s_reach"), silent = TRUE))
  DBI::dbGetQuery(con, sprintf("select u.unit_id, %s as covered from s_units u cross join s_reach r", .reach_ok_sql(days)))
}

# Checks on a pathway B study's medication sets that need the data (plan M8
# task 3): which drugs the treatment shares with the comparison treatment, the
# outcome or a covariate. Runs while the study's code sets are registered.
.shared_drugs <- function(con, study, a, b) {
  drugs <- function(id) sprintf(
    "select distinct %s as drug, coalesce(upper(trim(m.medication_route)), '') as route\n  from std_medication_orders m where %s",
    .drug_expr("m"), .med_match_for(study, id))
  r <- DBI::dbGetQuery(con, sprintf(paste0("with a as (%s), b as (%s), both_ as (select * from a intersect select * from b)\n",
    "select drug, (select count(*) from a)::double as n_a, (select count(*) from b)::double as n_b, (select count(*) from both_)::double as n_both\n",
    "from both_ group by drug order by drug"), drugs(a), drugs(b)))
  list(drugs = r$drug, identical = nrow(r) > 0 && r$n_both[1] == r$n_a[1] && r$n_both[1] == r$n_b[1])
}

.set_drug_checks <- function(con, study, lib) {
  if (!identical(study$pathway, "tte") || !length(study$custom_codesets)) return(NULL)
  st <- study$strategies
  some <- function(d) .fmt_list(c(tolower(utils::head(d, 5)), if (length(d) > 5) sprintf("%d more", length(d) - 5L)))
  out <- list()
  arms <- st$treat
  if (.active_comparator(study)) {
    arms <- c(arms, st$control)
    s <- .shared_drugs(con, study, st$treat, st$control)
    if (s$identical) {
      out$same <- .feas_row("same_drugs", length(s$drugs), 0, "hard_fail",
        "The two treatments match the same drugs in this download, so there is nothing to compare.")
    } else if (length(s$drugs)) {
      out$overlap <- .feas_row("shared_drugs", length(s$drugs), 0, "soft_fail",
        sprintf("Both treatments include %s. A patient with orders matching both counts in the intervention group.", some(s$drugs)))
    }
  }
  for (v in unique(c(study$outcome$variable, as.character(unlist(study$covariates))))) {
    if (!isTRUE(lib[[v]]$custom) || !startsWith(lib[[v]]$template, "med_")) next
    d <- unique(unlist(lapply(arms, function(a) .shared_drugs(con, study, a, lib[[v]]$params$codeset)$drugs)))
    if (length(d)) {
      out[[v]] <- .feas_row(paste0("treatment_in_", v), length(d), 0, "hard_fail",
        sprintf("%s includes %s, which is also part of a treatment being compared. Take it out of one of them.", lib[[v]]$label, some(d)))
    }
  }
  do.call(rbind, unname(out))
}

# The warning when many patients' washout can't be checked (rule 9).
.washout_check <- function(covered) {
  gap <- if (length(covered)) mean(!covered) else 0
  if (gap <= PE_MAX_UNKNOWN_HISTORY) return(NULL)
  .feas_row("washout_history", round(100 * gap), 100 * PE_MAX_UNKNOWN_HISTORY, "soft_fail",
    paste("For more than 20% of patients this download doesn't hold the medication history needed to confirm they were new users.",
      "Some may already have been on the treatment. Export medication orders for all encounters, clinic visits included, reaching back past the washout."))
}
