# Pathway B strategies (plan M5 task 1): study spec, timing rules, SQL.

test_that("a new pathway B study has the default strategy settings and analysis", {
  s <- study_new("tte")
  expect_equal(s$strategies$control, "none")
  expect_equal(s$strategies$grace_days, PE_GRACE_DAYS)
  expect_equal(s$strategies$new_user_days, PE_NEW_USER_DAYS)
  expect_equal(s$analysis, list(estimand = "ATE", method = "iptw_stabilized"))
  expect_null(study_new()$strategies)
  expect_true(study_validate(t5_study(), lib_load())$ok)
})

test_that("timing rules for strategies refuse out-of-range grace and washout", {
  expect_null(timing_check_strategy(2L, 365L))
  expect_match(timing_check_strategy(-1L, 365L), "grace")
  expect_match(timing_check_strategy(PE_GRACE_MAX + 1L, 365L), "grace")
  expect_match(timing_check_strategy(2L, 0L), "new")
})

test_that("pathway B studies are refused when the strategy, unit or outcome don't fit", {
  lib <- lib_load()
  s <- t5_study(); s$strategies$treat <- NULL
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "treatment")
  s <- t5_study(); s$strategies$treat <- "pe_i26_v1"
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "treatment")
  s <- t5_study(); s$strategies$grace_days <- 31L
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "grace")
  s <- t5_study(); s$unit <- "all_admissions"
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "first")
  s <- t5_study(); s$outcome$variable <- "los"
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "yes/no")
  s <- t5_study(); s$exposure$variable <- "cirrhosis"
  expect_match(paste(study_validate(s, lib)$errors, collapse = " "), "exposure")
})

test_that("an older or hand-made pathway B file gets default strategy settings, and bad ones are refused", {
  s <- unclass(t5_study()); s$strategies$grace_days <- NULL; s$analysis <- NULL
  f <- study_fill_defaults(s)
  expect_equal(f$strategies$grace_days, PE_GRACE_DAYS)
  expect_equal(f$analysis$method, "iptw_stabilized")
  s <- unclass(t5_study()); s$strategies$grace_days <- "two"
  expect_null(study_fill_defaults(s))
  s <- unclass(t5_study()); s$strategies <- "tavr"
  expect_null(study_fill_defaults(s))
})

test_that("T5 compiles to the same SQL as last time", {
  expect_snapshot(cat(compile_study(tavr_study(), lib_load()), sep = "\n\n"))
})

test_that("the medication T5 compiles to the same SQL as last time", {
  expect_snapshot(cat(compile_study(t5_study(), lib_load()), sep = "\n\n"))
})

test_that("the arm is set by the procedure date within the grace period, and prevalent users are dropped", {
  r <- build_analytic(pe_t5_con(), tavr_study(), lib_load())
  d <- r$data
  expect_true(all(c("treated", "treated_day", "died_in_grace") %in% names(d)))
  expect_true(all(d$treated_day[d$treated] %in% 0:2))
  late <- !d$treated & !is.na(d$treated_day)
  expect_gt(sum(late), 0) # treated after the grace period stays in the control arm (ITT)
  expect_true(all(d$treated_day[late] > 2))
  expect_gt(sum(d$treated), 50)
  expect_gt(sum(!d$treated), 50)
  nu <- r$flow[grepl("new user|before admission", r$flow$step, ignore.case = TRUE), ]
  expect_equal(nrow(nu), 1L)
  prev <- r$flow$n_units[nrow(r$flow) - 1L]
  expect_lt(nu$n_units, prev) # some prevalent users were dropped
  expect_equal(nu$n_units, nrow(d))
})

test_that("the outcome can't be the treatment itself (review I3)", {
  lib <- lib_load()
  tavr_out <- names(Filter(function(v) identical(v$params$codeset, "tavr_cpt_v1") && "outcome" %in% v$roles, lib))
  expect_gt(length(tavr_out), 0)
  s <- tavr_study(); s$outcome$variable <- tavr_out[1]
  v <- study_validate(s, lib)
  expect_false(v$ok)
  expect_match(paste(v$errors, collapse = " "), "the treatment itself")
  expect_false(tavr_out[1] %in% outcome_choices(lib, tavr_study())$id)
})

# Hand-built medication orders for the medication strategy SQL (plan M5b
# task 3, Review Focus 1-4). Two patients: p1 has two overlapping admissions.
.med_con <- function(orders, grace = 1L, washout = 90L) {
  con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbExecute(con, "create table s_units_all as select * from (values
    ('u1', 'p1', 'e1', date '2023-01-10'), ('u2', 'p2', 'e3', date '2023-01-10'))
    t(unit_id, patient_id, encounter_id, t0)")
  DBI::dbExecute(con, "create table s_units as select * from s_units_all")
  DBI::dbExecute(con, "create table d_admissions as select * from (values
    ('e1', false, date '2023-01-20'), ('e3', false, date '2023-01-20'))
    t(encounter_id, inhospital_death, discharge_date)")
  DBI::dbExecute(con, "create table std_patients as select 'p1' as patient_id, null::date as patient_death_date")
  cols <- c("patient_id", "medication_orders_encounter_id", "medication_order_mode",
    "medication_pharmaceutical_class", "medication_generic_name", "medication_route",
    "medication_order_start_date", "medication_order_discontinued_date", "medication_order_end_date")
  orders <- as.data.frame(orders, stringsAsFactors = FALSE)
  names(orders) <- cols
  for (d in cols[7:9]) orders[[d]] <- as.Date(orders[[d]])
  DBI::dbWriteTable(con, "std_medication_orders", orders)
  duckdb::duckdb_register(con, "codeset_glucocorticoid_systemic_v1",
    patientexploring:::.normalize_codeset(lib_codeset("glucocorticoid_systemic_v1")))
  strat <- list(treat = "glucocorticoid_systemic_v1", grace_days = grace, new_user_days = washout)
  sql <- patientexploring:::.strategy_sql(strat)
  DBI::dbExecute(con, sql[["new_user"]])
  DBI::dbExecute(con, sql[["var_strategy"]])
  out <- DBI::dbGetQuery(con, "select u.unit_id, v.treated, v.treated_day from s_units u
    left join s_var_strategy v using (unit_id) order by u.unit_id")
  DBI::dbDisconnect(con, shutdown = TRUE)
  out
}
.ord <- function(pt, enc, start, mode = "Inpatient", route = "Oral", cls = "GLUCOCORTICOIDS", disc = NA, end = NA) {
  list(pt, enc, mode, cls, "PREDNISONE", route, start, disc, end)
}
.ords <- function(...) as.data.frame(do.call(rbind, lapply(list(...), function(o) as.data.frame(o, col.names = paste0("v", 1:9)))))

test_that("a medication order counts only from T0 to the end of the grace period (focus 1)", {
  r <- .med_con(.ords(
    .ord("p1", "e1", "2023-01-09"), # continued home medication before T0
    .ord("p1", "e1", NA),           # no start date
    .ord("p2", "e3", "2023-01-11")  # day 1: in grace
  ), washout = 0L) # with a washout the home medication would drop u1 as a prevalent user
  expect_equal(r$treated, c(FALSE, TRUE))
  expect_equal(r$treated_day, c(NA, 1))
})

test_that("a cancelled order (discontinued before its start) does not count (focus 2)", {
  r <- .med_con(.ords(
    .ord("p1", "e1", "2023-01-10", disc = "2023-01-09"),
    .ord("p2", "e3", "2023-01-10", disc = "2023-01-10")
  ))
  expect_equal(r$treated, c(FALSE, TRUE))
})

test_that("only orders on the study admission's encounter, in inpatient mode, set the arm (focus 3)", {
  r <- .med_con(.ords(
    .ord("p1", "e2", "2023-01-10"),                    # overlapping other admission
    .ord("p2", "e3", "2023-01-10", mode = "Outpatient")
  ))
  expect_equal(r$treated, c(FALSE, FALSE))
})

test_that("route and class labels match whatever their case or spacing, and inhaled routes don't count (focus 4)", {
  r <- .med_con(.ords(
    .ord("p1", "e1", "2023-01-10", route = " oral ", cls = "glucocorticoids"),
    .ord("p2", "e3", "2023-01-10", route = "Inhalation")
  ))
  expect_equal(r$treated, c(TRUE, FALSE))
})

test_that("any matching order in the washout drops the unit, whatever its mode or encounter", {
  r <- .med_con(.ords(
    .ord("p1", "e0", "2022-12-01", mode = "Outpatient"), # 40 days before: prevalent user
    .ord("p2", "e4", "2022-09-01", mode = "Outpatient")  # 131 days before: outside 90-day washout
  ))
  expect_equal(r$unit_id, "u2")
  r <- .med_con(.ords(.ord("p1", "e1", "2023-01-09"))) # home medication continued on the admission
  expect_equal(r$unit_id, "u2")
})

test_that("a CPT strategy warns when every billed date sits on the admission day (focus 5)", {
  d <- tibble::tibble(x = 1)
  attr(d, "billing_dates") <- c(lines = 120, off_day0 = 0)
  r <- patientexploring:::.feas_billing_dates(d)
  expect_equal(r$check, "billing_dates")
  expect_equal(r$status, "soft_fail")
  expect_match(r$message, "billing dates")
  attr(d, "billing_dates") <- c(lines = 120, off_day0 = 30)
  expect_equal(patientexploring:::.feas_billing_dates(d)$status, "pass")
  attr(d, "billing_dates") <- NULL # a medication strategy: no check
  expect_null(patientexploring:::.feas_billing_dates(d))
})

test_that("the billing-date counts come with a CPT strategy's analytic data", {
  r <- build_analytic(pe_t5_con(), tavr_study(), lib_load())
  bd <- attr(r$data, "billing_dates")
  expect_named(bd, c("lines", "off_day0"))
  expect_gt(bd[["lines"]], 0)
})

test_that("the medication T5 sets arms from orders in the 1-day grace period and drops prevalent users", {
  r <- build_analytic(pe_t5_con(), t5_study(), lib_load())
  d <- r$data
  expect_null(attr(d, "billing_dates"))
  expect_true(all(d$treated_day[d$treated] %in% 0:1))
  late <- !d$treated & !is.na(d$treated_day)
  expect_gt(sum(late), 0) # ordered after the grace period: comparison group (ITT)
  expect_gt(sum(d$treated), 50)
  nu <- r$flow[grepl("New users", r$flow$step), ]
  expect_lt(nu$n_units, r$flow$n_units[nrow(r$flow) - 1L])
  ex <- r$flow[grepl("exclusion", r$flow$step), ]
  expect_lt(ex$n_units, r$flow$n_units[ex$step_order - 1L]) # COVID-19 excluded
})

test_that("a long-running order that started before the washout but runs into it drops the unit (review I1)", {
  r <- .med_con(.ords(
    .ord("p1", "e0", "2022-06-01", mode = "Outpatient", end = "2023-06-01"), # chronic prednisone, still open
    .ord("p2", "e4", "2022-06-01", mode = "Outpatient", end = "2022-07-01")  # ended long before the washout
  ))
  expect_equal(r$unit_id, "u2")
  r <- .med_con(.ords(
    .ord("p1", "e0", "2022-06-01", mode = "Outpatient", end = "2023-06-01", disc = "2022-07-01") # stopped early
  ))
  expect_equal(r$unit_id, c("u1", "u2"))
})
