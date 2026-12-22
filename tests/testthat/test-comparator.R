# Comparing two treatments (an active comparator) with time zero at discharge:
# IV iron during the stay vs oral iron, in heart failure admissions, with
# readmission within 30 days. The synthetic data plant age confounding and no
# iron effect (true risk difference 0).

test_that("the study validates, and its rules refuse what they should", {
  lib <- lib_load()
  expect_true(study_validate(comparator_study(), lib)$ok)
  s <- comparator_study(); s$strategies$control <- s$strategies$treat
  expect_match(study_validate(s, lib)$errors, "are the same", all = FALSE)
  s <- comparator_study(); s$strategies$control <- s$eligibility$index_codeset
  expect_match(study_validate(s, lib)$errors, "comparison treatment must be a medication", all = FALSE)
  s <- comparator_study(); s$outcome$variable <- "death_30d"
  expect_match(study_validate(s, lib)$errors, "counted from discharge", all = FALSE)
  s <- comparator_study(); s$outcome$variable <- "death_30d_discharge"
  expect_true(study_validate(s, lib)$ok)
  a <- t1_study(); a$time_zero$anchor <- "discharge_date"
  expect_match(study_validate(a, lib)$errors, "treatment-decision questions only", all = FALSE)
  s <- comparator_study(); s$eligibility$also_required <- s$eligibility$exclusions <- list("cirrhosis_v1")
  expect_match(study_validate(s, lib)$errors, "both required and excluded", all = FALSE)
})

test_that("the study runs end to end: flow steps, groups, no grace sensitivity, weighting toward the truth", {
  r <- comparator_results()
  expect_s3_class(r, "pe_results")
  expect_equal(r$table1$groups, c("Oral iron", "IV iron"))
  expect_equal(r$flow_groups$group, c("Comparison: Oral iron", "Intervention: IV iron"))
  steps <- r$flow$step
  expect_true(all(c("Alive at discharge, not to hospice", "Received one of the two strategies") %in% steps))
  expect_false(any(grepl("Also coded", steps)))
  expect_match(r$flow$reason[steps == "Received one of the two strategies"], "neither IV iron nor oral iron during the stay")
  expect_false(any(r$feasibility$status == "hard_fail"))
  expect_equal(nrow(r$sensitivity), 2L) # no grace-period analysis at discharge
  d <- build_analytic(pe_hf_con(), comparator_study(), lib_load())$data
  expect_equal(anyDuplicated(d$patient_id), 0)
  expect_false(any(d$died_in_grace %in% TRUE))
  crude <- mean(d$readmit_30d[d$treated], na.rm = TRUE) - mean(d$readmit_30d[!d$treated], na.rm = TRUE)
  expect_gt(crude, 0.03) # IV iron goes to older patients, who are readmitted more
  expect_lt(abs(r$effect$rd$estimate), abs(crude))
  expect_true(r$effect$rd$lo <= 0 && r$effect$rd$hi >= 0)
})

test_that("a second required diagnosis (also_required) adds its flow step and narrows the cohort", {
  s <- comparator_study()
  s <- study_add_custom_codeset(s, "Iron deficiency", data.frame(code = "E611", match = "exact"))
  s$eligibility$also_required <- list(attr(s, "new_id"))
  s <- study_add_custom_codeset(s, "Anemia", data.frame(code = "D50", match = "prefix"))
  s$eligibility$exclusions <- list(attr(s, "new_id"))
  attr(s, "new_id") <- NULL
  f <- build_analytic(pe_hf_con(), s, lib_load())$flow
  st <- f$step[grepl("Also coded with iron deficiency", f$step)]
  expect_length(st, 1)
  i <- which(f$step == st)
  expect_lt(f$n_units[i], f$n_units[i - 1L])
  expect_match(f$reason[i], "No iron deficiency")
})

test_that("the study excludes in-hospital deaths and hospice discharges (Review Focus 2)", {
  con <- pe_hf_con()
  b <- build_analytic(con, comparator_study(), lib_load())
  enc <- DBI::dbGetQuery(con, "select encounter_id, inhospital_death, discharge_disposition from d_admissions")
  d <- merge(b$data[c("unit_id")], enc, by.x = "unit_id", by.y = "encounter_id")
  expect_gt(nrow(d), 100)
  expect_false(any(d$inhospital_death %in% TRUE))
  expect_false(any(grepl("HOSPICE", toupper(d$discharge_disposition))))
})

test_that("the treatment window at discharge: both counts as IV once, a clinic order after discharge never counts (Review Focus 1, 3)", {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  # sets in the shipped format: a generic name matched by how it starts
  sets <- list(
    iv = data.frame(field = c("generic_name", "generic_name", "route"), value = c("IRON SUCROSE", "FERRIC CARBOXYMALTOSE", "INTRAVENOUS"),
      match = c("prefix", "prefix", "exact")),
    oral = data.frame(field = c("generic_name", "generic_name", "route"), value = c("FERROUS SULFATE", "FERROUS FUMARATE", "ORAL"),
      match = c("prefix", "prefix", "exact")))
  for (id in names(sets)) duckdb::duckdb_register(con, .cs_table(id), .normalize_codeset(sets[[id]]))
  DBI::dbExecute(con, "create table s_units as select * from (values
    ('A', 'p1', 'A', date '2023-01-01', date '2023-01-05'),
    ('B', 'p2', 'B', date '2023-01-01', date '2023-01-05'),
    ('C', 'p3', 'C', date '2023-01-01', date '2023-01-05'),
    ('D', 'p4', 'D', date '2023-01-01', date '2023-01-05'),
    ('E', 'p5', 'E', date '2023-01-01', date '2023-01-05'),
    ('F', 'p6', 'F', date '2023-01-01', date '2023-01-05')) t(unit_id, patient_id, encounter_id, t0, discharge_date)")
  # A: IV day 2 and oral at discharge (both); B: oral discharge prescription
  # ordered on the discharge day, starting the next day; C: oral started at a
  # clinic visit after discharge (another encounter); D: oral on the admission
  # encounter but started 10 days after discharge and ordered then.
  # Generic names carry strength and form, as the PEDB dictionary's example
  # does; E's IV order has a blank generic name with the drug only in the
  # order name (seen for IV orders in the cocci export); F's is a prenatal
  # vitamin whose order name merely contains an iron salt.
  DBI::dbExecute(con, "create table std_medication_orders as select * from (values
    ('p1', 'A', 'iron sucrose 20 mg iron/mL intravenous solution', 'IRON SUCROSE 100 MG IVPB', 'Intravenous', 'Inpatient', date '2023-01-02', date '2023-01-02'),
    ('p1', 'A', 'FERROUS SULFATE 325 MG (65 MG IRON) TABLET', 'FERROUS SULFATE 325 MG PO TABS', 'Oral', 'Outpatient', date '2023-01-05', date '2023-01-05'),
    ('p2', 'B', 'FERROUS SULFATE', 'FERROUS SULFATE', 'Oral', 'Outpatient', date '2023-01-06', date '2023-01-05'),
    ('p3', 'C2', 'FERROUS SULFATE', 'FERROUS SULFATE', 'Oral', 'Outpatient', date '2023-01-15', date '2023-01-15'),
    ('p4', 'D', 'FERROUS SULFATE', 'FERROUS SULFATE', 'Oral', 'Outpatient', date '2023-01-15', date '2023-01-15'),
    ('p5', 'E', '', 'FERRIC CARBOXYMALTOSE IV CUSTOM DOSE', 'Intravenous', 'Inpatient', date '2023-01-03', date '2023-01-03'),
    ('p6', 'F', '', 'PRENATAL VITAMIN WITH FERROUS FUMARATE', 'Oral', 'Outpatient', date '2023-01-05', date '2023-01-05'))
    t(patient_id, medication_orders_encounter_id, medication_generic_name, medication_name, medication_route, medication_order_mode,
      medication_order_start_date, medication_order_ordered_date)")
  DBI::dbExecute(con, "alter table std_medication_orders add column medication_pharmaceutical_class varchar")
  DBI::dbExecute(con, "alter table std_medication_orders add column medication_order_discontinued_date date")
  hits <- function(id) DBI::dbGetQuery(con, .med_hits(.med_match(.cs_table(id)), "s_units", TRUE, 1L))$unit_id
  expect_setequal(hits("iv"), c("A", "E"))
  expect_setequal(hits("oral"), c("A", "B"))
  # at admission (grace 1 day, inpatient only), only A's day-1 IV order counts
  expect_setequal(DBI::dbGetQuery(con, .med_hits(.med_match(.cs_table("iv")), "s_units", FALSE, 1L))$unit_id, "A")
  expect_length(DBI::dbGetQuery(con, .med_hits(.med_match(.cs_table("oral")), "s_units", FALSE, 1L))$unit_id, 0)
})

test_that("the study words: methods, protocol and risk title name both strategies and time zero at discharge", {
  r <- comparator_results()
  lib <- lib_load()
  m <- paste(r$methods, collapse = " ")
  expect_match(m, "IV iron during the hospital stay, and oral iron during the hospital stay \\(an active comparator\\)")
  expect_match(m, "Time zero was the discharge date")
  expect_match(m, "counted as IV iron")
  expect_false(grepl("grace period", m))
  expect_false(grepl("\\{\\{", m))
  p <- r$protocol
  expect_match(p$`Target trial`[2], "Oral iron during the hospital stay")
  expect_match(p$`Target trial`[4], "^From discharge")
  expect_match(out_effect_text(r, lib, TRUE)$title, "IV iron during the hospital stay vs oral iron")
})

test_that("the T5 methods wording is unchanged by the second treatment (no treatment, time zero at admission)", {
  m <- paste(t5_results()$methods, collapse = " ")
  expect_match(m, "We compared two strategies: systemic corticosteroids within 1 day of admission \\(time zero\\), and no systemic corticosteroids in that period")
  expect_match(m, "a sensitivity analysis excluded everyone who died within the grace period. A second sensitivity analysis repeated")
})

test_that("the study runs on an export without labs or billing (the smaller iron-order download)", {
  d <- withr::local_tempdir(pattern = "pe nolab ")
  keep <- list.files(pe_hf_dir(), pattern = "[.]csv$", full.names = TRUE)
  keep <- keep[!grepl("labs|billing", basename(keep))]
  file.copy(keep, d)
  con <- pe_build_db(d)
  expect_equal(DBI::dbGetQuery(con, "select count(*) n from std_lab")$n, 0)
  r <- pe_run_study(con, comparator_study(), lib_load())
  pe_close(pe_paths(d)$db)
  full <- comparator_results()
  expect_equal(r$flow_groups$n, full$flow_groups$n) # labs and billing play no part in it
  expect_equal(r$effect$rd$estimate, full$effect$rd$estimate, tolerance = 1e-8)
})
