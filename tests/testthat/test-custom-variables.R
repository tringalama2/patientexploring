# Investigator-built definitions in the engine (plan M8 tasks 1, 3, 4, 4b).

# ---- Fixtures --------------------------------------------------------------
cv_codes <- function(...) data.frame(code = c(...), match = "prefix")
# A PE study with one custom diagnosis set and one variable built from it.
cv_study <- function(when, role = c("exposure", "outcome", "covariate"), codes = cv_codes("E11")) {
  role <- match.arg(role)
  s <- t1_study()
  s$covariates <- list("age")
  s$describe <- list()
  s <- study_add_custom_codeset(s, "My diabetes", codes)
  s <- study_add_custom_variable(s, list(title = "Diabetes (mine)", what = "dx", when = when, set = attr(s, "new_id")))
  id <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  if (role == "covariate") s$covariates <- list("age", id) else s[[role]]$variable <- id
  s
}
cv_med_study <- function(when, role = c("covariate", "outcome", "exposure"), from_day = NULL, days = NULL,
                         rows = data.frame(field = "drug", value = "METFORMIN")) {
  role <- match.arg(role)
  s <- t1_study()
  s$covariates <- list("age")
  s$describe <- list()
  s <- study_add_custom_medset(s, "My drug", rows)
  s <- study_add_custom_variable(s, list(title = "On my drug", what = "med", when = when, set = attr(s, "new_id"),
    from_day = from_day, days = days))
  id <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  if (role == "covariate") s$covariates <- list("age", id) else s[[role]]$variable <- id
  s
}
# One medication order; `...` overrides any column.
rx <- function(pid, start, drug = "metformin 500 mg tablet", mode = "Outpatient", enc = "CLINIC", ...) {
  o <- list(patient_id = pid, medication_orders_encounter_id = enc, medication_orders_encounter_is_inpatient = mode == "Inpatient",
    medication_order_mode = mode, medication_generic_name = drug, medication_name = NA, medication_route = "Oral",
    medication_therapeutic_class = "ANTIHYPERGLYCEMICS", medication_pharmaceutical_class = "BIGUANIDES",
    medication_pharmaceutical_subclass = NA, medication_order_start_date = start, medication_order_end_date = NA,
    medication_order_discontinued_date = NA)
  as.data.frame(utils::modifyList(o, list(...), keep.null = TRUE), stringsAsFactors = FALSE)
}
put_orders <- function(con, orders) {
  for (d in grep("_date$", names(orders), value = TRUE)) orders[[d]] <- as.Date(orders[[d]])
  for (d in setdiff(names(orders), c(grep("_date$", names(orders), value = TRUE), "medication_orders_encounter_is_inpatient"))) {
    orders[[d]] <- as.character(orders[[d]])
  }
  DBI::dbWriteTable(con, "std_medication_orders", orders, overwrite = TRUE)
}
# History that makes the download "cover" the look-back: old clinic orders of
# an unrelated drug for every patient.
hx <- function(pids) do.call(rbind, lapply(pids, function(p) rx(p, "2019-01-01", "lisinopril 10 mg tablet",
  medication_pharmaceutical_class = "ACE INHIBITORS", medication_therapeutic_class = "ANTIHYPERTENSIVES",
  medication_order_end_date = "2019-02-01")))
.val <- function(con, s) {
  b <- build_analytic(con, s)
  v <- s$custom_variables[[1]]$id
  stats::setNames(b$data[[v]], b$data$patient_id)
}

# ---- The study file --------------------------------------------------------
test_that("custom sets and variables survive a save and load, stamped with the new schema", {
  s <- cv_med_study("active_t0")
  p <- withr::local_tempfile(fileext = ".json")
  study_write(s, p)
  r <- study_read(p)
  expect_equal(r$schema_version, PE_STUDY_SCHEMA)
  expect_equal(study_custom_codesets(r), study_custom_codesets(s))
  expect_equal(lib_for_study(r)$custom_var_1, lib_for_study(s)$custom_var_1)
  expect_true(study_validate(r, lib_load())$ok)
})

test_that("a version 1 file opens unchanged", {
  s <- t1_study()
  s$schema_version <- 1L
  p <- withr::local_tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(unclass(s), auto_unbox = TRUE, null = "null"), p)
  expect_true(study_validate(study_read(p), lib_load())$ok)
})

test_that("a hand-edited definition is refused in words, not run", {
  lib <- lib_load()
  errs <- function(s) paste(study_validate(s, lib)$errors, collapse = " ")
  s <- cv_study("baseline"); s$custom_variables[[1]]$when <- "after"
  expect_match(errs(s), "no rule the app knows")
  s <- cv_study("baseline"); s$custom_variables[[1]]$id <- "x'; drop table"
  expect_match(errs(s), "id the app didn't make")
  s <- cv_study("baseline"); s$custom_variables[[1]]$set <- "custom_9"
  expect_match(errs(s), "isn't in this study")
  s <- cv_med_study("active_t0"); s$custom_variables[[1]]$what <- "dx"; s$custom_variables[[1]]$when <- "baseline"
  expect_match(errs(s), "diagnosis code set")
  s <- cv_med_study("stay_after", "outcome", from_day = 0L)
  expect_match(errs(s), "whole day from 1")
  s <- cv_med_study("active_t0"); s$custom_codesets[[1]]$rows[[1]]$field <- "dose"
  expect_match(errs(s), "isn't a class, a drug or a route")
  s <- cv_med_study("stay_after", "outcome", from_day = 1L); s$custom_variables[[1]]$days <- 300L
  expect_null(lib_for_study(s)$custom_var_1$params$days) # "during the stay" can't be stretched
  s <- cv_med_study("active_t0"); s$eligibility$index_codeset <- "custom_1"
  expect_match(errs(s), "not a medication")
})

test_that("role limits timing: only choices that fit time zero are offered or accepted", {
  expect_setequal(cv_windows("dx", "covariate"), "baseline")
  expect_setequal(cv_windows("dx", "exposure_a"), c("baseline", "principal"))
  expect_setequal(cv_windows("dx", "outcome"), "complication")
  expect_setequal(cv_windows("med", "covariate"), c("active_t0", "baseline"))
  expect_setequal(cv_windows("med", "outcome"), c("stay_after", "within"))
  expect_false(study_validate(cv_study("complication", "covariate"), lib_load())$ok)
  expect_false(study_validate(cv_med_study("stay_after", "exposure", from_day = 1L), lib_load())$ok)
  expect_match(paste(study_validate(cv_study("principal", "covariate"), lib_load())$errors, collapse = " "), "3 in 10")
})

test_that("a definition or set in use can't be left dangling", {
  s <- cv_study("baseline", "covariate")
  expect_error(study_drop_custom_codeset(s, "custom_1"), class = "pe_set_in_use")
  s <- study_drop_custom_variable(s, "custom_var_1")
  expect_equal(unlist(s$covariates), "age")
  expect_null(study_drop_custom_codeset(s, "custom_1")$custom_codesets)
})

# ---- Diagnoses -------------------------------------------------------------
test_that("diagnosis rules: baseline, principal and complication", {
  con <- mem_con()
  e11 <- function(id, pid, date, poa, princ = FALSE) dxrow("E11.9", if (princ) "Hospital Problem" else "Billing Diagnosis", poa = poa, princ = princ, start = date, enc = id, pid = pid)
  rows <- lapply(1:4, function(i) pe_adm(paste0("E", i), paste0("P", i), "2022-01-10"))
  rows[[1]]$dx <- rbind(rows[[1]]$dx, e11("E1", "P1", "2022-01-10", "Y"))
  rows[[2]]$dx <- rbind(rows[[2]]$dx, e11("E2", "P2", "2022-01-12", "N"))
  rows[[3]]$dx <- rbind(rows[[3]]$dx, e11("E3", "P3", "2022-01-10", "Y", princ = TRUE))
  setup(con, rows)
  expect_equal(.val(con, cv_study("baseline")), c(P1 = TRUE, P2 = FALSE, P3 = TRUE, P4 = FALSE))
  expect_equal(.val(con, cv_study("principal")), c(P1 = FALSE, P2 = FALSE, P3 = TRUE, P4 = FALSE))
  s <- cv_study("complication", "outcome")
  expect_equal(.val(con, s), c(P1 = FALSE, P2 = TRUE, P3 = FALSE, P4 = FALSE))
})

test_that("a principal exposure that shares codes with the qualifying diagnosis has no other-rule analysis", {
  s <- cv_study("principal", codes = cv_codes("I26.0"))
  lib <- lib_for_study(s)
  expect_true(.exposure_follows_rule(s, lib))
  expect_match(out_methods(s, lib), "We did not repeat the analysis")
  expect_false(.exposure_follows_rule(cv_study("principal"), lib_for_study(cv_study("principal"))))
})

# ---- Medications -----------------------------------------------------------
test_that("active at admission: stop dates, missing stop dates and hospital orders", {
  con <- mem_con()
  p <- paste0("P", 1:7)
  setup(con, lapply(1:7, function(i) pe_adm(paste0("E", i), p[i], "2022-01-10")))
  put_orders(con, rbind(hx(p),
    rx("P1", "2021-06-01", medication_order_end_date = "2022-06-01"),
    rx("P2", "2021-06-01", medication_order_end_date = "2022-01-09"), # stopped the day before
    rx("P3", "2021-12-01"),                                           # no stop date, recent
    rx("P4", "2020-12-01"),                                           # no stop date, over a year ago
    rx("P5", "2022-01-10", mode = "Inpatient", enc = "E5"),           # ordered on day 0
    rx("P6", "2021-06-01", medication_order_end_date = "2022-06-01", medication_order_discontinued_date = "2021-09-01")))
  expect_equal(.val(con, cv_med_study("active_t0")),
    c(P1 = TRUE, P2 = FALSE, P3 = TRUE, P4 = FALSE, P5 = FALSE, P6 = FALSE, P7 = FALSE))
  expect_equal(.val(con, cv_med_study("baseline")),
    c(P1 = TRUE, P2 = TRUE, P3 = TRUE, P4 = FALSE, P5 = FALSE, P6 = TRUE, P7 = FALSE))
})

test_that("history the download doesn't cover is not known, never no", {
  con <- mem_con()
  setup(con, lapply(1:3, function(i) pe_adm(paste0("E", i), paste0("P", i), "2022-01-10")))
  late <- rbind(rx("P1", "2021-12-01"), rx("P2", "2021-12-01", "lisinopril 10 mg tablet"))
  put_orders(con, late)
  expect_equal(.val(con, cv_med_study("active_t0")), c(P1 = TRUE, P2 = NA, P3 = NA))
  # long history, but hospital orders only
  hosp <- hx(c("P1", "P2", "P3"))
  hosp$medication_orders_encounter_is_inpatient <- TRUE
  put_orders(con, rbind(hosp, late[1, ]))
  expect_equal(.val(con, cv_med_study("baseline"))[["P2"]], FALSE) # 1 of 3 patients has a clinic order
  hosp1 <- rbind(hosp, transform(late[1, ], medication_orders_encounter_is_inpatient = TRUE))
  put_orders(con, hosp1)
  expect_equal(.val(con, cv_med_study("baseline")), c(P1 = TRUE, P2 = NA, P3 = NA))
})

test_that("unknown medication history is its own category, and nobody is dropped for it", {
  con <- mem_con()
  setup(con, lapply(1:3, function(i) pe_adm(paste0("E", i), paste0("P", i), "2022-01-10", encounter_discharge_disposition = "Home")))
  put_orders(con, rx("P1", "2021-12-01"))
  s <- cv_med_study("active_t0")
  b <- build_analytic(con, s)
  p <- an_prepare(b$data, s, lib_load())
  expect_equal(p$df$custom_var_1, c("Yes", "Unknown", "Unknown"))
  a <- .analyse(con, s, lib_for_study(s))
  expect_equal(a$n, 3)
})

test_that("a medication outcome is a new start from the chosen day", {
  con <- mem_con()
  p <- paste0("P", 1:6)
  setup(con, lapply(1:6, function(i) pe_adm(paste0("E", i), p[i], "2022-01-10", encounterdischargedate = as.Date("2022-01-20"))))
  inpt <- function(pid, start, ...) rx(pid, start, mode = "Inpatient", enc = sub("P", "E", pid), ...)
  put_orders(con, rbind(hx(p),
    inpt("P1", "2022-01-13"),                                      # in the window
    inpt("P2", "2022-01-11"), inpt("P2", "2022-01-15"),            # first order came too early
    rx("P3", "2021-06-01", medication_order_end_date = "2022-06-01"), # already on it: leaves the cohort
    rx("P4", "2022-01-19"),                                        # written to go home with
    inpt("P5", "2022-01-25")))                                     # after discharge
  s <- cv_med_study("stay_after", "outcome", from_day = 2L)
  b <- build_analytic(con, s)
  v <- stats::setNames(b$data$custom_var_1, b$data$patient_id)
  expect_equal(v, c(P1 = TRUE, P2 = NA, P4 = FALSE, P5 = FALSE, P6 = FALSE))
  expect_match(tail(b$flow$reason, 1), "Already taking it")
  # the early starter gets its own flow step and check (M8 final review)
  expect_equal(b$data$started_early, is.na(b$data$custom_var_1))
  expect_match(tail(.flow_with_early(b, s, lib_for_study(s))$reason, 1), "First ordered before day 2")
  expect_true("early_starts" %in% b$checks$check)
  expect_equal(feas_check(b$data, s, lib_load())$status[1], "pass")
  w <- .val(con, cv_med_study("within", "outcome", from_day = 2L, days = 30L))
  expect_equal(w, c(P1 = TRUE, P2 = NA, P4 = TRUE, P5 = TRUE, P6 = FALSE))
})

test_that("a built set matches classes, drugs and routes; a left-out drug wins", {
  con <- mem_con()
  p <- paste0("P", 1:6)
  setup(con, lapply(1:6, function(i) pe_adm(paste0("E", i), p[i], "2022-01-10")))
  o <- function(pid, drug, ...) rx(pid, "2021-12-01", drug, ...)
  put_orders(con, rbind(hx(p),
    o("P1", "metformin 500 mg tablet"),
    o("P2", "METFORMIN ER 750 mg tablet"),
    o("P3", "phenformin 25 mg tablet"),
    o("P4", NA, medication_name = "METFORMIN 1,000 MG TABLET"),
    o("P5", "metformin 500 mg/5 mL oral solution", medication_route = "Per G Tube"),
    o("P6", "mystery drug", medication_pharmaceutical_class = NA)))
  got <- function(...) { v <- .val(con, cv_med_study("baseline", rows = data.frame(...))); names(v)[v %in% TRUE] }
  expect_equal(got(field = "pharm_class", value = "Biguanides"), paste0("P", 1:5))
  expect_equal(got(field = c("pharm_class", "drug"), value = c("BIGUANIDES", "PHENFORMIN"), include = c(TRUE, FALSE)), c("P1", "P2", "P4", "P5"))
  expect_equal(got(field = "drug", value = "metformin"), c("P1", "P4", "P5"))
  expect_equal(got(field = "drug", value = "metformin", match = "prefix"), c("P1", "P2", "P4", "P5"))
  expect_equal(got(field = c("drug", "route"), value = c("METFORMIN", "ORAL")), c("P1", "P4"))
  expect_equal(got(field = "pharm_class", value = PE_NO_CLASS), "P6")
})

test_that("a medication outcome can't start inside the grace period or be the treatment", {
  s <- t5_study()
  s <- study_add_custom_medset(s, "Biguanides", data.frame(field = "pharm_class", value = "BIGUANIDES"))
  set <- attr(s, "new_id")
  add <- function(s, from) {
    s <- study_add_custom_variable(s, list(title = "Started metformin", what = "med", when = "within", set = set, from_day = from, days = 30L))
    s$outcome$variable <- attr(s, "new_id")
    s
  }
  g <- s$strategies$grace_days
  expect_match(paste(study_validate(add(s, g), lib_load())$errors, collapse = " "), "after the grace period")
  expect_true(study_validate(add(s, g + 1L), lib_load())$ok)
  s2 <- add(s, g + 1L); s2$strategies$treat <- set
  expect_match(paste(study_validate(s2, lib_load())$errors, collapse = " "), "the treatment itself")
})

test_that("the methods describe a built definition once, with its rule, and stay free of causal words", {
  s <- cv_med_study("active_t0")
  m <- out_methods(s, lib_load())
  expect_match(m, "\u201cOn my drug\u201d means an outpatient prescription that started before admission and was still running", fixed = TRUE)
  expect_match(m, "not signed off by the PatientExploring Build Team")
  expect_no_match(m, "My drug\u201d is a custom", fixed = TRUE)
  for (w in PE_BANNED_CAUSAL) expect_no_match(m, paste0("\\b", w, "\\b"), ignore.case = TRUE)
})

test_that("a download cut to a window around the admission can't say no", {
  con <- mem_con()
  p <- paste0("P", 1:10)
  t0 <- c(rep("2021-01-10", 5), rep("2024-01-10", 5))
  setup(con, lapply(1:10, function(i) pe_adm(paste0("E", i), p[i], t0[i])))
  put_orders(con, do.call(rbind, lapply(1:10, function(i) rx(p[i], as.character(as.Date(t0[i]) - 14), "lisinopril 10 mg tablet"))))
  expect_true(all(is.na(.val(con, cv_med_study("active_t0")))))
})

test_that("routes can be left out as well as picked", {
  con <- mem_con()
  p <- paste0("P", 1:3)
  setup(con, lapply(1:3, function(i) pe_adm(paste0("E", i), p[i], "2022-01-10")))
  put_orders(con, rbind(hx(p), rx("P1", "2021-12-01"), rx("P2", "2021-12-01", medication_route = "Topical"), rx("P3", "2021-12-01", medication_route = NA)))
  s <- cv_med_study("baseline", rows = data.frame(field = c("drug", "route"), value = c("METFORMIN", "TOPICAL"), match = "exact", include = c(TRUE, FALSE)))
  expect_equal(.val(con, s), c(P1 = TRUE, P2 = FALSE, P3 = TRUE))
  expect_match(medset_words(study_custom_codesets(s)[[1]]), "any route except topical")
})

test_that("an exposure and a covariate that overlap are flagged, and a copy is refused", {
  s <- cv_med_study("active_t0", "exposure")
  s <- study_add_custom_variable(s, list(title = "Copy", what = "med", when = "active_t0", set = "custom_1"))
  s$covariates <- list("age", attr(s, "new_id"))
  expect_match(paste(study_validate(s, lib_load())$errors, collapse = " "), "same definition as the exposure")
  con <- mem_con()
  p <- paste0("P", 1:12)
  setup(con, lapply(1:12, function(i) pe_adm(paste0("E", i), p[i], "2022-01-10")))
  put_orders(con, rbind(hx(p), do.call(rbind, lapply(p, rx, start = "2021-12-01")), do.call(rbind, lapply(p, rx, start = "2021-12-01", drug = "phenformin 5 mg tablet"))))
  s$custom_variables[[2]]$when <- "baseline"
  expect_equal(build_analytic(con, s)$checks$status, "hard_fail")
  s <- study_add_custom_medset(s, "Class", data.frame(field = "pharm_class", value = "BIGUANIDES"))
  s$custom_variables[[2]]$set <- attr(s, "new_id")
  k <- build_analytic(con, s)$checks
  expect_equal(k$status, "soft_fail")
  expect_match(k$message, "both include metformin")
})

test_that("two treatments keep apart names that differ only in brackets, and equal names are refused", {
  rows <- data.frame(field = "drug", value = "X")
  s <- study_add_custom_medset(t5_study(), "Iron (IV)", rows)
  s <- study_add_custom_medset(s, "Iron (oral)", rows)
  s$strategies$treat <- "custom_1"
  s$strategies$control <- "custom_2"
  expect_equal(c(.strategy_label(s), .control_label(s)), c("Iron, IV", "Iron, oral"))
  expect_true(study_validate(s, lib_load())$ok)
  s$custom_codesets[[2]]$title <- "Iron (IV)"
  expect_match(paste(study_validate(s, lib_load())$errors, collapse = " "), "same name")
  expect_equal(.custom_label("(IV iron)"), "IV iron")
})
