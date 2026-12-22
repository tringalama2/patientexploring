# Lab, readmission and combined definitions, definitions that decide who is in
# the study, and kidney injury (plan M8 part 2, tasks 8, 10 and 11).

# ---- Fixtures --------------------------------------------------------------
FERR <- data.frame(field = c("loinc", "unit"), value = c("2276-4", "ng/mL"), label = c("Ferritin", ""))
# One lab result; day is counted from admission (all admissions start 2022-01-10).
lr <- function(pid, day, value, time = "08:00", loinc = "2276-4", unit = "ng/mL", name = "Ferritin") data.frame(
  patient_id = pid, lab_collection_date = as.Date("2022-01-10") + day, lab_collection_time = time,
  lab_common_name = name, lab_name = name, lab_unit = unit, lab_value = as.character(value), loinc_code = loinc, stringsAsFactors = FALSE)
put_labs <- function(con, ...) DBI::dbWriteTable(con, "std_lab", rbind(lr("NOBODY", 0, 1), ...), overwrite = TRUE)
# n patients P1..Pn admitted 2022-01-10 and discharged 2022-01-20
lab_con <- function(n = 3, env = parent.frame(), extra = list()) {
  con <- mem_con(env)
  setup(con, c(lapply(seq_len(n), function(i) pe_adm(paste0("E", i), paste0("P", i), "2022-01-10", encounterdischargedate = as.Date("2022-01-20"))), extra))
  con
}
cut_rule <- function(op, value, value2 = NULL, stat = NULL) Filter(Negate(is.null), list(type = "cutoff", op = op, value = value, value2 = value2, stat = stat))
chg <- function(op, measure, value, stat = "highest") list(type = "change", op = op, measure = measure, value = value, stat = stat)
lab_study <- function(rule, when = "baseline", role = if (when == "baseline") "covariate" else "outcome", from_day = 1, days = 7,
                      rows = FERR, s = NULL, title = "My lab") {
  if (is.null(s)) { s <- t1_study(); s$covariates <- list("age"); s$describe <- list() }
  s <- study_add_custom_labset(s, title, rows)
  s <- study_add_custom_variable(s, list(title = title, what = "lab", when = when, set = attr(s, "new_id"), rule = rule, from_day = from_day, days = days))
  id <- attr(s, "new_id")
  if (role == "covariate") s$covariates <- c(s$covariates, id) else if (role == "outcome") s$outcome$variable <- id
  s
}
within_req <- function(s) { s$eligibility$exclude_vars <- list(); s$eligibility$require_vars <- list("custom_var_1"); s }
lval <- function(con, s, id = "custom_var_1") {
  b <- build_analytic(con, s)
  stats::setNames(b$data[[id]], b$data$patient_id)
}

# ---- Reading a result ------------------------------------------------------
test_that("a result is used only where it settles the cut-off", {
  con <- lab_con(9)
  put_labs(con, lr("P1", 0, "<5"), lr("P2", 0, ">1500"), lr("P3", 0, "DEIDENTIFIED"), lr("P4", 0, "99.9"), lr("P5", 0, "100"),
    lr("P6", 0, "1,250"), lr("P7", 0, "<200"), lr("P8", 0, "50", unit = "ug/L"))
  below <- lval(con, lab_study(cut_rule("below", 100)))
  expect_equal(unname(below[paste0("P", 1:9)]), c(TRUE, FALSE, NA, TRUE, FALSE, FALSE, NA, NA, NA))
  above <- lval(con, lab_study(cut_rule("above", 2000)))
  expect_equal(unname(above[paste0("P", 1:7)]), c(FALSE, NA, NA, FALSE, FALSE, FALSE, FALSE))
  expect_true(lval(con, lab_study(cut_rule("above", 1500)))[["P2"]])
  between <- lval(con, lab_study(cut_rule("between", 99.9, 100)))
  expect_equal(unname(between[c("P1", "P4", "P5", "P6")]), c(FALSE, TRUE, TRUE, FALSE))
})

test_that("results without a LOINC code are found by name, and only then", {
  con <- lab_con(3)
  put_labs(con, lr("P1", 0, 50, loinc = NA), lr("P2", 0, 50, loinc = " "), lr("P3", 0, 50, loinc = "9999-9"))
  by_name <- data.frame(field = c("name", "unit"), value = c("ferritin", "NG/ML"), label = "")
  expect_equal(unname(lval(con, lab_study(cut_rule("below", 100), rows = by_name))[c("P1", "P2", "P3")]), c(TRUE, TRUE, NA))
  # a set for results with no unit takes only those
  put_labs(con, lr("P1", 0, 50, unit = NA), lr("P2", 0, 50))
  none <- data.frame(field = c("loinc", "unit"), value = c("2276-4", PE_NO_UNIT), label = "")
  expect_equal(unname(lval(con, lab_study(cut_rule("below", 100), rows = none))[c("P1", "P2")]), c(TRUE, NA))
})

# ---- Which result ----------------------------------------------------------
test_that("the baseline is the latest result up to admission: the first of day 0, the last of an earlier day", {
  con <- lab_con(5)
  put_labs(con, lr("P1", 0, 50, "09:00"), lr("P1", 0, 500, "8:15 PM"), lr("P1", -3, 500),
    lr("P2", -3, 500, "06:00"), lr("P2", -3, 50, "18:00"), lr("P2", -10, 500),
    lr("P3", 1, 50), lr("P4", -366, 50), lr("P5", -365, 50))
  expect_equal(unname(lval(con, lab_study(cut_rule("below", 100)))[paste0("P", 1:5)]), c(TRUE, TRUE, NA, NA, TRUE))
})

test_that("a day-0 result collected after the first treatment order isn't baseline", {
  con <- lab_con(4)
  put_labs(con, lr("P1", 0, 50, "09:00"), lr("P2", 0, 50, "11:00"), lr("P2", -5, 500), lr("P3", 0, 50, "11:00"), lr("P4", 0, 50, NA))
  o <- do.call(rbind, lapply(1:4, function(i) rx(paste0("P", i), if (i == 3) "2022-01-11" else "2022-01-10", mode = "Inpatient", enc = paste0("E", i))))
  o$medication_order_start_time <- "10:00"
  put_orders(con, o)
  s <- study_new("tte")
  s$eligibility$index_codeset <- "pe_i26_v1"
  s <- study_add_custom_medset(s, "Metformin", data.frame(field = "drug", value = "METFORMIN"))
  s$strategies$treat <- attr(s, "new_id")
  s$outcome$variable <- "death_30d"
  s <- lab_study(cut_rule("below", 100), s = s)
  expect_equal(unname(lval(con, s)[paste0("P", 1:4)]), c(TRUE, FALSE, TRUE, TRUE))
})

test_that("an outcome uses the first, last, highest or lowest result of its window", {
  con <- lab_con(3)
  put_labs(con, lr("P1", 0, 900), lr("P1", 1, 40), lr("P1", 3, 300), lr("P1", 9, 60), lr("P1", 12, 900),
    lr("P2", 2, "<5"), lr("P2", 3, 3), lr("P3", 0, 900))
  v <- function(stat, rule = "above", x, when = "stay_after", ...) lval(con, lab_study(cut_rule(rule, x, stat = stat), when, ...))[c("P1", "P2", "P3")] |> unname()
  expect_equal(v("first", "below", 50), c(TRUE, TRUE, NA))
  expect_equal(v("last", "below", 50), c(FALSE, TRUE, NA)) # day 12 is after discharge
  expect_equal(v("highest", "above", 250), c(TRUE, FALSE, NA))
  expect_equal(v("lowest", "below", 50), c(TRUE, TRUE, NA))
  # "<5" and 3 together: the highest is 3 to under 5, the lowest 0 to 3
  expect_equal(v("highest", "above", 4)[2], NA)
  expect_equal(v("highest", "above", 5)[2], FALSE)
  expect_equal(v("lowest", "above", 3)[2], FALSE)
  expect_equal(v("highest", "above", 250, "within", from_day = 4, days = 30), c(TRUE, NA, NA))
  expect_equal(v("highest", "above", 250, "within", from_day = 4, days = 10), c(FALSE, NA, NA))
})

test_that("a change is measured from the baseline, and is unknown without one", {
  con <- lab_con(5)
  put_labs(con, lr("P1", 0, 1.0), lr("P1", 2, 1.3), lr("P2", 0, 1.0), lr("P2", 2, 1.29), lr("P3", 2, 9), lr("P4", 0, 0), lr("P4", 2, 5),
    lr("P5", 0, 10), lr("P5", 2, 7))
  v <- function(...) unname(lval(con, lab_study(chg(...), "stay_after"))[paste0("P", 1:5)])
  expect_equal(v("rise", "amount", 0.3), c(TRUE, FALSE, NA, TRUE, FALSE))
  expect_equal(v("rise", "ratio", 1.3), c(TRUE, FALSE, NA, NA, FALSE))
  expect_equal(v("rise", "percent", 30), c(TRUE, FALSE, NA, NA, FALSE))
  expect_equal(v("fall", "percent", 30, "lowest"), c(FALSE, FALSE, NA, NA, TRUE))
  expect_equal(v("fall", "ratio", 0.7, "lowest"), c(FALSE, FALSE, NA, NA, TRUE))
  expect_equal(v("fall", "amount", 3, "lowest"), c(FALSE, FALSE, NA, FALSE, TRUE))
})

# ---- Finding labs ----------------------------------------------------------
test_that("the catalog groups a code's names, keeps labs without a code, and hides rare ones", {
  con <- mem_con()
  many <- function(k, ...) do.call(rbind, lapply(seq_len(k), function(i) lr(paste0("P", i), 0, 5, ...)))
  put_labs(con, many(12), many(3, name = "FERRITIN LEVEL"), many(11, loinc = NA, name = "Ferritin Fresno"), many(10, loinc = "1-1", name = "Rare lab"))
  cat <- lab_catalog(con)
  expect_equal(cat$value, c("2276-4", "FERRITIN FRESNO"))
  expect_equal(cat$field, c("loinc", "name"))
  expect_equal(cat$label[1], "Ferritin")
  expect_equal(nrow(lab_search(cat, "ferr")), 2L)
  expect_equal(nrow(lab_search(cat, "2276")), 1L)
  expect_equal(nrow(lab_search(cat, " ")), 0L)
  put_labs(con, many(12), many(12, unit = "ug/L"), many(12)[1:2, ] |> transform(lab_value = "text"))
  p <- lab_preview(con, FERR)
  expect_equal(c(p$patients, p$other_unit, p$text), c(12 + 1, 12, 2))
})

test_that("definitions are refused in words when the rule makes no sense", {
  probs <- function(s) paste(study_validate(s, lib_load())$errors, collapse = " ")
  expect_true(study_validate(lab_study(cut_rule("below", 100)), lib_load())$ok)
  expect_match(probs(lab_study(cut_rule("below", NULL))), "needs a number")
  expect_match(probs(lab_study(cut_rule("between", 9, 3))), "first number is above")
  expect_match(probs(lab_study(chg("rise", "ratio", 0.5), "stay_after")), "more than 1 times")
  expect_match(probs(lab_study(chg("rise", "ratio", 2))), "no rule for the result")
  expect_match(probs(lab_study(cut_rule("below", 100), rows = FERR[1, ])), "exactly one unit")
  s <- lab_study(cut_rule("below", 100)); s$eligibility$exclusions <- list("custom_1")
  expect_match(probs(s), "not a lab")
})

test_that("a study with every new kind of definition survives a save and load", {
  s <- lab_study(cut_rule("below", 100))
  s <- lab_study(cut_rule("between", 100, 299), s = s, title = "Second", role = "none")
  s <- study_add_custom_variable(s, list(title = "Both", what = "combine", when = "any", parts = c("custom_var_1", "custom_var_2")))
  s$covariates <- list("age"); s$eligibility$require_vars <- list("custom_var_3")
  p <- withr::local_tempfile(fileext = ".json")
  study_write(s, p)
  r <- study_fill_defaults(study_read(p))
  expect_equal(r$schema_version, 4L)
  expect_equal(unclass(compile_study(r)), unclass(compile_study(s)))
})

# ---- Readmission for a cause -----------------------------------------------
readmit_study <- function(days = 30, position = NULL) {
  s <- t1_study(); s$covariates <- list("age"); s$describe <- list()
  s <- study_add_custom_codeset(s, "HF", data.frame(code = "I50", match = "prefix"))
  s <- study_add_custom_variable(s, list(title = "HF readmission", what = "readmit", when = "after_discharge", set = attr(s, "new_id"), days = days))
  s$outcome$variable <- attr(s, "new_id")
  s
}
hf_adm <- function(id, pid, date, princ = TRUE, poa = "Y") list(enc = adm(id, pid = pid, date = date, encounterdischargedate = as.Date(date) + 2),
  dx = rbind(dxrow("I50.9", "Hospital Problem", princ, start = date, enc = id, pid = pid), dxrow("I50.9", start = date, poa = poa, enc = id, pid = pid)))
test_that("a readmission counts by its principal diagnosis and its day after discharge", {
  con <- lab_con(6, extra = list(hf_adm("R1", "P1", "2022-02-19"), hf_adm("R2", "P2", "2022-02-20"), hf_adm("R3", "P3", "2022-02-01", princ = FALSE),
    pe_adm("R4", "P4", "2022-02-01", princ = TRUE), hf_adm("R5", "P5", "2022-01-20")))
  s <- readmit_study()
  expect_equal(unname(lval(con, s)[paste0("P", 1:6)]), c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  any_pos <- .any_position(s)
  expect_equal(unname(lval(con, any_pos)[paste0("P", 1:4)]), c(TRUE, FALSE, TRUE, FALSE))
  expect_null(.any_position(t1_study()))
  expect_match(out_methods(s, lib_load()), "any position, present on admission")
  s$custom_variables[[1]]$days <- 0
  expect_match(study_validate(s, lib_load())$errors[1], "after discharge, from 1")
})

# ---- Combining -------------------------------------------------------------
two_labs <- function(when, role = "covariate") {
  s <- lab_study(cut_rule("below", 100), role = "none")
  s <- lab_study(cut_rule("below", 20), role = "none", s = s, title = "TSAT",
    rows = data.frame(field = c("loinc", "unit"), value = c("2502-3", "%"), label = c("TSAT", "")))
  s <- study_add_custom_variable(s, list(title = "Combined", what = "combine", when = when, parts = c("custom_var_1", "custom_var_2")))
  if (role == "covariate") s$covariates <- list("age", "custom_var_3")
  s
}
test_that("combining keeps unknown unknown unless another part settles it", {
  con <- lab_con(5)
  t <- function(p, v) lr(p, 0, v, loinc = "2502-3", unit = "%", name = "TSAT")
  put_labs(con, lr("P1", 0, 50), lr("P2", 0, 500), t("P3", 10), t("P3", 11), lr("P3", 0, 500), lr("P4", 0, 500), t("P4", 40))
  expect_equal(unname(lval(con, two_labs("any"), "custom_var_3")[paste0("P", 1:5)]), c(TRUE, NA, TRUE, FALSE, NA))
  expect_equal(unname(lval(con, two_labs("all"), "custom_var_3")[paste0("P", 1:5)]), c(NA, FALSE, FALSE, FALSE, NA))
  expect_length(grep("^s_", DBI::dbListTables(con)), 0L)
})

test_that("combinations that can't work are refused in words", {
  probs <- function(s) paste(study_validate(s, lib_load())$errors, collapse = " ")
  s <- two_labs("any")
  expect_true(study_validate(s, lib_load())$ok)
  b <- s; b$custom_variables[[3]]$parts <- list("custom_var_1", "custom_var_1"); expect_match(probs(b), "at least two different")
  b <- s; b$custom_variables[[3]]$parts <- list("custom_var_1", "custom_var_3"); expect_match(probs(b), "built from itself")
  b <- s; b$custom_variables[[3]]$parts <- list("custom_var_1", "custom_var_9"); expect_match(probs(b), "isn't in this study")
  # a loop through two others
  b <- study_add_custom_variable(s, list(title = "Loop", what = "combine", when = "any", parts = c("custom_var_1", "custom_var_3")))
  b$custom_variables[[3]]$parts <- list("custom_var_2", "custom_var_4")
  expect_match(probs(b), "built from itself")
  b <- lab_study(cut_rule("above", 5, stat = "highest"), "stay_after", "none", s = s, title = "Later")
  b <- study_add_custom_variable(b, list(title = "Mixed", what = "combine", when = "any", parts = c("custom_var_1", "custom_var_4")))
  expect_match(probs(b), "different times")
  expect_error(study_drop_custom_variable(s, "custom_var_1"), "part of", class = "pe_set_in_use")
  # a part of the exposure as a covariate: a warning
  w <- s; w$exposure$variable <- "custom_var_3"; w$covariates <- list("age", "custom_var_1")
  expect_match(paste(study_validate(w, lib_load())$warnings, collapse = " "), "share a definition")
})

# ---- Who is in the study ---------------------------------------------------
test_that("requiring or excluding a definition counts unmeasured and unmet apart", {
  con <- lab_con(6)
  put_labs(con, lr("P1", 0, 50), lr("P2", 0, 60), lr("P3", 0, 500), lr("P4", 0, 500), lr("P5", 0, 500))
  s <- lab_study(cut_rule("below", 100), role = "none")
  s$eligibility$require_vars <- list("custom_var_1")
  b <- build_analytic(con, s)
  expect_setequal(b$data$patient_id, c("P1", "P2"))
  tail3 <- utils::tail(b$flow, 4)
  expect_equal(tail3$n_patients, c(6, 5, 2, 2))
  expect_equal(tail3$reason[2:3], c("Not measured: \u201cMy lab\u201d", "Did not have \u201cMy lab\u201d"))
  expect_equal(count_units(con, s)[["units"]], 2)
  expect_equal(sum(count_groups(con, s)$n), 2)
  s$eligibility$require_vars <- list(); s$eligibility$exclude_vars <- list("custom_var_1")
  expect_setequal(build_analytic(con, s)$data$patient_id, c("P3", "P4", "P5"))
  expect_match(out_methods(s, lib_load()), "Admissions with \u201cMy lab\u201d were excluded; admissions where this could not be worked out")
  s$covariates <- list("age", "custom_var_1")
  expect_match(study_validate(s, lib_load())$errors, "same for every patient", all = FALSE)
  s$covariates <- list("age"); s$eligibility$exclude_vars <- list("elix_chf")
  expect_match(study_validate(s, lib_load())$errors, "isn't one you built", all = FALSE)
  d <- study_drop_definition(within_req(s), "custom_var_1", "eligibility")
  expect_length(d$eligibility$require_vars, 0L)
  expect_null(d$custom_codesets)
})


test_that("a combined definition can decide who is in the study", {
  con <- lab_con(4)
  t <- function(p, v) lr(p, 0, v, loinc = "2502-3", unit = "%", name = "TSAT")
  put_labs(con, lr("P1", 0, 50), lr("P2", 0, 500), t("P2", 10), lr("P3", 0, 500))
  s <- two_labs("any", "none")
  s$eligibility$require_vars <- list("custom_var_3")
  expect_setequal(build_analytic(con, s)$data$patient_id, c("P1", "P2"))
  expect_length(grep("^s_", DBI::dbListTables(con)), 0L)
})

# ---- Missing results -------------------------------------------------------
test_that("Table 1 says Not measured, and the models keep those patients", {
  set.seed(1)
  s <- lab_study(cut_rule("below", 100))
  s$exposure$variable <- "sex"
  d <- data.frame(unit_id = 1:200, patient_id = 1:200, sex = rep(c("Female", "Male"), 100), age = 60, inhospital_death = rep(c(TRUE, FALSE, FALSE, FALSE), 50),
    custom_var_1 = c(rep(NA, 50), rep(c(TRUE, FALSE), 75)))
  t <- an_table1(d, s, lib_load())
  expect_setequal(t$data$level[t$data$variable == "custom_var_1"], c("Yes", "No", "Not measured"))
  expect_true("Not measured" %in% t$gt$table_body$label)
  expect_false("Unknown" %in% t$gt$table_body$label)
})

test_that("an outcome that is often unmeasured warns, in either group or between them", {
  s <- lab_study(cut_rule("above", 5, stat = "highest"), "stay_after")
  s$exposure$variable <- "sex"
  f <- function(na_f, na_m) {
    y <- function(k) c(rep(NA, k), rep(c(TRUE, FALSE), length.out = 100 - k))
    d <- data.frame(patient_id = 1:200, unit_id = 1:200, sex = rep(c("Female", "Male"), each = 100), age = 60, custom_var_1 = c(y(na_f), y(na_m)))
    x <- feas_check(d, s, lib_load()); x[x$check == "unmeasured", ]
  }
  expect_equal(f(5, 10)$status, "pass")
  expect_match(f(5, 21)$message, "More than 20% of at least one group.*differ by more than 10")
  expect_match(f(2, 15)$message, "^The groups differ by more than 10")
})

test_that("a lab outcome gets a second analysis with the gaps counted as no", {
  con <- lab_con(80)
  put_labs(con, do.call(rbind, lapply(1:70, function(i) lr(paste0("P", i), 2, if (i %% 2) 900 else 10))))
  s <- lab_study(cut_rule("above", 100, stat = "highest"), "stay_after")
  r <- pe_run_study(con, s)
  x <- r$sensitivity
  expect_equal(unique(x$n[x$analysis == "Main"]), 70)
  expect_equal(unique(x$n[x$rule == PE_SENS_GAPS]), 80)
  expect_match(r$methods, "second analysis counted them as not having the outcome")
  expect_equal(r$definitions$drugs[1], "Ferritin")
})

# ---- Kidney injury ---------------------------------------------------------
test_that("kidney injury follows the KDIGO creatinine rules", {
  con <- lab_con(11)
  cr <- function(p, day, v, time = "08:00") lr(p, day, v, time, "2160-0", "mg/dL", "Creatinine")
  put_labs(con,
    cr("P1", 0, 1.0), cr("P1", 2, 1.3),                       # 0.3 in exactly 48 h
    cr("P2", 0, 1.0), cr("P2", 2, 1.3, "08:01"),              # a minute too late, 1.3 times
    cr("P3", 0, 1.0), cr("P3", 7, 1.5), cr("P3", 4, 1.25),    # 1.5 times on day 7
    cr("P4", 0, 0.4), cr("P4", 3, 0.5), cr("P4", 5, 0.55), cr("P4", 8, 0.6), # 1.5 times, after day 7
    cr("P5", 0, 1.0),                                         # nothing after admission
    cr("P6", 1, 1.0), cr("P6", 2, 1.1),                       # no baseline
    cr("P7", 1, 1.0), cr("P7", 2, 1.4),                       # no baseline, but a rise
    cr("P8", -200, 1.0), cr("P8", 1, 1.6),                    # an outpatient baseline
    cr("P9", 0, 1.0, NA), cr("P9", 2, 1.3, NA),               # no times: 2 calendar days
    cr("P10", 0, 2.0), cr("P10", 1, 1.5))                     # falling
  s <- t1_study("aki_kdigo"); s$covariates <- list("age")
  expect_true(study_validate(s, lib_load())$ok)
  expect_equal(unname(lval(con, s, "aki_kdigo")[paste0("P", 1:11)]),
    c(TRUE, FALSE, TRUE, FALSE, NA, NA, TRUE, TRUE, TRUE, FALSE, NA))
})

test_that("in a treatment question kidney injury counts from after the grace period", {
  sql <- compile_study({ s <- t5_study(); s$outcome$variable <- "aki_kdigo"; s$strategies$grace_days <- 2L; s })
  expect_match(sql[["var_aki_kdigo"]], "r.day >= 3 and", fixed = TRUE)
})

test_that("studies without the new pieces compile as before", {
  sql <- compile_study(t1_study())
  expect_false(any(startsWith(names(sql), "elig_")))
  expect_false(any(grepl("std_lab", sql)))
})
