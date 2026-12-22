# NIS-style association studies (plan M6): the non-elective filter, grouped
# variables, new comorbidity sets, the P / I / C counts, the optional reports,
# check 24, and the two acceptance studies T7 (Chen 2024) and T8 (Ismail 2024).
source(file.path(pe_repo_root(), "tools", "validate", "fresno_checks.R"), local = TRUE)
source(file.path(pe_repo_root(), "tools", "validate", "nis_checks.R"), local = TRUE)

nis_defs <- function(s, title, codes, when, role = "exposure_a") {
  study_with_definition(s, list(role = role, title = title, what = "dx", when = when, rows = codes, edit = NULL))
}
nis_codes <- function(...) data.frame(code = c(...), match = "prefix")

# T7: myxedema coma vs other principal hypothyroidism, non-elective.
t7_study <- function(outcome = "inhospital_death") {
  s <- study_new()
  s$title <- "Myxedema coma"
  s <- study_add_custom_codeset(s, "Hypothyroidism", nis_codes("E030", "E031", "E032", "E033", "E035", "E038", "E039", "E890"))
  s$eligibility$index_codeset <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  s$eligibility$dx_position <- "principal"
  s$eligibility$admission_types <- "nonelective"
  s <- nis_defs(s, "Myxedema coma", nis_codes("E035"), "principal")
  if (is.null(s$exposure$variable)) s$exposure$variable <- s$custom_variables[[1]]$id
  s$outcome$variable <- outcome
  s$covariates <- list("age_group", "sex", "race_ethnicity", "insurance", "charlson_group")
  s
}
# T8: heart failure in hypertrophic cardiomyopathy, every admission.
t8_study <- function() {
  s <- study_new()
  s$title <- "Heart failure in HCM"
  s$unit <- "all_admissions"
  s <- study_add_custom_codeset(s, "Hypertrophic cardiomyopathy", nis_codes("I421", "I422"))
  s$eligibility$index_codeset <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  s$exposure$variable <- "elix_hf"
  s$outcome$variable <- "inhospital_death"
  s$covariates <- list("age_group", "sex", "arrhythmia", "prior_mi", "hyperlipidemia", "tobacco_use", "med_nonadherence")
  s
}

# ---- Non-elective filter ----------------------------------------------------
test_that("non-elective only drops elective stays, keeps unrecorded types, and says so", {
  con <- mem_con()
  ty <- c("Emergency", " ELECTIVE ", NA, "Something new")
  setup(con, lapply(1:4, function(i) pe_adm(paste0("E", i), paste0("P", i), "2021-03-01", encounter_admission_type = ty[i])))
  s <- t1_study()
  s$covariates <- list("age")
  s$eligibility$admission_types <- "nonelective"
  b <- build_analytic(con, s)
  expect_setequal(b$data$unit_id, c("E1", "E3", "E4"))
  i <- match("Non-elective admission", b$flow$step)
  expect_equal(b$flow$n_units[i], 3)
  expect_equal(b$flow$reason[i], "Elective admission")
  expect_equal(b$flow$step_order, seq_len(nrow(b$flow)))
  ck <- b$checks[b$checks$check == "admission_type", ]
  expect_equal(ck$status, "soft_fail")
  expect_false(grepl("[0-9]+ admissions", ck$message))
  expect_equal(count_units(con, s)[["units"]], 3)
  # later steps are counted among non-elective stays too
  DBI::dbWriteTable(con, "std_departments", data.frame(departments_encounter_id = paste0("E", 1:4), department_name = "4N ICU",
    department_type = "Admit"))
  s$eligibility$icu_admission <- "icu_only"
  f <- build_analytic(con, s)$flow
  expect_equal(f$n_units[f$step == "Admitted to the ICU"], 3)
  s$eligibility$admission_types <- "all"
  expect_false("Non-elective admission" %in% build_analytic(con, s)$flow$step)
  s$eligibility$admission_types <- "maybe"
  expect_match(study_validate(s, lib_load())$errors, "non-elective", all = FALSE)
})

test_that("the methods, protocol and an older study file handle the admission type rule", {
  s <- t1_study()
  expect_false(grepl("lective", out_methods(s, lib_load())))
  s$eligibility$admission_types <- "nonelective"
  expect_match(out_methods(s, lib_load()), "Elective admissions were excluded; admissions with no recorded or recognized admission type were kept.")
  t5 <- t5_study()
  t5$eligibility$admission_types <- "nonelective"
  expect_match(out_protocol_table(t5, lib_load())$`Target trial`[1], "^Adults admitted non-electively with")
  old <- unclass(t1_study())
  old$schema_version <- 1L
  old$eligibility$admission_types <- NULL
  old$report <- NULL
  new <- study_fill_defaults(old)
  expect_equal(new$eligibility$admission_types, "all")
  expect_false(new$report$trend)
})

# ---- Grouped variables ------------------------------------------------------
test_that("age groups, and combined race and ethnicity, follow their rules", {
  con <- mem_con()
  birth <- as.Date(c("2004-01-01", "1980-01-01", "1970-01-01", "1950-01-01", "1930-01-01", "1980-01-01", "1980-01-01"))
  eth <- c("Hispanic or Latino", "Not Hispanic or Latino", "Not Hispanic or Latino", "Not Hispanic or Latino", NA, "Hispanic", "Non-Hispanic")
  setup(con, lapply(1:7, function(i) pe_adm(paste0("E", i), paste0("P", i), "2021-03-01")),
    patients = data.frame(patient_id = paste0("P", 1:7), patient_birth_date = birth, patient_sex = "Female", patient_ethnicity = eth))
  DBI::dbWriteTable(con, "std_patient_race", data.frame(patient_id = c("P1", "P2", "P3", "P3", "P4", "P5", "P7"),
    patient_race_derived = c("White", "White", "White", "Asian", "Black or African American", "White", "Unknown/Declined")), overwrite = TRUE)
  s <- t1_study()
  s$eligibility$age_min <- NULL
  s$covariates <- list("age_group", "race_ethnicity")
  d <- build_analytic(con, s)$data
  d <- d[order(d$unit_id), ]
  expect_equal(d$age_group, c("Under 18", "18 to 44", "45 to 64", "65 to 79", "80 and over", "18 to 44", "18 to 44"))
  expect_equal(d$race_ethnicity, c("Hispanic", "Non-Hispanic White", "Non-Hispanic Other or Multiracial", "Non-Hispanic Black",
    "Unknown", "Hispanic", "Unknown"))
})

test_that("a natural order sets the comparison level and the Table 1 order; levels match the SQL", {
  expect_equal(.level_order(c("80 and over", "80 and over", "45 to 64", "Unknown"), c("18 to 44", "45 to 64", "65 to 79", "80 and over")),
    c("45 to 64", "80 and over", "Unknown"))
  expect_equal(.level_order(c("b", "b", "a")), c("b", "a"))
  expect_equal(.level_order(c("Unknown")), "Unknown")
  lib <- lib_load()
  for (v in c("age_group", "charlson_group")) {
    sql <- .lib_template_sql(v)
    if (v == "age_group") for (l in unlist(lib[[v]]$levels)) expect_true(grepl(sprintf("'%s'", l), sql, fixed = TRUE))
  }
  con <- pe_nis_con()
  s <- t7_study()
  s$covariates <- list("charlson_group")
  s$exposure$variable <- "age_group"
  b <- build_analytic(con, s)
  expect_true(all(b$data$charlson_group %in% unlist(lib$charlson_group$levels)))
  t1 <- an_table1(b$data, s, lib)
  expect_equal(t1$groups[1], "18 to 44")
  lv <- unique(t1$data$level[t1$data$variable == "charlson_group"])
  expect_equal(lv, intersect(unlist(lib$charlson_group$levels), lv))
  score <- { s2 <- s; s2$covariates <- list("charlson_score"); build_analytic(con, s2)$data }
  expect_equal(b$data$charlson_group, ifelse(score$charlson_score >= 3, "3 or more", as.character(score$charlson_score)))
})

test_that("two variables that measure the same thing: refused with the exposure, a warning as covariates", {
  lib <- lib_load()
  s <- t1_study()
  s$covariates <- list("age", "age_group")
  v <- study_validate(s, lib)
  expect_true(v$ok)
  expect_match(v$warnings, "measure the same thing; adjust for one", all = FALSE)
  s$exposure$variable <- "age_group"
  s$covariates <- list("age", "sex")
  expect_match(study_validate(s, lib)$errors, "Age.*same thing as the exposure", all = FALSE)
  r <- study_reconcile(s, lib)
  expect_equal(r$study$covariates, list("sex"))
  expect_match(r$notes, "measures the same thing as the exposure", all = FALSE)
  o <- covariate_options(lib, s)
  expect_false(o$allowed[o$id == "age"])
  s$exposure$variable <- "age" # declared on age_group only, so check the other direction
  s$covariates <- list("age_group")
  expect_match(study_validate(s, lib)$errors, "same thing as the exposure", all = FALSE)
})

test_that("the new comorbidity sets hold the codes their sources list", {
  hit <- function(id, codes) {
    x <- .normalize_codeset(lib_codeset(id))
    vapply(codes, function(cd) any(ifelse(x$match == "prefix", startsWith(cd, x$code), x$code == cd)), TRUE, USE.NAMES = FALSE)
  }
  # CRAN comorbidity 1.1.0, .maps$elixhauser_icd10_quan$carit
  expect_setequal(lib_codeset("arrhythmia_quan2005_v1")$code,
    c("I441", "I442", "I443", "I456", "I459", "I47", "I48", "I49", "R000", "R001", "R008", "T821", "Z450", "Z950"))
  expect_equal(hit("prior_mi_v1", c("I252", "I214", "I251")), c(TRUE, FALSE, FALSE))
  expect_equal(hit("hyperlipidemia_v1", c("E7801", "E7849", "E785", "E786", "E7870")), c(TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(hit("tobacco_use_v1", c("F17210", "Z720", "Z87891", "Z87890")), c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(hit("med_nonadherence_v1", c("Z91120", "Z91148", "Z9114", "Z91110", "Z91158", "Z91199")), c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
})

# ---- P, I and C -------------------------------------------------------------
test_that("the P, I and C counts match the analysis and warn when a comparison can't be made", {
  con <- pe_nis_con()
  s <- t7_study()
  n <- count_groups(con, s)
  d <- build_analytic(con, s)$data
  expect_equal(n$n[n$group == "Yes"], sum(d[[s$exposure$variable]]))
  expect_equal(sum(n$n), nrow(d))
  v <- lib_for_study(s, lib_load())[[s$exposure$variable]]
  x <- pico_text(n, v)
  expect_match(x$lines, "^Study population \\(P\\)", all = FALSE)
  expect_match(x$lines, "^Exposed \\(I\\), myxedema coma", all = FALSE)
  expect_length(x$warnings, 0)
  g <- function(yes, no) tibble::tibble(group = c("No", "Yes"), n = c(no, yes))
  expect_match(pico_text(g(0, 100), v)$warnings, "No admission in the study has this exposure")
  expect_match(pico_text(g(100, 0), v)$warnings, "no one to compare with")
  expect_match(pico_text(g(20, 100), v)$warnings, "Fewer than 50")
  expect_length(pico_text(g(0, 0), v)$warnings, 0) # an empty cohort is screen 2's message
  y <- pico_text(tibble::tibble(group = c("2020", "2021", "Unknown"), n = c(60, 40, 3)), lib_load()$admission_year)
  expect_match(y$lines, "2020: 60 (comparison group)", fixed = TRUE, all = FALSE)
  expect_match(y$lines, "Unknown: 3", all = FALSE)
  expect_equal(count_groups(con, { s$exposure$variable <- "age"; s$covariates <- list(); s })$group, NA_character_)
  expect_false(any(grepl("^(s_|codeset_)", DBI::dbListTables(con))))
})

# ---- Optional reports -------------------------------------------------------
test_that("the difference in mean length of stay is opt-in and matches a direct calculation", {
  con <- pe_nis_con()
  s <- t7_study("los")
  s$covariates <- list()
  lib <- lib_load()
  d <- build_analytic(con, s)$data
  expect_null(an_los(d, s, lib)$mean_difference)
  s$report$mean_difference <- TRUE
  m <- an_los(d, s, lib)
  k <- d[!is.na(d$los) & d$los > 0, ]
  x <- k[[s$exposure$variable]]
  expect_equal(m$mean_difference$estimate_unadj, mean(k$los[x]) - mean(k$los[!x]))
  # HC1 for two groups: each group's squared spread over its size, times n / (n - 2)
  ss <- function(v) sum((v - mean(v))^2) / length(v)^2
  se <- sqrt((ss(k$los[x]) + ss(k$los[!x])) * nrow(k) / (nrow(k) - 2))
  expect_equal(m$mean_difference$conf_high_unadj - m$mean_difference$estimate_unadj, 1.959964 * se, tolerance = 1e-6)
  tb <- out_regression(m)
  expect_match(tb$Comparison, "^Ratio of geometric means: Yes vs No$|^Difference in means, days: Yes vs No$")
  expect_equal(nrow(tb), 2)
  m$table$min_cell <- m$mean_difference$min_cell <- 5
  expect_true(all(out_regression(m)[[2]] == ""))
  expect_match(out_methods(s, lib), "difference in mean length of stay in days")
})

test_that("p for trend is opt-in, only by admission year and only on yes/no rows", {
  d <- tibble::tibble(unit_id = as.character(1:400), patient_id = as.character(1:400), t0 = as.Date("2021-01-01"),
    admission_year = rep(2021:2024, each = 100), cirrhosis = rep(c(20, 30, 46, 50), each = 100) > rep(1:100, 4),
    sex = rep(c("Female", "Male"), 200), inhospital_death = rep(c(TRUE, rep(FALSE, 9)), 40))
  s <- t1_study()
  s$covariates <- list("sex", "cirrhosis")
  lib <- lib_load()
  expect_false("p for trend" %in% names(out_table1(an_table1(d, s, lib))))
  s$report$trend <- TRUE
  t1 <- an_table1(d, s, lib)
  want <- stats::prop.trend.test(c(19, 29, 45, 49), rep(100, 4), 2021:2024)$p.value
  expect_equal(unique(t1$data$p_trend[t1$data$variable == "cirrhosis"]), want)
  expect_true(all(is.na(t1$data$p_trend[t1$data$variable == "sex"])))
  tb <- out_table1(t1, exact_counts = TRUE)
  expect_equal(tb$`p for trend`[tb$Characteristic == "Cirrhosis"], .fmt_p(want))
  # deaths are 10 a year, so the export withholds that p value
  sup <- out_table1(t1)
  expect_equal(sup$`p for trend`[grepl("death", sup$Characteristic)], PE_SECONDARY_MARK)
  expect_equal(sup$`p for trend`[sup$Characteristic == "Cirrhosis"], .fmt_p(want))
  s$unit <- "all_admissions"
  cl <- unique(an_table1(d, s, lib)$data$p_trend[t1$data$variable == "cirrhosis"])
  expect_true(cl > 0 && cl < 0.05)
  s$exposure$variable <- "sex"
  s$covariates <- list("cirrhosis")
  expect_false("p for trend" %in% names(out_table1(an_table1(d, s, lib))))
})

# ---- Check 24 ---------------------------------------------------------------
test_that("check 24 returns aggregates only", {
  res <- nis_checks(pe_nis_con())
  expect_named(res, c("nis_admission_type", "nis_admission_source", "nis_hcm", "nis_hypothyroid"))
  expect_equal(res$nis_admission_type$read_as[res$nis_admission_type$label == "Elective"], "elective")
  for (nm in names(res)) {
    txt <- unlist(lapply(res[[nm]], as.character))
    expect_false(any(grepl("SYN[0-9]|E[0-9]{9}|[0-9]{4}-[0-9]{2}-[0-9]{2}", txt)), label = nm)
    expect_false(any(grepl("^([1-9]|10)$", txt)), label = nm)
  }
  expect_false(any(res$nis_hypothyroid$admissions == "0"))
  tiny <- nis_checks(pe_test_con()) # an export with neither condition
  expect_equal(unname(tiny$nis_hcm$admissions[1]), "0")
})

test_that("check 24 doesn't let a hidden count be worked out by subtraction", {
  # rows: whole, part of 1 (complement 5), small part, part of 1 (safe)
  n <- data.frame(adm = c(534, 529, 5, 100), pts = c(500, 495, 5, 90), deaths = c(60, 58, 1, 20))
  x <- .nc_counts(n, within = list(NULL, 1, 1, 1))
  expect_equal(x$admissions, c("534", "hidden", "<11", "100"))
  expect_equal(x$patients, c("500", "hidden", "<11", "90"))
  expect_equal(x$in_hospital_deaths, c("60", "hidden", "<11", "20"))
  # deaths give away the survivors
  expect_equal(.nc_counts(data.frame(adm = 40, pts = 40, deaths = 35), list(NULL))$in_hospital_deaths, "hidden")
  # a lone small row in a table with a known total takes the next smallest with it
  y <- .nc_labels(data.frame(label = c("A", "B", "C"), n = c(100, 20, 5)), 125)
  expect_equal(y$admissions, c("100", "hidden", "<11"))
  expect_equal(y$share, c("80.0%", "hidden", "hidden"))
  z <- .nc_labels(data.frame(label = c("A", "B"), n = c(100, 25)), 125)
  expect_equal(z$share, c("80.0%", "20.0%"))
  # no row that is "the rest" of another
  expect_false(any(grepl("any other", nis_checks(pe_nis_con())$nis_hypothyroid$group)))
})

test_that("a comparison group that is too small is caught before a run", {
  d <- tibble::tibble(unit_id = as.character(1:603), patient_id = unit_id,
    age_group = rep(c("18 to 44", "45 to 64", "65 to 79"), c(3, 300, 300)), inhospital_death = rep(c(TRUE, FALSE, FALSE), 201))
  s <- t1_study()
  s$exposure$variable <- "age_group"
  s$covariates <- list()
  f <- feas_check(d, s, lib_load())
  expect_equal(f$status[f$check == "exposed"], "hard_fail")
  g <- function(...) tibble::tibble(group = c("18 to 44", "45 to 64"), n = c(...))
  expect_match(pico_text(g(3, 300), lib_load()$age_group)$warnings, "At least one group has fewer than 50")
  b <- tibble::tibble(group = c("Yes", "No"), n = c(300, 3))
  expect_match(pico_text(b, lib_load()$prior_mi)$warnings, "comparison group has fewer than 50")
})

test_that("the Word export withholds the year trend p value when a small cell sits behind it", {
  m <- list(p_trend = 0.0004, table = data.frame(min_cell = c(4, 30)))
  expect_null(.trend_note(m, exact_counts = FALSE))
  expect_match(.trend_note(m, exact_counts = TRUE), "<0.001")
  m$table$min_cell <- c(12, 30)
  expect_match(.trend_note(m, exact_counts = FALSE), "<0.001")
  expect_null(.trend_note(list(p_trend = NA_real_, table = m$table), TRUE))
})

test_that("methods name both the trend test and the difference in means", {
  s <- t1_study()
  s$exposure$variable <- "admission_year"
  s$outcome$variable <- "los"
  s$covariates <- list("age")
  s$report$mean_difference <- TRUE
  s$eligibility$admission_types <- "nonelective"
  txt <- pe_run_study(pe_nis_con(), {s$eligibility$index_codeset <- t1_study()$eligibility$index_codeset; s})$methods
  expect_match(txt, "test for linear trend")
  expect_match(txt, "difference in mean length of stay in days")
  expect_match(txt, "no recorded or recognized admission type were kept")
})

test_that("only a recorded 'not Hispanic' counts as not Hispanic, however it is spelled", {
  con <- mem_con()
  e <- c("NonHispanic", "Non-Hispanic", "Not Hispanic or Latino", "Not specified", "Hispanic or Latino")
  DBI::dbWriteTable(con, "eu", data.frame(unit_id = as.character(1:5), patient_id = as.character(1:5)))
  DBI::dbWriteTable(con, "std_patients", data.frame(patient_id = as.character(1:5), patient_ethnicity = e))
  DBI::dbWriteTable(con, "std_patient_race", data.frame(patient_id = as.character(1:5), patient_race_derived = "White"))
  sql <- paste(readLines(system.file("sql/var/race_ethnicity.sql", package = "patientexploring")), collapse = "\n")
  x <- DBI::dbGetQuery(con, gsub("{{units}}", "eu", sql, fixed = TRUE))
  w <- "Non-Hispanic White"
  expect_equal(x$value[order(x$unit_id)], c(w, w, w, "Unknown", "Hispanic"))
})

# ---- Acceptance studies -----------------------------------------------------
test_that("T7 (Chen-style): myxedema coma vs the other principal hypothyroidism admissions", {
  con <- pe_nis_con()
  s <- t7_study()
  expect_true(study_validate(s, lib_load())$ok)
  r <- pe_run_study(con, s)
  expect_false(any(r$feasibility$status == "hard_fail"))
  expect_true("Non-elective admission" %in% r$flow$step)
  # I and C counted straight from the source tables
  q <- DBI::dbGetQuery(con, "with q as (
    select a.patient_id, a.principal_dx, a.age_at_t0, row_number() over (partition by a.patient_id order by a.t0, a.encounter_id) as rn
    from d_admissions a join std_encounters e using (encounter_id)
    where not a.is_observation and a.principal_dx in ('E035', 'E039') and a.t0 between date '2020-06-01' and date '2025-05-31'
      and a.age_at_t0 >= 18 and e.encounter_admission_type <> 'Elective')
    select (count(*) filter (where principal_dx = 'E035'))::double as i, (count(*) filter (where principal_dx = 'E039'))::double as c
    from q where rn = 1")
  expect_equal(r$table1$n_by_group[["Yes"]], q$i)
  expect_equal(r$table1$n_by_group[["No"]], q$c)
  # the other diagnosis rule would change who P is, so it isn't run
  expect_false("Sensitivity" %in% r$sensitivity$analysis)
  expect_match(r$methods, "We did not repeat the analysis with the other diagnosis rule")
  expect_match(r$methods, "compared with all other qualifying admissions")
  expect_true(all(r$model$table$estimate_adj > 1)) # planted: 15% vs 5% deaths
  s <- t7_study("los")
  s$report$mean_difference <- TRUE
  l <- pe_run_study(con, s)
  expect_lt(abs(l$model$mean_difference$estimate_adj - 3), 1.5) # planted: three days
})

test_that("T8 (Ismail-style): heart failure in HCM, every admission, and hospital-acquired heart failure isn't an exposure", {
  con <- pe_nis_con()
  s <- t8_study()
  r <- pe_run_study(con, s)
  expect_false(any(r$feasibility$status == "hard_fail"))
  expect_equal(r$model$se_type, "cluster (patient)")
  expect_true(all(r$model$table$estimate_adj > 1))
  expect_true("Sensitivity" %in% r$sensitivity$analysis)
  d <- build_analytic(con, s)$data
  own <- DBI::dbGetQuery(con, "select encounter_id,
      bool_or(poa_code = 'Y') as poa, bool_or(poa_code = 'N') as hac
    from (select diagnoses_encounter_id as encounter_id, poa_code from std_diagnoses
      where icd10_norm = 'I509' and diagnosis_type = 'Billing Diagnosis') group by 1")
  before <- DBI::dbGetQuery(con, "select distinct a.encounter_id from d_admissions a join std_diagnoses d on d.patient_id = a.patient_id
    where starts_with(d.icd10_norm, 'I50') and d.diagnoses_encounter_id <> a.encounter_id
      and d.diagnosis_start_date between a.t0 - 365 and a.t0 - 1")$encounter_id
  hac <- setdiff(own$encounter_id[own$hac & !own$poa], before)
  expect_gt(sum(d$unit_id %in% hac), 0)
  expect_false(any(d$elix_hf[d$unit_id %in% hac]))
  expect_true(all(d$elix_hf[d$unit_id %in% own$encounter_id[own$poa]]))
})
