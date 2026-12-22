# Variable library and code sets (dev spec 6).

test_that("the shipped library loads with the core and comorbidity variables", {
  lib <- lib_load()
  core <- c(
    "age", "sex", "race", "ethnicity", "insurance", "admission_year",
    "inhospital_death", "los", "death_30d", "death_90d", "readmit_30d"
  )
  expect_true(all(core %in% names(lib)))
  expect_setequal(setdiff(names(lib), core)[!startsWith(setdiff(names(lib), core), "elix_")],
    c("charlson_score", "charlson_score_quan2011", "hfrs_score", "hfrs_group", "cirrhosis", "anemia", "icu_admit", "icu_transfer", "death_30d_discharge",
      "age_group", "race_ethnicity", "charlson_group", "arrhythmia", "prior_mi", "hyperlipidemia", "tobacco_use", "med_nonadherence", "aki_kdigo"))
  expect_equal(lib$readmit_30d$anchor, "discharge")
  expect_equal(lib$death_30d$params$days, 30L)
})

test_that("shipped code sets load with their sign-off", {
  cs <- lib_codesets()
  expect_true(all(c("pe_i26_v1", "insurance_benefit_plan_v1") %in% cs$id))
  expect_false(any(cs$draft[cs$id %in% c("pe_i26_v1", "insurance_benefit_plan_v1")]))
  expect_equal(lib_codeset("pe_i26_v1")$code, "I26")
  ins <- lib_codeset("insurance_benefit_plan_v1")
  expect_equal(ins$group[ins$label == "HMO"], "HMO (Medi-Cal or commercial)")
})

test_that("a variable whose window breaks a role is refused, naming it", {
  lib <- lib_load()
  lib$bad <- list(id = "bad", label = "Bad", kind = "binary", roles = list("covariate"),
    window = "index_stay", template = "los", params = list(), version = 1L)
  expect_error(.lib_validate(lib), "bad.*after admission")
})

test_that("missing templates and unknown code sets are refused", {
  lib <- lib_load()
  lib$t <- list(id = "t", label = "T", kind = "binary", roles = list("outcome"),
    window = "index_stay", template = "no_such_template", params = list(), version = 1L)
  expect_error(.lib_validate(lib), "no_such_template")
  lib$t$template <- "los"
  lib$t$params <- list(codeset = "no_such_set")
  expect_error(.lib_validate(lib), "no_such_set")
})

test_that("choices per role say what is allowed and why not", {
  lib <- lib_load()
  out <- lib_choices(lib, "outcome")
  expect_setequal(out$id, c("inhospital_death", "icu_transfer", "los", "death_30d", "death_90d", "death_30d_discharge", "readmit_30d", "aki_kdigo"))
  expect_true(all(out$allowed))
  local_draft_codesets()
  cov <- lib_choices(lib, "covariate")
  expect_true("insurance" %in% cov$id)
  expect_true(cov$draft[cov$id == "insurance"])
})

test_that("a variable that uses a date's place in the calendar (season, month, weekday) is refused", {
  expect_null(.calendar_part_used("select year(a.t0) as v from d_admissions a"))
  expect_null(.calendar_part_used("where d.start between u.t0 - 365 and u.t0 + interval 30 day"))
  for (bad in c("month(a.t0)", "quarter(a.t0)", "dayofweek(a.t0)", "isodow(a.t0)", "dayname(a.t0)",
                "date_part('month', a.t0)", "extract(dow from a.t0)", "strftime(a.t0, '%m')",
                "date_trunc('week', a.t0)", "weekofyear(a.t0)", "dayofyear(a.t0)")) {
    expect_false(is.null(.calendar_part_used(paste("select", bad, "from d_admissions a"))), label = bad)
  }
  lib <- lib_load()
  lib$admission_season <- list(id = "admission_season", label = "Admission season", kind = "categorical",
    roles = list("covariate"), window = "at_t0", template = "admission_year", params = list(), version = 1L)
  orig <- .lib_template_sql
  local_mocked_bindings(.lib_template_sql = function(t, ...) if (identical(t, "admission_year"))
    "select u.unit_id, case when month(u.t0) in (12, 1, 2) then 'Winter' else 'Other' end as v from s_units u" else orig(t, ...))
  expect_error(.lib_validate(lib), "admission_season.*shifted")
})
