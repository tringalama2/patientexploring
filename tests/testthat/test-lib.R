# Variable library and code sets (dev spec 6).

test_that("the shipped library loads with the core and comorbidity variables", {
  lib <- lib_load()
  core <- c(
    "age", "sex", "race", "ethnicity", "insurance", "admission_year",
    "inhospital_death", "los", "death_30d", "death_90d", "readmit_30d"
  )
  expect_true(all(core %in% names(lib)))
  expect_setequal(setdiff(names(lib), core)[!startsWith(setdiff(names(lib), core), "elix_")],
    c("charlson_score", "charlson_score_quan2011", "hfrs_score", "hfrs_group", "cirrhosis", "tavr_during_stay"))
  expect_equal(lib$readmit_30d$anchor, "discharge")
  expect_equal(lib$death_30d$params$days, 30L)
})

test_that("a shipped code set is a draft until Steve signs it off", {
  cs <- lib_codesets()
  expect_true(all(c("pe_i26_v1", "insurance_benefit_plan_v1") %in% cs$id))
  expect_true(all(cs$draft[is.na(cs$version) | !cs$id %in% c("cirrhosis_v1", "aortic_stenosis_v1", "sepsis_v1")]))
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
  expect_setequal(out$id, c("inhospital_death", "los", "death_30d", "death_90d", "readmit_30d", "tavr_during_stay"))
  expect_true(all(out$allowed))
  cov <- lib_choices(lib, "covariate")
  expect_true("insurance" %in% cov$id)
  expect_true(cov$draft[cov$id == "insurance"])
})
