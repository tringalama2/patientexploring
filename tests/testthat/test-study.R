# The study file (dev spec 5.1).

t1 <- function() {
  s <- study_new()
  s$title <- "Trends in PE admissions"
  s$eligibility$index_codeset <- "pe_i26_v1"
  s$exposure$variable <- "admission_year"
  s$outcome$variable <- "inhospital_death"
  s$covariates <- list("age", "sex", "race", "insurance")
  s
}
errs <- function(s) study_validate(s, lib_load())$errors

test_that("a new study has the documented defaults", {
  s <- study_new()
  expect_s3_class(s, "pe_study")
  expect_equal(s$unit, "index_admission")
  expect_equal(s$eligibility$dx_position, "poa_any")
  expect_equal(s$eligibility$age_min, 18L)
  expect_null(s$eligibility$age_max)
  expect_true(s$export$suppress_small_cells)
})

test_that("the T1 study is valid and warns about draft code sets", {
  local_draft_codesets()
  v <- study_validate(t1(), lib_load())
  expect_true(v$ok)
  expect_length(v$errors, 0)
  expect_true(any(grepl("unreviewed code set: Pulmonary embolism", v$warnings)))
  expect_true(any(grepl("unreviewed code set: Insurance groups", v$warnings)))
})

test_that("each broken choice gets a plain message", {
  s <- t1(); s$pathway <- "tte"; expect_match(errs(s), "no separate exposure", all = FALSE)
  s <- t1(); s$pathway <- "trial"; expect_match(errs(s), "kind of question", all = FALSE)
  s <- t1(); s$unit <- "people"; expect_match(errs(s), "unit of analysis", all = FALSE)
  s <- t1(); s$eligibility$index_codeset <- NULL; expect_match(errs(s), "Choose the diagnosis", all = FALSE)
  s <- t1(); s$eligibility$index_codeset <- "nope"; expect_match(errs(s), "unknown code set", all = FALSE)
  s <- t1(); s$eligibility$dx_position <- "first"; expect_match(errs(s), "diagnosis rule", all = FALSE)
  s <- t1(); s$eligibility$age_min <- 70L; s$eligibility$age_max <- 60L; expect_match(errs(s), "age", all = FALSE)
  s <- t1(); s$eligibility$age_min <- 120L; expect_match(errs(s), "age", all = FALSE)
  s <- t1(); s$outcome$variable <- NULL; expect_match(errs(s), "Choose an outcome", all = FALSE)
  s <- t1(); s$exposure$variable <- "zzz"; expect_match(errs(s), "unknown variable", all = FALSE)
  s <- t1(); s$outcome$variable <- "age"; expect_match(errs(s), "can't be an outcome", all = FALSE)
  s <- t1(); s$covariates <- list("los"); expect_match(errs(s), "after admission", all = FALSE)
  s <- t1(); s$covariates <- list("admission_year"); expect_match(errs(s), "both the exposure and a covariate", all = FALSE)
  s <- t1(); s$covariates <- list("age", "age"); expect_match(errs(s), "more than once", all = FALSE)
  s <- t1(); s$eligibility$exclusions <- list("nope"); expect_match(errs(s), "unknown code set", all = FALSE)
})

test_that("a study survives a save and reopen unchanged", {
  s <- t1()
  p <- withr::local_tempfile(fileext = ".json")
  study_write(s, p)
  expect_identical(study_read(p), s)
  expect_false(any(grepl("patient_id", readLines(p))))
})

test_that("a study from a newer app version is refused", {
  s <- t1(); s$schema_version <- 99L
  p <- withr::local_tempfile(fileext = ".json")
  study_write(s, p)
  expect_error(study_read(p), "newer version")
})
