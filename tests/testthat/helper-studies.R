# Example studies for engine tests.
t1_study <- function(outcome = "inhospital_death", dx_position = "poa_any") {
  s <- study_new()
  s$title <- "Trends in PE admissions"
  s$eligibility$index_codeset <- "pe_i26_v1"
  s$eligibility$dx_position <- dx_position
  s$exposure$variable <- "admission_year"
  s$outcome$variable <- outcome
  s$covariates <- list("age", "sex", "race", "insurance")
  s
}
