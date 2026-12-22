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

# Admission fixtures shared by engine tests.
pe_adm <- function(id, pid, date, poa = "Y", princ = FALSE, ...) {
  list(
    enc = adm(id, pid = pid, date = date, ...),
    dx = rbind(
      dxrow("I26.99", "Hospital Problem", princ, start = date, enc = id, pid = pid),
      dxrow("I26.99", "Billing Diagnosis", FALSE, start = date, poa = poa, enc = id, pid = pid)
    )
  )
}
rbind_fill <- function(dfs) {
  cols <- unique(unlist(lapply(dfs, names)))
  do.call(rbind, lapply(dfs, function(d) {
    for (cl in setdiff(cols, names(d))) {
      proto <- Filter(function(x) cl %in% names(x), dfs)[[1]][[cl]]
      d[[cl]] <- proto[rep(NA_integer_, nrow(d))]
    }
    d[cols]
  }))
}
setup <- function(con, rows, patients = NULL, coverage = NULL) {
  enc <- rbind_fill(lapply(rows, `[[`, "enc"))
  dx <- do.call(rbind, lapply(rows, `[[`, "dx"))
  if (is.null(patients)) {
    pids <- unique(enc$patient_id)
    patients <- data.frame(patient_id = pids, patient_birth_date = as.Date("1950-01-01"),
      patient_sex = "Female", patient_ethnicity = "Not Hispanic or Latino")
  }
  fixture_std(con, enc, dx, patients, coverage)
}
run <- function(con, s, ...) build_analytic(con, s, lib_load(), ...)

# Every shipped code set is signed off, so tests of the DRAFT labelling mark
# some sets as drafts for the duration of one test.
local_draft_codesets <- function(ids = c("pe_i26_v1", "insurance_benefit_plan_v1", "elix_ahrq_v2025"),
                                 env = parent.frame()) {
  orig <- lib_codesets
  testthat::local_mocked_bindings(
    lib_codesets = function() {
      x <- orig()
      x$draft[x$id %in% ids] <- TRUE
      x
    },
    .env = env
  )
}

# shiny::testServer, quieting one environment-only warning: a shiny built from
# source here keeps srcrefs, and shiny's stack-trace pruning then re-reads its
# own UTF-8 source comments in the C locale it assumes for them.
pe_test_server <- function(app, expr, ...) {
  call <- substitute(shiny::testServer(app, expr, ...))
  env <- parent.frame()
  withCallingHandlers(
    eval(call, env),
    warning = function(w) {
      if (grepl("cannot be translated from 'ANSI_X3.4-1968'", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    }
  )
}

# T5 (design spec 8, plan M5b): systemic corticosteroids ordered within 1 day
# vs. none in community-acquired pneumonia admissions (COVID-19 excluded),
# 30-day death, 90-day washout, pathway B. Target trial: STEP (Blum, Lancet
# 2015). A software test, not a study.
t5_study <- function() {
  s <- study_new("tte")
  s$title <- "Steroids vs none in community-acquired pneumonia"
  s$eligibility$index_codeset <- "cap_v1"
  s$eligibility$exclusions <- list("covid19_v1", "pneumonia_not_cap_v1")
  s$strategies$treat <- "glucocorticoid_systemic_v1"
  s$strategies$grace_days <- 1L
  s$strategies$new_user_days <- 90L
  s$outcome$variable <- "death_30d"
  s$covariates <- list("age", "sex", "race", "insurance", "elix_count")
  s
}

# One T5 run per test session (it takes a few seconds).
.t5_cache <- new.env()
t5_results <- function() {
  if (is.null(.t5_cache$r)) .t5_cache$r <- pe_run_study(pe_t5_con(), t5_study(), lib_load())
  .t5_cache$r
}

within_study <- function(s, ...) { a <- list(...); for (k in names(a)) s[[k]] <- a[[k]]; s }

# Two treatments compared from discharge (the engine of plan M7): IV iron
# during the stay vs oral iron, in heart failure admissions, readmission within
# 30 days. A software test on planted data: every set is built in the study,
# the way an investigator would, and none is shipped.
hf_codes <- data.frame(code = c("I50", "I110"), match = c("prefix", "exact"))
comparator_study <- function() {
  s <- study_new("tte")
  s$title <- "IV vs oral iron in heart failure"
  s <- study_add_custom_codeset(s, "Heart failure", hf_codes)
  s$eligibility$index_codeset <- attr(s, "new_id")
  s$eligibility$exclusions <- list()
  s$time_zero$anchor <- "discharge_date"
  s <- study_add_custom_medset(s, "IV iron", data.frame(
    field = c("pharm_class", "route"), value = c("Iron Preparations", "Intravenous")))
  s$strategies$treat <- attr(s, "new_id")
  s <- study_add_custom_medset(s, "Oral iron", data.frame(
    field = c("drug", "drug", "route"), value = c("ferrous sulfate", "ferrous gluconate", "oral")))
  s$strategies$control <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  s$strategies$new_user_days <- 90L
  s$outcome$variable <- "readmit_30d"
  s$covariates <- list("age", "sex", "elix_count")
  s
}

.comparator_cache <- new.env()
comparator_results <- function() {
  if (is.null(.comparator_cache$r)) .comparator_cache$r <- pe_run_study(pe_hf_con(), comparator_study(), lib_load())
  .comparator_cache$r
}
