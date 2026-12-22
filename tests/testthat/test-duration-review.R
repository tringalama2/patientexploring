# Findings of the final review of plan M8 part 3.

# T11 patients and study, from their own files.
review_src <- function(env = parent.frame()) {
  for (f in c(file.path(pe_repo_root(), "tools", "validate", "t11_duration.R"), testthat::test_path("test-t11.R"))) {
    for (e in parse(f)) if (!grepl("^suppressMessages|^if \\(sys.nframe|^test_that", deparse(e)[1])) eval(e, env)
  }
}

course_study_review <- function() { review_src(environment()); t11_study("pe_i26_v1") }
course_con_review <- function(death, stop, home = NULL, env = parent.frame()) {
  con <- mem_con(env)
  d0 <- as.Date("2022-01-10"); id <- 1:3
  setup(con, lapply(id, function(i) pe_adm(paste0("E", i), paste0("P", i), "2022-01-10", encounterdischargedate = d0 + 10,
    encounter_discharge_disposition = "Skilled Nursing Facility")), patients = data.frame(patient_id = paste0("P", id),
    patient_birth_date = as.Date("1950-01-01"), patient_sex = "Female", patient_ethnicity = "Not Hispanic or Latino",
    patient_death_date = as.Date(d0 + rep_len(death, 3) - 1)))
  o <- function(mode, a, b) do.call(rbind, lapply(id, function(i) rx(paste0("P", i), as.character(d0 + a - 1), "furosemide injection", mode,
    paste0("E", i), medication_route = "Injection", medication_order_end_date = as.character(d0 + b - 1), medication_order_ordered_date = as.character(d0 + a - 1))))
  put_orders(con, rbind(o("Inpatient", 1, stop), if (!is.null(home)) o("Outpatient", home[1], home[2])))
  con
}

test_that("a second analysis with nobody in it, or an empty cohort, doesn't stop the run", {
  review_src()
  con <- t11_con(t11_data[1:300, ])
  DBI::dbExecute(con, "update d_admission_dx set is_principal = false") # nobody under the other rule
  r <- pe_run_study(con, t11_study(), reps = 5L)
  expect_false(is.null(r$effect$risks))
  i <- which(r$sensitivity$description == "Principal diagnosis cohort")
  expect_equal(r$sensitivity$n[i], 0)
  expect_match(r$sensitivity$note[i], "Not run")
  s <- t11_study(); s$eligibility$age_min <- 90L
  r <- pe_run_study(con, s, reps = 5L)
  expect_false(pe_feasible(r$feasibility))
  expect_equal(unname(r$table1$n_by_group[["Overall"]]), 0)
})

fake_effect <- function(n, events, departed, unknown, total = 700) list(
  arms = data.frame(arm = c("A", "B"), n = n, events = events),
  censored = data.frame(arm = c("A", "B"), copies = total, departed = departed, unknown = unknown))

test_that("exported counts can't be worked out from each other", {
  # 9 patients left group A, in two small cells
  f <- out_followed(fake_effect(c(691, 400), c(100, 90), c(4, 300), c(5, 0)))
  expect_equal(f[["Followed this duration"]], c(PE_SECONDARY_MARK, "400"))
  expect_equal(f[["Length of treatment not known"]], c("<11", "0"))
  # Table 1 counts 705 patients: 5 were not analysed
  e <- fake_effect(c(400, 300), c(100, 90), c(300, 400), c(0, 0))
  expect_equal(out_followed(e, full = c(Overall = 705))[["All patients"]], rep(PE_SECONDARY_MARK, 2))
  # deaths: 262 followed either duration, 252 the longer, so 10 only the shorter
  expect_true(.events_hidden(c(112, 252), 262, 400)$either)
  expect_false(.events_hidden(c(112, 252), 312, 400)$either)
  # 255 deaths in Table 1 and 252 in the longer group: 3 left it
  expect_equal(.events_hidden(c(112, 252), 312, 255)$arm, c(FALSE, TRUE))
  # and both reach the tables
  review_src()
  r <- pe_run_study(t11_con(t11_data[1:400, ]), t11_study(), reps = 5L)
  r$effect$arms$events <- c(30, 60); r$sensitivity$events <- 65; r$effect$deaths <- 90
  expect_equal(unique(.out_sens(r, FALSE)$Events), PE_SECONDARY_MARK)
  expect_equal(unique(.out_sens(r, TRUE)$Events), "65")
  r$effect$deaths <- 63
  expect_equal(out_effect(r$effect)$Events[1:2], c("30", PE_SECONDARY_MARK))
  # nothing per patient stays in the results, and no figure counts patients
  expect_null(r$effect$weights)
  geoms <- unname(vapply(r$plots$weights$layers, function(l) class(l$geom)[1], ""))
  expect_equal(geoms, "GeomDensity")
})

test_that("leaving a duration comparison brings back the comparison treatment on the screen", {
  s <- study_add_custom_medset(t5_study(), "Furosemide", data.frame(field = "drug", value = "furosemide"))
  s$strategies$control <- attr(s, "new_id"); s$time_zero$anchor <- "discharge_date"; s$outcome$variable <- NULL
  st <- shiny::reactiveValues(study = s, study_rev = 0L, con = NULL, results = NULL, notes = character(0))
  pe_test_server(mod_exposure_server, args = list(state = st), {
    session$setInputs(treat = "glucocorticoid_systemic_v1", control = "custom_1", grace = 1, new_user = 90, compare = "treatment")
    session$setInputs(compare = "duration")
    expect_equal(state$study$strategies$control, "none")
    expect_match(paste(state$notes, collapse = " "), "Time zero was changed")
    session$setInputs(grace = 2)
    expect_equal(state$study$strategies$control, "none")
    expect_length(state$notes, 0)
    session$setInputs(compare = "treatment")
    expect_equal(state$study$strategies$control, "custom_1")
  })
})

test_that("a death the day after an unknown course's last known day counts as unknown, like the survivors", {
  con <- course_con_review(death = c(12, 13, NA), stop = 15)   # on treatment at discharge (day 11), to a nursing facility
  d <- build_analytic(con, course_study_review())$data
  expect_equal(d$course_reason[order(d$patient_id)], c("unknown", "unknown", "unknown"))
  con <- course_con_review(death = c(11, 13, NA), stop = 15)
  d <- build_analytic(con, course_study_review())$data
  expect_equal(d$course_reason[order(d$patient_id)][1], "died")
  # an outpatient order that ended during the stay isn't a discharge prescription
  con <- course_con_review(death = NA, stop = 9, home = c(2, 3))
  d <- build_analytic(con, course_study_review())$data
  expect_equal(d$known_days, rep(9L, 3)); expect_equal(d$n_rx, rep(0L, 3)); expect_false(any(d$home_on_drug))
})
test_that("the outcome screen counts from the start of treatment in a duration study", {
  review_src()
  lib <- lib_load()
  expect_match(as.character(.about_var(lib$death_30d, t11_study())), "30 days after treatment starts")
  expect_match(as.character(.about_var(lib$death_30d)), "30 days after admission")
})

test_that("hospital days only is named in every results title that gives a risk", {
  review_src()
  d <- t11_data; d$want[d$id %% 4 == 0] <- 6
  r <- pe_run_study(t11_con(d, rx = ifelse(d$id %% 4 == 0, 90, NA)), t11_study(), reps = 5L)
  expect_true(all(c("Risk, shorter course in hospital", "Risk, longer course in hospital") %in% names(.out_sens(r, TRUE))))
})

test_that("starting the refits from the main fit gives the same weights", {
  review_src()
  d <- t11_data
  course <- data.frame(unit_id = d$id, known_days = pmin(d$want, ifelse(is.na(d$death), Inf, d$death)), death_day = d$death)
  course$reason <- ifelse(!is.na(d$death) & d$death <= d$want + 1, "died", "stopped")
  x <- ccw_expand(course, list(short = c(1, 3), long = c(5, Inf)), 30)
  covs <- data.frame(age = d$age, z = d$id %% 7)
  f <- .with_seed(1, tabulate(sample.int(nrow(d), replace = TRUE), nrow(d)))
  main <- ccw_weights(x, covs)
  expect_equal(ccw_weights(x, covs, f, start = main$coef)$weights, ccw_weights(x, covs, f)$weights, tolerance = 1e-4)
})
