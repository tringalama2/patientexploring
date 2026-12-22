# Counting the days of a course of treatment (plan M8 task 13).

# Patient Pi is admitted 2022-01-10 and discharged 2022-01-20 (day 1 is
# January 10 when the drug starts at admission).
d0 <- as.Date("2022-01-10")
io <- function(p, start, stop, disc = NA, drug = "furosemide injection", ...) rx(p, d0 + start - 1, drug, mode = "Inpatient", enc = sub("P", "E", p),
  medication_order_end_date = if (is.na(stop)) NA else as.character(d0 + stop - 1),
  medication_order_discontinued_date = if (is.na(disc)) NA else as.character(d0 + disc - 1), medication_order_ordered_date = d0 + start - 1, ...)
# a discharge prescription, ordered on the day of discharge (day 11)
dr <- function(p, stop, start = 11, ...) rx(p, d0 + start - 1, "furosemide 40 mg tablet", mode = "Outpatient", enc = sub("P", "E", p),
  medication_order_end_date = if (is.na(stop)) NA else as.character(d0 + stop - 1), medication_order_ordered_date = d0 + 10, ...)
course_con <- function(orders, n = length(unique(orders$patient_id)), dispo = "Home or Self Care", death = NA, env = parent.frame()) {
  con <- mem_con(env)
  dispo <- rep_len(dispo, n)
  pts <- data.frame(patient_id = paste0("P", seq_len(n)), patient_birth_date = as.Date("1950-01-01"), patient_sex = "Female",
    patient_ethnicity = "Not Hispanic or Latino", patient_death_date = as.Date(rep_len(death, n)))
  setup(con, lapply(seq_len(n), function(i) pe_adm(paste0("E", i), paste0("P", i), "2022-01-10",
    encounterdischargedate = d0 + 10, encounter_discharge_disposition = dispo[i])), patients = pts)
  put_orders(con, orders)
  con
}
duration_study <- function(short = c(1, 3), long = c(5, NA), ...) {
  s <- study_new("tte")
  s$eligibility$index_codeset <- "pe_i26_v1"
  s <- study_add_custom_medset(s, "Furosemide", data.frame(field = "drug", value = "FUROSEMIDE"))
  s$strategies$treat <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  s$strategies$duration <- utils::modifyList(duration_defaults(), list(short_min = short[1], short_max = short[2], long_min = long[1],
    long_max = if (is.na(long[2])) NULL else long[2], ...))
  s$time_zero$anchor <- "treatment_start"
  s$outcome$variable <- "death_30d"
  s$covariates <- list("age"); s$describe <- list()
  s
}
course <- function(con, s = duration_study()) {
  d <- build_analytic(con, s)$data
  d <- d[order(as.integer(sub("P", "", d$patient_id))), ]
  data.frame(id = d$patient_id, days = d$known_days, reason = d$course_reason)
}
is_course <- function(x, days, reason) { expect_equal(x$days, days); expect_equal(x$reason, reason) }

test_that("hospital orders are joined into one course", {
  con <- course_con(rbind(
    io("P1", 1, 3), io("P1", 2, 4),                                             # overlap counts once
    io("P2", 1, 2), io("P2", 3, 6, drug = "furosemide 40 mg tablet", medication_route = "Oral"), # IV to oral
    io("P3", 1, 2), io("P3", 4, 5),                                             # one day without: goes on
    io("P4", 1, 2), io("P4", 5, 6),                                             # two days without: ended
    io("P5", 1, 8, disc = 3),                                                   # the earlier stop date
    io("P6", 1, 3, disc = 200),                                                 # a late clean-up date
    io("P7", 3, 5),                                                             # starts on day 3 of the stay
    io("P8", 1, 3), io("P8", 2, 1)))                                            # stops before it starts: cancelled
  is_course(course(con), c(4L, 6L, 5L, 2L, 3L, 3L, 3L, 3L), rep("stopped", 8))
  b <- build_analytic(con, duration_study())
  expect_equal(sort(unique(b$data$start_day)), c(0, 2))
  # a gap of 0 or 2 days, for the sensitivity analyses
  expect_equal(course(con, duration_study(gap = 0L))$days[3:4], c(2L, 2L))
  expect_equal(course(con, duration_study(gap = 2L))$days[3:4], c(5L, 6L))
})

test_that("an order with no stop date leaves the course unknown unless a later order continues it", {
  con <- course_con(rbind(io("P1", 1, NA), io("P2", 1, NA), io("P2", 3, 5), io("P3", 1, 4), io("P3", 2, NA)))
  is_course(course(con), c(1L, 5L, 4L), c("unknown", "stopped", "unknown"))
  expect_equal(build_analytic(con, duration_study())$data$hosp_known, c(FALSE, TRUE, FALSE))
})

test_that("what happens at discharge depends on the prescription and where the patient went", {
  o <- rbind(
    io("P1", 1, 15),                         # planned past discharge, home, no prescription
    io("P2", 1, 15), dr("P2", 18),           # a prescription goes on to day 18
    io("P3", 1, 15), dr("P3", NA),           # one with no stop date
    io("P4", 1, 15), dr("P4", 60),           # one longer than the limit
    io("P5", 1, 15),                         # to a nursing facility, no prescription
    io("P6", 1, 4),                          # to a nursing facility, but stopped before
    io("P7", 1, 4), dr("P7", 18),            # a prescription a week after stopping isn't this course
    io("P8", 1, 11), dr("P8", 14), dr("P8", 20, start = 15)) # a taper in two prescriptions
  con <- course_con(o, dispo = c(rep("Home or Self Care", 4), rep("Skilled Nursing Facility", 2), rep("Home or Self Care", 2)))
  is_course(course(con), c(11L, 18L, 11L, 11L, 11L, 4L, 4L, 20L),
    c("stopped", "stopped", "unknown", "unknown", "unknown", "stopped", "stopped", "stopped"))
  # hospital days only
  h <- course(con, duration_study(hospital_only = TRUE))
  is_course(h, c(11L, 11L, 11L, 11L, 11L, 4L, 4L, 11L), c("stopped", "unknown", "unknown", "unknown", "unknown", "stopped", "stopped", "unknown"))
  d <- build_analytic(con, duration_study())$data
  expect_equal(c(sum(d$n_rx), sum(d$n_rx_ok)), c(6, 4))
  expect_equal(sum(d$home_on_drug), 4)
})

test_that("a nursing home isn't home, and a death on treatment isn't a stop", {
  con <- course_con(rbind(io("P1", 1, 15), io("P2", 1, 15)), dispo = c("Nursing Home", "Home Health Care Svc"))
  expect_equal(course(con)$reason, c("unknown", "stopped"))
  con <- course_con(rbind(io("P1", 1, 8), io("P2", 1, 3), io("P3", 1, 4)), death = d0 + 4) # all die on day 5
  is_course(course(con), c(5L, 3L, 4L), c("died", "stopped", "died"))
  expect_equal(build_analytic(con, duration_study())$data$death_day, rep(5L, 3))
})

test_that("only patients who start the treatment within the grace period are compared", {
  con <- course_con(rbind(io("P1", 1, 3), io("P2", 6, 8), io("P3", 1, 3, drug = "aspirin 81 mg tablet")), n = 3)
  b <- build_analytic(con, duration_study())
  expect_equal(b$data$patient_id, "P1")
  f <- utils::tail(b$flow, 1)
  expect_match(f$step, "Started furosemide")
  expect_match(f$reason, "Didn't start furosemide within")
})

test_that("a duration study is refused in words when it can't work", {
  bad <- function(s) paste(study_validate(s, lib_load())$errors, collapse = " ")
  expect_true(study_validate(duration_study(), lib_load())$ok)
  expect_match(bad(duration_study(short = c(1, 5), long = c(5, NA))), "overlap")
  expect_match(bad(duration_study(short = c(3, 1))), "first number")
  expect_match(bad(duration_study(long = c(40, NA))), "follow-up")
  s <- duration_study(); s$outcome$variable <- "readmit_30d"
  expect_match(bad(s), "death")
  s <- duration_study(); s$strategies$control <- "glucocorticoid_systemic_v1"
  expect_match(bad(s), "one treatment")
  f <- withr::local_tempfile(fileext = ".json")
  s <- duration_study()
  study_write(s, f)
  r <- app_open_study(f)
  expect_true(r$ok)
  expect_equal(r$study$strategies$duration, s$strategies$duration)
  expect_equal(r$study$time_zero$anchor, "treatment_start")
})
