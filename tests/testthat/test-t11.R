# Test case T11 (plan M8 task 16): IV loop diuretic for 3 days or less vs. 5
# days or more after heart failure admission, death by day 30. Synthetic
# patients whose deaths have nothing to do with how long they were treated, so
# the right answer is no difference. Older patients die more often and are
# treated longer, and nobody can be treated after death: the two things that
# mislead a naive comparison.
source_t11 <- function(env = parent.frame()) {
  src <- parse(file.path(pe_repo_root(), "tools", "validate", "t11_duration.R"))
  for (e in src) if (!grepl("^suppressMessages|^if \\(sys.nframe", deparse(e)[1])) eval(e, env)
}
t11_day0 <- as.Date("2022-03-01")
t11_data <- .with_seed(11, {
  n <- 700
  old <- seq_len(n) %% 2 == 0
  want <- ifelse(old, sample(1:9, n, TRUE, c(1, 1, 1, 1, 3, 3, 3, 3, 3)), sample(1:9, n, TRUE, c(3, 3, 3, 3, 1, 1, 1, 1, 1)))
  early <- 1 + stats::rgeom(n, ifelse(old, 0.035, 0.008))
  data.frame(id = seq_len(n), age = ifelse(old, 80, 55), want = want, death = ifelse(early <= 30, early, NA))
})
# `rx`: days a discharge prescription runs (NA: none), one per patient;
# `no_stop`: patients whose hospital order has no stop date
t11_con <- function(d = t11_data, stay = 6, rx = NA, no_stop = integer(0), env = parent.frame()) {
  con <- mem_con(env)
  id <- paste0("P", d$id)
  rows <- lapply(seq_len(nrow(d)), function(i) hf_stay(paste0("E", d$id[i]), id[i], t11_day0))
  setup(con, rows, patients = data.frame(patient_id = id, patient_birth_date = t11_day0 - round(365.25 * d$age) - 40,
    patient_sex = ifelse(d$id %% 3 == 0, "Male", "Female"), patient_ethnicity = "Not Hispanic or Latino",
    patient_death_date = as.Date(t11_day0 + d$death - 1)))
  DBI::dbExecute(con, "update d_admissions set discharge_disposition = 'Home or Self Care'")
  out <- hx(id[1])
  hosp <- out[rep(1, nrow(d)), ]
  hosp$patient_id <- id; hosp$medication_orders_encounter_id <- paste0("E", d$id)
  hosp$medication_order_mode <- "Inpatient"; hosp$medication_orders_encounter_is_inpatient <- TRUE
  hosp$medication_generic_name <- "furosemide injection"; hosp$medication_route <- "Injection"
  hosp$medication_order_start_date <- as.character(t11_day0)
  hosp$medication_order_end_date <- as.character(t11_day0 + d$want - 1)
  hosp$medication_order_end_date[no_stop] <- NA
  home <- hosp[!is.na(rep_len(rx, nrow(d))), ]
  if (nrow(home)) {
    home$medication_order_mode <- "Outpatient"
    home$medication_order_start_date <- as.character(t11_day0 + stay)
    home$medication_order_end_date <- as.character(t11_day0 + stay + stats::na.omit(rep_len(rx, nrow(d))) - 1)
  }
  old <- out[rep(1, nrow(d)), ]; old$patient_id <- id
  all <- rbind(old, hosp, home)
  all$medication_order_ordered_date <- all$medication_order_start_date
  put_orders(con, all)
  con
}

test_that("T11: durations that make no difference are reported as making none", {
  source_t11()
  con <- t11_con()
  r <- pe_run_study(con, t11_study(), reps = 60L)
  expect_true(pe_feasible(r$feasibility))
  expect_equal(r$effect$risks$arm, c("3 days or less", "5 days or more"))
  d <- t11_data[is.na(t11_data$death) | t11_data$death > 0, ]
  got <- pmin(d$want, ifelse(is.na(d$death), Inf, d$death))
  naive <- mean(!is.na(d$death[got >= 5])) - mean(!is.na(d$death[got <= 3]))
  expect_gt(abs(naive), 0.05)                    # the misleading comparison
  expect_lt(abs(r$effect$rd$estimate), 0.05)
  expect_lt(r$effect$rd$lo, 0); expect_gt(r$effect$rd$hi, 0)
  # everyone is in Table 1 once, and the flow ends with the same patients
  expect_equal(r$table1$groups, character(0))
  expect_equal(unname(r$table1$n_by_group[["Overall"]]), nrow(t11_data))
  expect_equal(utils::tail(r$flow$n_units, 1), nrow(t11_data))
  # other gaps, the other diagnosis rule; nothing about hospital days, which
  # only matters when discharge prescriptions were used
  expect_equal(r$sensitivity$analysis[1], "Main")
  expect_true(all(c("Up to 0 days without an order don't end a course", "Up to 2 days without an order don't end a course") %in% r$sensitivity$description))
  expect_false(any(grepl("ospital days only", r$sensitivity$description)))
  expect_false(any(grepl("grace", r$sensitivity$description)))
  cn <- r$effect$censored
  expect_equal(cn$copies, rep(nrow(t11_data), 2))
  expect_equal(cn$copies - cn$departed - cn$unknown, r$effect$arms$n)
})

test_that("T11: discharge prescriptions extend a course, and are given up when most have no usable end", {
  source_t11()
  d <- t11_data; d$want <- 6                       # everyone on treatment to discharge
  d$want[d$id %% 4 != 0] <- t11_data$want[d$id %% 4 != 0]
  # one in four goes home on 5 more days
  con <- t11_con(d, rx = ifelse(d$id %% 4 == 0, 5, NA))
  r <- pe_run_study(con, t11_study(), reps = 10L)
  expect_false(r$fallback)
  expect_true(any(r$sensitivity$description == "Hospital days only"))
  # the same prescriptions, too long to be this course
  con <- t11_con(d, rx = ifelse(d$id %% 4 == 0, 90, NA))
  r <- pe_run_study(con, t11_study(), reps = 10L)
  expect_true(r$fallback)
  expect_equal(r$effect$risks$arm, c("3 days or less in hospital", "5 days or more in hospital"))
  expect_match(r$feasibility$message[r$feasibility$check == "discharge_rx"], "only hospital days are counted")
  expect_null(r$study$strategies$duration$hospital_only) # never saved in the study
})

test_that("T11: a comparison the orders can't support isn't run, and says why", {
  source_t11()
  d <- t11_data[1:300, ]
  r <- pe_run_study(t11_con(d, no_stop = 1:80), t11_study(), reps = 5L)
  f <- r$feasibility[r$feasibility$check == "known_course", ]
  expect_equal(f$status, "hard_fail")
  expect_match(f$message, "furosemide injection")
  expect_null(r$effect$risks)
  expect_match(r$effect$reason, "check failed")
  # a drug behind fewer than 11 of them is not named
  r <- pe_run_study(t11_con(d[1:40, ], no_stop = 1:9), t11_study(), reps = 5L)
  f <- r$feasibility[r$feasibility$check == "known_course", ]
  expect_equal(f$status, "hard_fail")
  expect_no_match(f$message, "furosemide")
  # most go home on it, and those prescriptions can't be used
  d$want <- 6
  r <- pe_run_study(t11_con(d, rx = ifelse(d$id %% 3 > 0, 90, NA)), t11_study(), reps = 5L)
  expect_equal(r$feasibility$status[r$feasibility$check == "home_on_drug"], "hard_fail")
  # nobody in one of the groups
  d$want <- 2
  r <- pe_run_study(t11_con(d), t11_study(), reps = 5L)
  expect_equal(r$feasibility$status[r$feasibility$check == "followed"], "hard_fail")
  # too few deaths
  d <- t11_data[1:300, ]; d$death <- NA; d$death[1:5] <- 8
  r <- pe_run_study(t11_con(d), t11_study(), reps = 5L)
  expect_equal(r$feasibility$status[r$feasibility$check == "events"], "hard_fail")
})
