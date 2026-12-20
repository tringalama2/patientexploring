# Table 1 (plan M3 task 3; design spec 7.2).

t1_df <- function() {
  tibble::tibble(
    unit_id = sprintf("E%d", 1:6), patient_id = sprintf("P%d", 1:6), t0 = as.Date("2022-01-01") + 0:5,
    elix_hf = c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE),
    sex = c("Female", "Male", "Female", NA, "Male", "Male"),
    age = c(70, 60, 80, 50, 40, 65),
    inhospital_death = c(TRUE, FALSE, FALSE, FALSE, TRUE, NA)
  )
}
t1_study_hf <- function(cov = list("sex", "age")) {
  s <- t1_study()
  s$exposure$variable <- "elix_hf"
  s$covariates <- cov
  s
}

test_that("counts, percentages and medians are exact by exposure group", {
  t <- an_table1(t1_df(), t1_study_hf(), lib_load())
  d <- t$data
  # reference group = No (FALSE) for a binary exposure
  expect_equal(t$groups, c("No", "Yes"))
  f <- d[d$variable == "sex" & d$level == "Female", ]
  expect_equal(f$n[f$group == "Yes"], 2)
  expect_equal(f$pct[f$group == "Yes"], 100)
  expect_equal(f$n[f$group == "No"], 0)
  u <- d[d$variable == "sex" & d$level == "Unknown", ]
  expect_equal(u$n[u$group == "No"], 1)
  a <- d[d$variable == "age" & d$group == "Yes", ]
  expect_equal(c(a$median, a$q1, a$q3), c(75, 72.5, 77.5))
  ov <- d[d$variable == "sex" & d$level == "Male" & d$group == "Overall", ]
  expect_equal(ov$n, 3)
})

test_that("a binary exposure gets one SMD per variable that matches smd::smd", {
  df <- t1_df()
  t <- an_table1(df, t1_study_hf(), lib_load())
  ref <- abs(smd::smd(df$age, factor(df$elix_hf, c(FALSE, TRUE)))$estimate)
  expect_equal(unique(t$data$smd[t$data$variable == "age"]), ref, tolerance = 1e-8)
  expect_equal(t$smd_max, max(t$data$smd, na.rm = TRUE))
})

test_that("a three-level exposure reports the largest SMD against the reference", {
  df <- t1_df()
  df$race <- c("White", "White", "White", "Black", "Asian", "Black")
  s <- t1_study_hf(list("age"))
  s$exposure$variable <- "race"
  t <- an_table1(df, s, lib_load())
  expect_equal(t$groups[1], "White") # largest group is the reference
  g <- factor(df$race, c("White", "Black", "Asian"))
  want <- max(abs(smd::smd(df$age, g, gref = 1)$estimate))
  expect_equal(unique(t$data$smd[t$data$variable == "age"]), want, tolerance = 1e-8)
})

test_that("admission year is ordered and a continuous exposure gives an overall-only table", {
  df <- t1_df()
  df$admission_year <- c(2023L, 2021L, 2022L, 2021L, 2023L, 2022L)
  s <- t1_study_hf(list("sex")); s$exposure$variable <- "admission_year"
  expect_equal(an_table1(df, s, lib_load())$groups, c("2021", "2022", "2023"))
  s$exposure$variable <- "age"
  t <- an_table1(df, s, lib_load())
  expect_equal(t$groups, character(0))
  expect_equal(unique(t$data$group), "Overall")
  expect_true(all(is.na(t$data$smd)))
})

test_that("the outcome is summarized last, and data has no ID or date columns", {
  t <- an_table1(t1_df(), t1_study_hf(), lib_load())
  expect_equal(tail(unique(t$data$variable), 1), "inhospital_death")
  expect_false(any(c("patient_id", "unit_id", "encounter_id", "t0") %in% names(t$data)))
  expect_false(any(vapply(t$data, inherits, TRUE, "Date")))
  expect_s3_class(t$gt, "gtsummary")
})

test_that("the gtsummary table carries an SMD column", {
  t <- an_table1(t1_df(), t1_study_hf(), lib_load())
  b <- t$gt$table_body
  expect_true("smd" %in% names(b))
  expect_equal(b$smd[b$variable == "age" & b$row_type == "label"],
    sprintf("%.2f", unique(t$data$smd[t$data$variable == "age"])))
})
