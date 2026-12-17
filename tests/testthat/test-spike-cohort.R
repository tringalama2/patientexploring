source(file.path(pe_repo_root(), "spike", "cohort.R"), local = TRUE)
source(file.path(pe_repo_root(), "spike", "table1.R"), local = TRUE)

test_that("spike cohort matches planted PE index admissions", {
  con <- pe_test_con()
  m <- pe_test_manifest()
  df <- spike_cohort(con)
  expect_equal(nrow(df), m$n_pe_index_admissions_in_window)
  expect_equal(anyDuplicated(df$patient_id), 0)
  expect_true(all(df$t0 >= as.Date("2020-06-01") & df$t0 <= as.Date("2025-05-01")))
  expect_lte(max(df$age), 90)
  expect_gte(min(df$age), 18)
  expect_s3_class(spike_table1(df), "tbl_summary")
})

test_that("Table 1 adds SMDs when both groups are present", {
  set.seed(1)
  df <- tibble::tibble(
    age = sample(18:90, 200, TRUE), sex = sample(c("Female", "Male"), 200, TRUE),
    race_group = sample(c("White", "Asian", "Other"), 200, TRUE),
    ethnicity = sample(c("Hispanic or Latino", "Not Hispanic or Latino"), 200, TRUE),
    los_days = sample(0:12, 200, TRUE), inhospital_death = runif(200) < 0.1
  )
  tb <- spike_table1(df)
  expect_true(any(grepl("estimate", names(tb$table_body))))
})
