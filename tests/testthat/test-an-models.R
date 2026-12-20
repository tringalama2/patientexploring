# Regression models (plan M3 task 4; design spec 7.3).

mk <- function(n_by_cell, extra = list()) {
  # n_by_cell: counts for (exposed, outcome) = (F,F), (F,T), (T,F), (T,T)
  cells <- expand.grid(elix_hf = c(FALSE, TRUE), death = c(FALSE, TRUE))[c(1, 3, 2, 4), ]
  rows <- cells[rep(seq_len(4), n_by_cell), ]
  n <- nrow(rows)
  tibble::tibble(unit_id = sprintf("E%d", seq_len(n)), patient_id = sprintf("P%d", seq_len(n)),
    t0 = as.Date("2022-01-01"), elix_hf = rows$elix_hf, inhospital_death = rows$death,
    sex = rep(c("Female", "Male"), length.out = n), !!!extra)
}
st <- function(outcome = "inhospital_death", exposure = "elix_hf", cov = list(), unit = "index_admission") {
  s <- t1_study(outcome)
  s$exposure$variable <- exposure
  s$covariates <- cov
  s$unit <- unit
  s
}

test_that("a 2x2 table gives the textbook odds ratio", {
  df <- mk(c(40, 10, 20, 30)) # a=30 (T,T) b=20 (T,F) c=10 (F,T) d=40 (F,F)
  m <- an_logistic(df, st(), lib_load())
  expect_equal(m$table$estimate_unadj, (30 * 40) / (20 * 10), tolerance = 1e-8)
  expect_equal(m$table$label, "Yes vs No")
  expect_equal(m$n_used, 100)
  expect_equal(m$se_type, "model")
})

test_that("covariates enter the adjusted model; missing outcomes are dropped and counted", {
  df <- mk(c(40, 10, 20, 30))
  df$inhospital_death[1:3] <- NA
  m <- an_logistic(df, st(cov = list("sex")), lib_load())
  expect_equal(m$n_dropped, 3)
  expect_true(is.finite(m$table$estimate_adj))
  expect_equal(m$covariates, "sex")
})

test_that("doubling LOS in the exposed gives a ratio of geometric means of 2; LOS 0 is left out", {
  set.seed(1)
  base <- exp(rnorm(200, 1, 0.5))
  df <- tibble::tibble(unit_id = sprintf("E%d", 1:400), patient_id = sprintf("P%d", 1:400),
    t0 = as.Date("2022-01-01"), elix_hf = rep(c(FALSE, TRUE), each = 200), los = c(base, 2 * base))
  df$los[1:2] <- c(0, NA)
  m <- an_los(df, st("los"), lib_load())
  expect_equal(m$n_los_excluded, 2)
  keep <- df[!is.na(df$los) & df$los > 0, ]
  want <- exp(mean(log(keep$los[keep$elix_hf])) - mean(log(keep$los[!keep$elix_hf])))
  expect_equal(m$table$estimate_unadj, want, tolerance = 1e-8)
  expect_gt(m$table$estimate_unadj, 1.9)
})

test_that("admission year gives one OR per year and a p-for-trend", {
  set.seed(2)
  yr <- rep(2021:2024, each = 150)
  p <- plogis(-2 + 0.5 * (yr - 2021))
  df <- tibble::tibble(unit_id = sprintf("E%d", seq_along(yr)), patient_id = sprintf("P%d", seq_along(yr)),
    t0 = as.Date("2022-01-01"), admission_year = yr, inhospital_death = runif(length(yr)) < p)
  m <- an_logistic(df, st(exposure = "admission_year"), lib_load())
  expect_equal(m$table$label, c("2022 vs 2021", "2023 vs 2021", "2024 vs 2021"))
  expect_lt(m$p_trend, 0.05)
})

test_that("all admissions per patient use cluster-robust SEs", {
  df <- mk(c(40, 10, 20, 30))
  df2 <- df
  df2$unit_id <- paste0(df2$unit_id, "b")
  both <- rbind(df, df2) # every patient twice, identical rows
  m_naive <- an_logistic(both, st(), lib_load())
  m_cl <- an_logistic(both, st(unit = "all_admissions"), lib_load())
  expect_equal(m_cl$se_type, "cluster (patient)")
  w_naive <- m_naive$table$conf_high_unadj - m_naive$table$conf_low_unadj
  w_cl <- m_cl$table$conf_high_unadj - m_cl$table$conf_low_unadj
  expect_gt(w_cl, w_naive * 1.3)
})

test_that("an outcome with no events returns no model and a reason, not an error", {
  df <- mk(c(50, 0, 50, 0))
  m <- an_logistic(df, st(), lib_load())
  expect_null(m$table)
  expect_match(m$reason, "No patients had")
})

test_that("a continuous exposure is reported per its library unit (age per 10 years)", {
  set.seed(3)
  age <- round(runif(500, 30, 90))
  df <- tibble::tibble(unit_id = sprintf("E%d", 1:500), patient_id = sprintf("P%d", 1:500),
    t0 = as.Date("2022-01-01"), age = age, inhospital_death = runif(500) < plogis(-5 + 0.05 * age))
  m <- an_logistic(df, st(exposure = "age"), lib_load())
  expect_equal(m$table$label, "per 10 years")
  fit <- glm(inhospital_death ~ I(age / 10), family = binomial, data = df)
  expect_equal(m$table$estimate_unadj, unname(exp(coef(fit)[2])), tolerance = 1e-8)
})
