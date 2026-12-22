# Small-cell suppression for exports (plan M3 task 6; dev spec 8).

t1d <- function(n, group = "Yes", level = LETTERS[seq_along(n)], variable = "race") {
  tibble::tibble(variable = variable, label = "Race", level = level, group = group, n = n,
    pct = 100 * n / sum(n), median = NA_real_, q1 = NA_real_, q3 = NA_real_, missing = 0, smd = 0.1)
}

test_that("1 to 10 become <11 with no percentage; 0 and 11 stay", {
  s <- out_suppress(t1d(c(0, 10, 9, 11, 50)))  # two primary cells: no secondary needed
  expect_equal(s$n, c("0", "<11", "<11", "11", "50"))
  expect_true(is.na(s$pct[2]))
  expect_false(is.na(s$pct[1]))
})

test_that("one suppressed cell in a column suppresses the next smallest too", {
  s <- out_suppress(t1d(c(5, 30, 40, 50)))
  expect_equal(s$n, c("<11", "*", "40", "50"))
  expect_true(all(is.na(s$pct[1:2])))
})

test_that("two suppressed cells in a column need no secondary cell", {
  s <- out_suppress(t1d(c(5, 7, 40, 50)))
  expect_equal(s$n, c("<11", "<11", "40", "50"))
})

test_that("a column whose only small cell is 0 is unchanged", {
  s <- out_suppress(t1d(c(0, 30, 40)))
  expect_equal(s$n, c("0", "30", "40"))
})

test_that("a suppressed group cell can't be recovered from the Overall column", {
  d <- rbind(
    t1d(c(15, 100), "Overall", c("A", "B")),
    t1d(c(3, 40), "No", c("A", "B")),
    t1d(c(12, 60), "Yes", c("A", "B"))
  )
  s <- out_suppress(d)
  a <- s[s$level == "A", ]
  expect_equal(a$n[a$group == "No"], "<11")
  expect_equal(a$n[a$group == "Yes"], "*") # row secondary
  expect_equal(a$n[a$group == "Overall"], "15")
})

test_that("medians of a group with fewer than 11 patients are hidden", {
  d <- tibble::tibble(variable = "age", label = "Age", level = "", group = c("Yes", "No"), n = c(8, 200),
    pct = NA_real_, median = c(70, 60), q1 = c(65, 50), q3 = c(75, 70), missing = c(0, 3), smd = 0.2)
  s <- out_suppress(d)
  expect_true(is.na(s$median[1]))
  expect_equal(s$median[2], 60)
  expect_equal(s$missing[2], "<11")
})

test_that("flow steps that exclude 1 to 10 are merged with the next box", {
  f <- tibble::tibble(step_order = 1:4, step = c("a", "b", "c", "d"),
    n_units = c(500, 495, 300, 300), n_patients = c(400, 396, 250, 250))
  s <- out_suppress_flow(f)
  expect_equal(s$n_units, c(500, 300, 300))
  expect_equal(s$step, c("a", "b; c", "d"))
  expect_false(any(diff(-s$n_units) %in% 1:10))
})

test_that("merged flow steps keep both exclusion reasons", {
  f <- tibble::tibble(step_order = 1:3, step = c("a", "b", "c"),
    n_units = c(500, 495, 300), n_patients = c(400, 396, 250), reason = c("", "Too young", "Excluded code"))
  s <- out_suppress_flow(f)
  expect_equal(s$reason, c("", "Too young\nExcluded code"))
})

test_that("flow groups hide 1 to 10, and a second group when one alone would be revealed by subtraction", {
  g <- tibble::tibble(group = c("A", "B", "C"), n = c(5, 40, 300))
  s <- out_suppress_groups(g, 345)
  expect_equal(s$hidden, c("small", "secondary", ""))
  expect_true(all(is.na(s$n[1:2])))
  t <- out_flow_table(
    tibble::tibble(step_order = 1:2, step = c("a", "b"), n_units = c(500, 345), n_patients = c(400, 300), reason = c("", "Old")),
    groups = g)
  expect_equal(t$Admissions[t$Step == "B (analysed)"], PE_SECONDARY_MARK)
  expect_equal(t$Admissions[t$Step == "A (analysed)"], "<11")
  expect_equal(t[["Reason excluded at this step"]][2], "Old")
  two <- out_suppress_groups(tibble::tibble(group = c("A", "B"), n = c(4, 7)), NA)
  expect_true(all(two$hidden == "small"))
  ok <- out_suppress_groups(tibble::tibble(group = c("A", "B"), n = c(40, 70)), 110)
  expect_equal(ok$n, c(40, 70))
})
