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

test_that("the few patients left out of the analysis can't be found by comparing outputs (M8 part 2 review, finding 4)", {
  con <- mem_con()
  day0 <- as.Date("2022-01-10")
  n <- 200L
  setup(con, lapply(seq_len(n), function(i) pe_adm(paste0("E", i), paste0("P", i), "2022-01-10", encounterdischargedate = day0 + 10)),
    patients = data.frame(patient_id = paste0("P", seq_len(n)), patient_birth_date = as.Date("1950-01-01") - 30 * seq_len(n),
      patient_sex = rep(c("Female", "Male"), n / 2), patient_ethnicity = "Not Hispanic or Latino"))
  got <- seq_len(n)[-(1:6)]
  DBI::dbWriteTable(con, "std_lab", data.frame(patient_id = paste0("P", got), lab_collection_date = day0 + 2, lab_collection_time = "08:00",
    lab_common_name = "Ferritin", lab_name = "Ferritin", lab_unit = "ng/mL", lab_value = ifelse(got %% 5 < 2, "900", "10"), loinc_code = "2276-4"))
  s <- t1_study(); s$covariates <- list("age"); s$describe <- list(); s$exposure$variable <- "sex"
  s <- study_with_definition(s, list(role = "outcome", title = "High ferritin", what = "lab", when = "stay_after", from_day = 1L,
    rows = data.frame(field = c("loinc", "unit"), value = c("2276-4", "ng/mL"), label = c("Ferritin", "")),
    rule = list(type = "cutoff", op = "above", value = 100, stat = "highest")))
  attr(s, "new_id") <- NULL
  r <- pe_run_study(con, s)
  expect_equal(r$sensitivity$n[1], 194)
  dir <- withr::local_tempdir()
  out_bundle(r, dir)
  csv <- function(f) utils::read.csv(file.path(dir, paste0(f, ".csv")), colClasses = "character", check.names = FALSE)
  expect_equal(csv("table1")$Overall[1], "200")
  shown <- unlist(c(csv("table1"), csv("flow"), csv("sensitivity")), use.names = FALSE)
  expect_false("194" %in% shown)
  expect_equal(csv("sensitivity")$Admissions[1], PE_SECONDARY_MARK)
  # by group too: 100 and 100 in Table 1, 97 and 97 analysed
  expect_false("97" %in% shown)
  # the outcome row's percentage would give the denominator away
  expect_false(any(grepl("%", csv("table1")[grepl("High ferritin", csv("table1")$Characteristic), "Overall"])))
  x <- utils::tail(csv("flow")$Admissions[!grepl("analysed)$", csv("flow")$Step) | grepl("Outcome recorded", csv("flow")$Step)], 1)
  expect_equal(x, "200")
  # exact counts stay on request, with their warning
  ex <- withr::local_tempdir()
  out_bundle(r, ex, exact_counts = TRUE)
  expect_true(any(grepl("194", readLines(file.path(ex, "sensitivity.csv")))))
})

test_that("the box Table 1 describes keeps its count when a neighbour is too close to it", {
  f <- tibble::tibble(step_order = 1:4, step = letters[1:4], n_units = c(500, 210, 205, 100), n_patients = c(500, 210, 205, 100), reason = c("", "r2", "r3", "r4"))
  s <- out_suppress_flow(f, full = 205)
  expect_equal(s$n_units, c(500, 205, 100))
  expect_equal(s$reason[2], "r2\nr3")
  last <- out_suppress_flow(f[1:3, ], full = 210)
  expect_equal(last$n_units, c(500, 210))
  g <- out_suppress_groups(tibble::tibble(group = c("Sex: Female", "Sex: Male"), n = c(95, 60)), 155, full = c(Overall = 180, Female = 100, Male = 80))
  expect_equal(g$hidden, c("secondary", "secondary"))
})
