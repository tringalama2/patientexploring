# Test case T9a (plan M8 task 7): the iron study (T6) with both treatments
# built by the investigator instead of the shipped sets. Same orders, so the
# groups must be the same.

t9a_study <- function() {
  s <- t6_study()
  s <- study_add_custom_medset(s, "My IV iron", data.frame(
    field = c("pharm_class", "route"), value = c("Iron Preparations", "Intravenous")))
  s$strategies$treat <- attr(s, "new_id")
  s <- study_add_custom_medset(s, "My oral iron", data.frame(
    field = c("drug", "drug", "route"), value = c("ferrous sulfate", "ferrous gluconate", "oral")))
  s$strategies$control <- attr(s, "new_id")
  attr(s, "new_id") <- NULL
  s
}

test_that("T9a: treatments built from classes and drugs give the shipped sets' groups", {
  con <- pe_t6_con()
  a <- build_analytic(con, t6_study(), lib_load())
  b <- build_analytic(con, t9a_study(), lib_load())
  expect_gt(nrow(b$data), 100)
  expect_identical(b$data, a$data)
  expect_identical(b$flow$n_units, a$flow$n_units)
  expect_null(b$checks)
})

test_that("T9a: the methods name the built treatments, say they aren't signed off, and list the rules", {
  m <- out_methods(t9a_study(), lib_load())
  expect_match(m, "custom \u201cMy IV iron\u201d and custom \u201cMy oral iron\u201d code sets", fixed = TRUE)
  expect_match(m, "not signed off by the PatientExploring Build Team: class \u201ciron preparations\u201d (route: intravenous)", fixed = TRUE)
  expect_match(m, "ferrous sulfate and ferrous gluconate (route: oral)", fixed = TRUE)
})

test_that("two treatments with the same drugs are refused, and shared drugs are named", {
  con <- pe_t6_con()
  s <- t9a_study()
  s$custom_codesets[[2]]$rows <- s$custom_codesets[[1]]$rows
  b <- build_analytic(con, s, lib_load())
  expect_equal(b$checks$check[1], "same_drugs")
  expect_equal(b$checks$status[1], "hard_fail")
  s <- study_add_custom_medset(t6_study(), "All iron", data.frame(field = "pharm_class", value = "Iron Preparations"))
  s$strategies$treat <- attr(s, "new_id")
  b <- build_analytic(con, s, lib_load())
  expect_equal(b$checks$status[1], "soft_fail")
  expect_match(b$checks$message[1], "Both treatments include ferrous")
})

test_that("a covariate can't contain a treatment drug", {
  s <- t9a_study()
  s <- study_add_custom_medset(s, "Iron of any kind", data.frame(field = "pharm_class", value = "Iron Preparations"))
  s <- study_add_custom_variable(s, list(title = "Prior iron", what = "med", when = "baseline", set = attr(s, "new_id")))
  s$covariates <- c(s$covariates, list(attr(s, "new_id")))
  b <- build_analytic(pe_t6_con(), s, lib_load())
  expect_true(any(b$checks$status == "hard_fail" & grepl("Prior iron includes", b$checks$message)))
})

test_that("when the download doesn't cover the washout, the study warns and adds an analysis without those patients", {
  con <- pe_t6_con()
  # the database file is shared by the T6 tests, so the change is undone
  DBI::dbBegin(con)
  withr::defer(DBI::dbRollback(con))
  DBI::dbExecute(con, "delete from std_medication_orders where medication_order_start_date < date '2024-09-01'")
  r <- pe_run_study(con, t6_study(), lib_load())
  expect_true(any(r$feasibility$check == "washout_history"))
  expect_match(r$sensitivity$description, "medication history covering the 90-day washout", all = FALSE)
  expect_match(r$methods, "new use could not be confirmed")
})

test_that("T9a: results carry a supplement table of the built definitions, on screen and in the export", {
  r <- pe_run_study(pe_t6_con(), t9a_study(), lib_load())
  expect_equal(r$definitions$use, c("Treatment", "Comparison treatment"))
  expect_match(r$definitions$drugs[1], "iron sucrose")
  expect_equal(r$effect$rd, t6_results()$effect$rd)
  it <- out_result_items(r, lib_load())
  expect_equal(it[[length(it)]]$label, "eTable 3")
  dir <- withr::local_tempdir()
  out_bundle(r, dir)
  d <- utils::read.csv(file.path(dir, "definitions.csv"))
  expect_equal(d$Definition, c("My IV iron", "My oral iron"))
  expect_false("definitions" %in% vapply(out_result_items(t6_results(), lib_load()), `[[`, "", "key"))
})

test_that("small patient counts are hidden in the exported definitions table", {
  d <- tibble::tibble(name = "x", use = "Covariate", definition = "y", drugs = "", patients = 4)
  expect_equal(out_definitions(d)[["Patients with a matching order"]], "<11")
  expect_equal(out_definitions(d, exact_counts = TRUE)[["Patients with a matching order"]], "4")
})

test_that("the T9a real-data check prints counts only, and finds no difference on synthetic data", {
  e <- new.env(parent = asNamespace("patientexploring"))
  src <- parse(file.path(pe_repo_root(), "tools", "validate", "t9_built_iron.R"))
  for (x in src) if (is.call(x) && identical(x[[1]], as.name("<-"))) eval(x, e)
  r <- e$t9_compare(pe_t6_con())
  expect_equal(r$table$Shipped[1:2], r$table$Built[1:2])
  expect_equal(r$table$Differ[3:4], c("0", "0"))
})

test_that("a shared drug ordered for few patients is never named (its order name can be free text)", {
  con <- pe_t6_con()
  DBI::dbBegin(con)
  withr::defer(DBI::dbRollback(con))
  DBI::dbExecute(con, "update std_medication_orders set medication_generic_name = null, medication_name = 'IRON PER DR SMITH FOR JANE ROE'
    where medication_order_id = (select min(medication_order_id) from std_medication_orders where medication_pharmaceutical_class = 'Iron Preparations' and medication_route = 'Oral')")
  s <- study_add_custom_medset(t9a_study(), "All iron", data.frame(field = "pharm_class", value = "Iron Preparations"))
  s$strategies$treat <- attr(s, "new_id")
  s$custom_codesets[[2]]$rows[[1]] <- list(field = "drug", value = "IRON PER", match = "prefix", include = TRUE)
  m <- build_analytic(con, s, lib_load())$checks$message[1]
  expect_match(m, "drugs ordered for fewer than 11 patients")
  expect_no_match(m, "jane|smith", ignore.case = TRUE)
})
