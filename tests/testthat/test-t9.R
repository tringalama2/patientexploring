# Test case T9 (plan M8 task 7): treatments the investigator builds. A built
# treatment gives the same groups as a signed-off set with the same drugs, and
# two built treatments can be compared.

test_that("T9: a treatment built from a class and routes gives the signed-off set's groups", {
  con <- pe_t5_con()
  s <- t5_study()
  a <- build_analytic(con, s, lib_load())
  s <- study_add_custom_medset(s, "My steroids", data.frame(field = c("pharm_class", rep("route", 6)),
    value = c("Glucocorticoids", "Oral", "Intravenous", "IV", "Intramuscular", "Per NG tube", "Injection")))
  s$strategies$treat <- attr(s, "new_id")
  b <- build_analytic(con, s, lib_load())
  expect_gt(sum(a$data$treated), 100)
  expect_identical(b$data, a$data)
  expect_identical(b$flow$n_units, a$flow$n_units)
  expect_null(b$checks)
})

test_that("T9: a treatment built from drug names gives the same groups as one built from their class", {
  con <- pe_hf_con()
  s <- comparator_study()
  a <- build_analytic(con, s, lib_load())
  s <- study_add_custom_medset(s, "IV iron by name", data.frame(field = c("drug", "drug", "route"),
    value = c("iron sucrose", "ferric carboxymaltose", "intravenous")))
  s$strategies$treat <- attr(s, "new_id")
  expect_identical(build_analytic(con, s, lib_load())$data, a$data)
})

test_that("T9: the methods name the built treatments, say they aren't signed off, and list the rules", {
  m <- out_methods(comparator_study(), lib_load())
  expect_match(m, "custom \u201cIV iron\u201d and custom \u201cOral iron\u201d code sets", fixed = TRUE)
  expect_match(m, "not signed off by the PatientExploring Build Team: class \u201ciron preparations\u201d (route: intravenous)", fixed = TRUE)
  expect_match(m, "ferrous sulfate and ferrous gluconate (route: oral)", fixed = TRUE)
})

test_that("two treatments with the same drugs are refused, and shared drugs are named", {
  con <- pe_hf_con()
  s <- comparator_study()
  s$custom_codesets[[3]]$rows <- s$custom_codesets[[2]]$rows
  b <- build_analytic(con, s, lib_load())
  expect_equal(b$checks$check[1], "same_drugs")
  expect_equal(b$checks$status[1], "hard_fail")
  s <- study_add_custom_medset(comparator_study(), "All iron", data.frame(field = "pharm_class", value = "Iron Preparations"))
  s$strategies$treat <- attr(s, "new_id")
  b <- build_analytic(con, s, lib_load())
  expect_equal(b$checks$status[1], "soft_fail")
  expect_match(b$checks$message[1], "Both treatments include ferrous")
})

test_that("a covariate can't contain a treatment drug", {
  s <- comparator_study()
  s <- study_add_custom_medset(s, "Iron of any kind", data.frame(field = "pharm_class", value = "Iron Preparations"))
  s <- study_add_custom_variable(s, list(title = "Prior iron", what = "med", when = "baseline", set = attr(s, "new_id")))
  s$covariates <- c(s$covariates, list(attr(s, "new_id")))
  b <- build_analytic(pe_hf_con(), s, lib_load())
  expect_true(any(b$checks$status == "hard_fail" & grepl("Prior iron includes", b$checks$message)))
})

test_that("when the download doesn't cover the washout, the study warns and adds an analysis without those patients", {
  con <- pe_hf_con()
  # the database file is shared by several tests, so the change is undone
  DBI::dbBegin(con)
  withr::defer(DBI::dbRollback(con))
  DBI::dbExecute(con, "delete from std_medication_orders where medication_order_start_date < date '2024-09-01'")
  r <- pe_run_study(con, comparator_study(), lib_load())
  expect_true(any(r$feasibility$check == "washout_history"))
  expect_match(r$sensitivity$description, "medication history covering the 90-day washout", all = FALSE)
  expect_match(r$methods, "new use could not be confirmed")
})

test_that("T9: results carry a supplement table of the built definitions, on screen and in the export", {
  r <- comparator_results()
  expect_equal(r$definitions$use, c("Qualifying diagnosis", "Treatment", "Comparison treatment"))
  expect_match(r$definitions$drugs[2], "iron sucrose")
  it <- out_result_items(r, lib_load())
  expect_equal(it[[length(it)]]$label, "eTable 3")
  dir <- withr::local_tempdir()
  out_bundle(r, dir)
  d <- utils::read.csv(file.path(dir, "definitions.csv"))
  expect_equal(d$Definition, c("Heart failure", "IV iron", "Oral iron"))
  expect_false("definitions" %in% vapply(out_result_items(t5_results(), lib_load()), `[[`, "", "key"))
})

test_that("small patient counts are hidden in the exported definitions table", {
  d <- tibble::tibble(name = "x", use = "Covariate", definition = "y", drugs = "", patients = 4)
  expect_equal(out_definitions(d)[["Patients with a matching order"]], "<11")
  expect_equal(out_definitions(d, exact_counts = TRUE)[["Patients with a matching order"]], "4")
})

test_that("the T9 real-data check prints counts only, and finds no difference on synthetic data", {
  e <- new.env(parent = asNamespace("patientexploring"))
  src <- parse(file.path(pe_repo_root(), "tools", "validate", "t9_built_treatment.R"))
  for (x in src) if (is.call(x) && identical(x[[1]], as.name("<-"))) eval(x, e)
  r <- e$t9_compare(pe_t5_con(), "cap_v1")
  expect_equal(r$table$Signed_off[1:2], r$table$Built[1:2])
  expect_equal(r$table$Differ[3:4], c("0", "0"))
  expect_gt(length(r$drugs), 0)
  # a few patients who differ aren't given away by the two versions' sizes
  t <- e$.t9_table(data.frame(unit_id = 1:200, treated = rep(c(TRUE, FALSE), c(120, 80))), data.frame(unit_id = 1:200, treated = rep(c(TRUE, FALSE), c(117, 83))))
  expect_equal(t$Differ[4], "<11")
  expect_equal(t$Signed_off[1:2], c("120", "80")); expect_equal(t$Built[1:2], c("hidden", "hidden"))
})

test_that("one command runs every M8 check, and one failing part doesn't stop the rest or show its error", {
  withr::local_dir(pe_repo_root())
  e <- new.env(parent = asNamespace("patientexploring"))
  e$source <- function(file, ...) for (x in parse(file)) {
    if (!grepl("^suppressMessages|^if \\(sys.nframe", deparse(x)[1])) eval(x, e)
  }
  e$source("tools/validate/m8_checks.R")
  out <- capture.output(ok <- e$m8_run(pe_hf_con()))
  expect_true(all(ok))
  for (h in c("## nis_hcm", "T9. A built", "T10. Labs", "T11. IV loop")) expect_true(any(grepl(h, out, fixed = TRUE)), label = h)
  e$nis_print <- e$t10_print <- e$t11_print <- function(con) NULL
  e$t9_print <- function(con) stop("Could not convert string 'JANE ROE'")
  out <- capture.output(ok <- e$m8_run(pe_hf_con()))
  expect_equal(names(ok)[!ok], "T9")
  expect_true(any(grepl("T9 could not run", out)))
  expect_false(any(grepl("JANE", out)))
})

test_that("a shared drug ordered for few patients is never named (its order name can be free text)", {
  con <- pe_hf_con()
  DBI::dbBegin(con)
  withr::defer(DBI::dbRollback(con))
  DBI::dbExecute(con, "update std_medication_orders set medication_generic_name = null, medication_name = 'IRON PER DR SMITH FOR JANE ROE'
    where medication_order_id = (select min(medication_order_id) from std_medication_orders where medication_pharmaceutical_class = 'Iron Preparations' and medication_route = 'Oral')")
  s <- study_add_custom_medset(comparator_study(), "All iron", data.frame(field = "pharm_class", value = "Iron Preparations"))
  s$strategies$treat <- attr(s, "new_id")
  s$custom_codesets[[3]]$rows[[1]] <- list(field = "drug", value = "IRON PER", match = "prefix", include = TRUE)
  m <- build_analytic(con, s, lib_load())$checks$message[1]
  expect_match(m, "drugs ordered for fewer than 11 patients")
  expect_no_match(m, "jane|smith", ignore.case = TRUE)
})
