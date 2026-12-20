# Word export and bundle (plan M3 task 8; dev spec 8 and 9).

.bundle_results <- function() {
  if (is.null(.synth_cache$results)) .synth_cache$results <- pe_run_study(pe_test_con(), t1_study(), lib_load())
  .synth_cache$results
}

test_that("the bundle holds every file and no synthetic patient id anywhere", {
  r <- .bundle_results()
  dir <- withr::local_tempdir()
  paths <- out_bundle(r, dir)
  expect_setequal(basename(paths), c("table1.csv", "regression.csv", "flow.csv", "sensitivity.csv",
    "feasibility.csv", "results.docx", "study.json", "study.sql", "versions.json"))
  con <- pe_test_con()
  ids <- DBI::dbGetQuery(con, "select distinct patient_id from std_patients")$patient_id
  unz <- file.path(dir, "docx")
  utils::unzip(file.path(dir, "results.docx"), exdir = unz)
  files <- c(setdiff(list.files(dir, full.names = TRUE), c(file.path(dir, "results.docx"), unz)),
    list.files(unz, pattern = "\\.xml$", recursive = TRUE, full.names = TRUE))
  txt <- paste(unlist(lapply(files, readLines, warn = FALSE)), collapse = "\n")
  hits <- ids[vapply(ids, function(i) grepl(paste0("\\b", i, "\\b"), txt), TRUE)]
  expect_equal(hits, character(0))
})

test_that("a table with patient-level columns is refused", {
  expect_error(.bundle_check(data.frame(patient_id = "P1"), "x"), "patient-level")
  expect_error(.bundle_check(data.frame(d = as.Date("2022-01-01")), "x"), "patient-level")
})

test_that("versions.json lists every code set with its DRAFT status", {
  r <- .bundle_results()
  r$codesets$draft[r$codesets$id == "pe_i26_v1"] <- TRUE
  dir <- withr::local_tempdir()
  out_bundle(r, dir)
  v <- jsonlite::read_json(file.path(dir, "versions.json"))
  ids <- vapply(v$codesets, `[[`, "", "id")
  expect_true("pe_i26_v1" %in% ids)
  expect_true(vapply(v$codesets, `[[`, TRUE, "draft")[ids == "pe_i26_v1"])
})

test_that("the docx opens, shows <11 when cells are suppressed, and warns when exact", {
  r <- .bundle_results()
  dir <- withr::local_tempdir()
  out_word(r, file.path(dir, "a.docx"))
  txt <- paste(officer::docx_summary(officer::read_docx(file.path(dir, "a.docx")))$text, collapse = "\n")
  expect_match(txt, "Table 1")
  if (any(grepl("<11", unlist(out_table1(r$table1))))) expect_match(txt, "<11", fixed = TRUE)
  expect_false(grepl(PE_EXACT_WARNING, txt, fixed = TRUE))
  out_word(r, file.path(dir, "b.docx"), exact_counts = TRUE)
  txt2 <- paste(officer::docx_summary(officer::read_docx(file.path(dir, "b.docx")))$text, collapse = "\n")
  expect_match(txt2, PE_EXACT_WARNING, fixed = TRUE)
})

test_that("out_table1 turns a pe_table1 into one row per characteristic and level", {
  t <- out_table1(.bundle_results()$table1)
  expect_equal(names(t)[1], "Characteristic")
  expect_true("SMD" %in% names(t))
  expect_true(any(grepl("^    ", t$Characteristic)))
})
