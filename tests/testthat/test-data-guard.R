test_that("data files outside allowed dirs are rejected", {
  bad <- c("data.csv", "R/x.duckdb", "out/table1.docx", "inst/x.parquet")
  ok <- c(
    "inst/codesets/sepsis_v1.csv", "inst/dictionary/pedb_v1_columns.csv",
    "tests/synthetic/tiny/patients.csv", "R/const.R"
  )
  expect_setequal(check_data_guard(c(bad, ok)), bad)
})

test_that("files over 5 MB are rejected anywhere", {
  f <- withr::local_tempfile(fileext = ".R")
  writeBin(raw(5 * 1024^2 + 1), f)
  expect_equal(check_data_guard(f), f)
})

test_that("Windows-style paths are checked too", {
  expect_equal(check_data_guard("out\\table1.xlsx"), "out\\table1.xlsx")
  expect_length(check_data_guard("tests\\synthetic\\tiny\\lab.csv"), 0)
})

test_that("every tracked file passes the guard", {
  root <- pe_repo_root()
  skip_if_not(dir.exists(file.path(root, ".git")), "not a git checkout")
  files <- withr::with_dir(root, system2("git", "ls-files", stdout = TRUE))
  bad <- withr::with_dir(root, check_data_guard(files))
  expect_length(bad, 0)
})
