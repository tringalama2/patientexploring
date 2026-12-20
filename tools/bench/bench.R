# Spike Task 7: time the acceptance steps on a real laptop, on SYNTHETIC data.
#
# Usage (from the repo root):
#   Rscript tools/synth/generate.R --size full --out ~/pe-synth/full   # once, ~4 GB
#   Rscript tools/bench/bench.R ~/pe-synth/full
#
# Steps and targets (design section 10):
#   first_load  build pedb.duckdb from scratch        < 600 s
#   reopen      open again with nothing changed        < 30 s
#   table1_50k  cohort + Table 1 for 50,000 patients   < 30 s
#
# Prints the timings and appends one row per step to the results table in
# docs/spike-results.md (aggregate timings and machine info only).

bench_machine <- function() {
  si <- Sys.info()
  sprintf("%s %s, %d cores, R %s", si[["sysname"]], si[["machine"]],
    parallel::detectCores(), getRversion())
}

# A 50,000-patient cohort for the Table 1 timing: first inpatient admission in
# the enrollment window per patient (any diagnosis), adults, first 50,000 by
# patient_id. Runs through the v1 study engine with an "any code" set.
bench_cohort_50k <- function(con, n = 50000L) {
  any_dx <- list(any_dx = data.frame(code = "", match = "prefix"))
  df <- spike_cohort(con, spike_study("any_dx"), codesets = any_dx)
  utils::head(df, n)
}

bench_run <- function(data_dir) {
  p <- pe_paths(data_dir)
  pe_close(p$db)
  unlink(p$app_dir, recursive = TRUE)
  csv_mb <- sum(file.size(list.files(data_dir, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE))) / 1024^2

  t <- system.time(con <- pe_build_db(data_dir))[["elapsed"]]
  pe_close(p$db)
  t_re <- system.time(con <- pe_build_db(data_dir))[["elapsed"]]
  t_t1 <- system.time({
    df <- bench_cohort_50k(con)
    tb <- spike_table1(df)
  })[["elapsed"]]
  n_t1 <- nrow(df)
  db_mb <- file.size(p$db) / 1024^2
  pe_close(p$db)

  tibble::tibble(
    step = c("first_load", "reopen", "table1_50k"),
    seconds = round(c(t, t_re, t_t1), 1),
    target_seconds = c(600, 30, 30),
    pass = seconds < target_seconds,
    note = c(
      sprintf("CSV %.0f MB -> pedb.duckdb %.0f MB", csv_mb, db_mb), "",
      sprintf("%d patients", n_t1)
    )
  )
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1L) {
    cat("Usage: Rscript tools/bench/bench.R <synthetic data folder>\n")
    quit(status = 1L, save = "no")
  }
  suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
  source("spike/cohort.R")
  source("spike/table1.R")
  res <- bench_run(path.expand(args[1]))
  print(as.data.frame(res), row.names = FALSE)
  out <- "docs/spike-results.md"
  if (file.exists(out)) {
    rows <- sprintf("| %s | %s | %s | %.1f | %s | %s |",
      format(Sys.Date()), bench_machine(), res$step, res$seconds,
      ifelse(res$pass, "pass", "FAIL"), res$note)
    cat(rows, file = out, sep = "\n", append = TRUE)
    cat("Appended to ", out, "\n", sep = "")
  }
}
