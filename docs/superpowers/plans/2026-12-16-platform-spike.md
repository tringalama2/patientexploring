# Platform Spike Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Prove (or disprove) that R + Shiny + native DuckDB, packaged as a no-admin desktop app, can load a 4 GB PEDB-shaped export and show a Table 1 within the design spec's time limits on Mac and Windows, and check the Fresno data assumptions on a real export.

**Architecture:** An R package skeleton (`patientexploring`) holding the pieces we keep (safety tooling, synthetic generator, loader) and a throwaway `spike/` app (fixed cohort → Table 1). Packaging Option A (`shinyelectron` bundled) is built first, Option B (portable R + launcher) only if A fails.

**Tech Stack:** R 4.6, `duckdb` (R package), `DBI`, `glue`, `shiny`, `bslib`, `shinyFiles`, `mirai`, `gtsummary`, `testthat`, `renv`, `shinyelectron`; GitHub Actions.

**Spec:** [design spec](../specs/2026-12-16-patientexploring-design.md) §10 step 2, [dev spec](../specs/2026-12-16-patientexploring-dev-spec.md), [dev environment plan](../../dev-environment.md).

## Global Constraints

- No real PEDB data in the repo, CI, logs, or test output. Real data is read only by Task 8, from `Sys.getenv("PE_REAL_DATA")`, and Task 8 prints aggregates only.
- Column names are lower-cased at load. Tables are detected by header, never by file name.
- Fresno filter: keep rows where `data_source = PE_FRESNO_SOURCE`. Until Task 8 confirms the real value, `PE_FRESNO_SOURCE <- "FRESNO_PEDB"` and the synthetic generator writes that value for Fresno rows and `"UCSF_PEDB"` for SF rows.
- Read CSVs with `all_varchar = true` and explicit `TRY_CAST`. Never `ignore_errors = true`.
- Dates before `1900-01-01` become `NULL`.
- Acceptance targets (design §10), verbatim: installs and runs without admin rights on macOS 13+ (Apple Silicon) and Windows 10/11; first load of 4 GB under 10 minutes on a 16 GB RAM laptop; reopen under 30 seconds; Table 1 for a 50,000-patient cohort under 30 seconds; installer under 500 MB; at most one OS warning dialog.
- Shiny binds to `127.0.0.1` only. No HTTP packages in `Imports`.
- **Precondition:** Steve has OK'd committing the v1 column-name list to the public repo (dev spec open item O1). If not, Task 2 keeps `inst/dictionary/pedb_v1_columns.csv` gitignored and reads it from `PE_DICTIONARY` instead.

## Review Focus

1. **A split table whose files have different column orders** (e.g. one labs file exported with columns reordered): the loader must union by name and keep every row. → test in Task 3.
2. **A CSV that matches no v1 table, or matches an excluded UCSF-only table** (e.g. a FLOWSHEETROWDIM export in the folder): listed as not used, no crash, not loaded. → test in Task 3.
3. **A cell that can't be cast** (e.g. `"N/A"` in a date column): row kept, value `NULL`, failure counted in `_load_issues`, and the cell value never appears in any log. → test in Task 3.
4. **Reopening after one CSV changed** (a resident re-exports one table): the cached database must be rebuilt, not reused. → test in Task 3.
5. **A data folder path with spaces or non-ASCII characters** (`~/OneDrive - UCSF/PEDB exports/`), common on Windows: load and app launch must work. → test in Task 3 (temp dir with a space and "é" in its name).

---

### Task 1: Repository skeleton and data guard

**Files:**
- Create: `DESCRIPTION`, `NAMESPACE`, `.Rbuildignore`, `.gitignore`, `renv.lock` (via `renv::init()`), `CLAUDE.md`, `R/const.R`, `tools/hooks/pre-commit`, `tools/check_data_guard.R`, `.github/workflows/check.yml`
- Test: `tests/testthat.R`, `tests/testthat/test-data-guard.R`, `tests/testthat/test-no-network.R`

**Interfaces:**
- Produces: `PE_FRESNO_SOURCE`, `PE_ENROLL_START` (`as.Date("2020-06-01")`), `PE_DATA_END` (`as.Date("2025-05-31")`), `PE_AGE_CAP` (90) in `R/const.R`; `check_data_guard(paths: character) -> character` (offending paths, empty if clean) in `tools/check_data_guard.R`.

- [ ] **Step 1: Write the failing tests**

```r
# test-data-guard.R
test_that("data files outside allowed dirs are rejected", {
  bad <- c("data.csv", "R/x.duckdb", "out/table1.docx", "inst/x.parquet")
  ok  <- c("inst/codesets/sepsis_v1.csv", "inst/dictionary/pedb_v1_columns.csv",
           "tests/synthetic/tiny/patients.csv", "R/const.R")
  expect_setequal(check_data_guard(c(bad, ok)), bad)
})
test_that("files over 5 MB are rejected anywhere", {
  f <- withr::local_tempfile(fileext = ".R"); writeBin(raw(5 * 1024^2 + 1), f)
  expect_equal(check_data_guard(f), f)
})
# test-no-network.R
test_that("package code has no network or install calls", {
  src <- unlist(lapply(list.files(testthat::test_path("..", "..", "R"), full.names = TRUE), readLines))
  expect_false(any(grepl("httr|curl::|download\\.file|url\\(|install\\.packages", src)))
})
```

- [ ] **Step 2: Run and confirm they fail** — `Rscript -e 'devtools::test(filter = "data-guard|no-network")'` → FAIL, `check_data_guard` not found.
- [ ] **Step 3: Implement** `check_data_guard()` (extension rule: `csv|duckdb|parquet|docx|xlsx` allowed only under `inst/codesets/`, `inst/dictionary/`, `tests/`; size rule: > 5 × 1024² bytes), the `pre-commit` hook calling it on `git diff --cached --name-only`, `.gitignore` per design §9 plus `.patientexploring/` and `spike/out/`, `const.R` per dev spec §4.4, and `CLAUDE.md` (PHI rules from dev-environment §1.3, layout, test commands).
- [ ] **Step 4: Add `check.yml`**: matrix `ubuntu-latest, macos-latest, windows-latest`; `r-lib/actions/setup-r@v2` (r-version `4.6`), `setup-renv@v2`, `Rscript tools/check_data_guard.R $(git ls-files)`, `devtools::test()`.
- [ ] **Step 5: Run tests** → PASS locally; push and confirm CI green on all three OSs.
- [ ] **Step 6: Commit** — `git commit -m "Add package skeleton, data guard hook, and CI"`

---

### Task 2: Synthetic PEDB generator

**Files:**
- Create: `inst/dictionary/pedb_v1_columns.csv` (`table, column` — lower-cased names of the 10 v1 tables from the Aug 2025 dictionary, excluding fields marked "UCSF only"), `tools/synth/generate.R`, `tools/synth/sql/*.sql` (one per table), `tests/synthetic/tiny/` (generated output, committed)
- Test: `tests/testthat/test-synth.R`

**Interfaces:**
- Produces: `synth_generate(out_dir, n_patients, seed = 42L, sf_fraction = 0.05, split_rows = NULL) -> list` (returns and writes `manifest.json`: `n_patients`, rows per table, `sf_rows` per table, `n_bad_encounterdate`, `n_pe_index_admissions_in_window` (computed by the generator with the Task 4 rule), file list). CLI: `Rscript tools/synth/generate.R --size tiny|medium|full --out DIR [--seed N]` with sizes `tiny` = 2,000, `medium` = 50,000, `full` = 714,000 patients.

Content rules (what the loader and spike cohort will rely on):
- Every v1 table, every column in `pedb_v1_columns.csv`, header row in lower case, ISO dates, plus a `data_source` column.
- About 5% of patients are SF (`UCSF_PEDB`), with all their rows.
- Encounters span 2010 to 2025-05-31. About 8% of encounters are inpatient admissions (`is_inpatient_admission = 'Y'`).
- Planted PE cohort: about 1.5% of admissions carry a principal I26.x diagnosis (`diagnosis_hospital_diagnosis = 'Y'`, `principal_problem_diagnosis = 'Y'`, `diagnosis_present_on_admission = 'Y'`).
- Quirks: 1% of `diagnosis_start_date` values are `1899-12-31`; 0.1% of `encounterdate` values are `N/A`; 3% of race values are comma-separated (e.g. `Asian,White`).
- Split files: `labs` split into 3 files named `subset01labs.csv` to `subset03labs.csv`, with the third file's columns in a different order; `diagnoses` split into `diagnoses1of2.csv`, `diagnoses2of2.csv`. A stray `FLOWSHEETROWDIM.csv` with that table's real header and 10 rows.
- Determinism: random values come from `hash(row_id, seed, column_salt)`, not `random()`, so output is identical regardless of DuckDB thread count.

- [ ] **Step 1: Write the failing tests**

```r
test_that("generator is deterministic and matches its manifest", {
  d1 <- withr::local_tempdir(); d2 <- withr::local_tempdir()
  m1 <- synth_generate(d1, n_patients = 500, seed = 7)
  m2 <- synth_generate(d2, n_patients = 500, seed = 7)
  expect_identical(m1$rows, m2$rows)
  expect_equal(tools::md5sum(file.path(d1, "encounters.csv"))[[1]],
               tools::md5sum(file.path(d2, "encounters.csv"))[[1]])
  enc <- readr::read_csv(file.path(d1, "encounters.csv"), col_types = readr::cols(.default = "c"))
  expect_equal(nrow(enc), m1$rows[["encounters"]])
  expect_true(all(names(enc) == tolower(names(enc))))
})
test_that("generator writes split labs with reordered columns and a flowsheet decoy", {
  d <- withr::local_tempdir(); synth_generate(d, n_patients = 300)
  h <- lapply(sprintf("%s/subset0%dlabs.csv", d, 1:3), \(f) strsplit(readLines(f, 1), ",")[[1]])
  expect_setequal(h[[1]], h[[3]]); expect_false(identical(h[[1]], h[[3]]))
  expect_true(file.exists(file.path(d, "FLOWSHEETROWDIM.csv")))
})
```

- [ ] **Step 2: Run** → FAIL (`synth_generate` not found).
- [ ] **Step 3: Implement** `synth_generate()`: one DuckDB in-memory connection, one `COPY (SELECT ... FROM range(n)) TO 'file.csv' (HEADER, DELIMITER ',')` per output file, SQL in `tools/synth/sql/`.
- [ ] **Step 4: Run** → PASS. Then generate `tests/synthetic/tiny/` (`--size tiny --seed 42`) and confirm it's under 5 MB total.
- [ ] **Step 5: Time it**: `--size full` on a laptop; record wall time and folder size in `docs/spike-results.md`. Expected: 3.5 to 4.5 GB. Adjust per-patient row rates (not patient count) until it lands there.
- [ ] **Step 6: Commit** — `git commit -m "Add deterministic synthetic PEDB generator and tiny dataset"`

---

### Task 3: Loader (kept for v1)

**Files:**
- Create: `R/load_scan.R`, `R/load_build.R`, `R/db_connect.R`, `inst/sql/load/<table>.sql` (10 files)
- Test: `tests/testthat/helper-synth.R` (generates one tiny folder per session and exposes `dir`, `con`, `m` = parsed `manifest.json`), `tests/testthat/test-load.R`

**Interfaces:**
- Consumes: `pedb_v1_columns.csv`, `PE_FRESNO_SOURCE`, `synth_generate()` (tests only).
- Produces:
  - `load_scan(data_dir) -> tibble(file, table, match_share, status)`; `status` ∈ `"use"`, `"excluded_ucsf_only"`, `"unknown"`.
  - `pe_build_db(data_dir, progress = NULL) -> DBIConnection` (writes `data_dir/.patientexploring/pedb.duckdb`; `progress` is `function(done, total, label)`).
  - `db_connect(db_path, read_only = FALSE) -> DBIConnection` (applies dev spec §4.1 settings).
  - `pe_db_summary(con) -> list(patients, admissions, date_min, date_max, dropped_non_fresno, load_issues)`.

- [ ] **Step 1: Write the failing tests** (`helper-synth.R` creates the folder with `withr::local_tempdir(pattern = "pe data é ")`, so the path has a space and a non-ASCII character)

```r
test_that("scan detects tables by header and flags decoys", {
  s <- load_scan(dir)
  expect_equal(s$table[s$file == "subset03labs.csv"], "lab")
  expect_equal(s$status[s$file == "FLOWSHEETROWDIM.csv"], "excluded_ucsf_only")
})
test_that("build keeps Fresno rows only and every Fresno row", {
  con <- pe_build_db(dir); m <- jsonlite::read_json(file.path(dir, "manifest.json"))
  for (t in names(m$rows)) expect_equal(
    DBI::dbGetQuery(con, glue::glue("SELECT count(*) n FROM std_{t}"))$n,
    m$rows[[t]] - m$sf_rows[[t]])
})
test_that("bad casts become NULL and are counted, values never logged", {
  iss <- DBI::dbGetQuery(con, "SELECT * FROM _load_issues WHERE table_name='encounters' AND column_name='encounterdate'")
  expect_equal(iss$n_failed, m$n_bad_encounterdate)
  expect_false(any(grepl("N/A", readLines(file.path(dir, ".patientexploring/logs/load.log")))))
})
test_that("1899 sentinel dates become NULL", {
  expect_equal(DBI::dbGetQuery(con, "SELECT count(*) n FROM std_diagnoses WHERE diagnosis_start_date < DATE '1900-01-01'")$n, 0)
})
test_that("reopen reuses the database unless a file changed", {
  t1 <- system.time(pe_build_db(dir))[["elapsed"]]
  expect_lt(t1, 2)                                   # reused
  write("\n", file.path(dir, "coverage.csv"), append = TRUE)
  expect_true(attr(pe_build_db(dir), "rebuilt"))
})
```

- [ ] **Step 2: Run** → FAIL.
- [ ] **Step 3: Implement** per dev spec §4.1 steps 1 to 6 (`_meta_load` keyed on file name + size + mtime + schema version; `phi_log`-style log lines with counts only). `load_issues` counts come from `count(*) FILTER (WHERE raw IS NOT NULL AND TRY_CAST(raw AS DATE) IS NULL)` per typed column.
- [ ] **Step 4: Run** → PASS on all three OSs in CI.
- [ ] **Step 5: Commit** — `git commit -m "Add header-detecting PEDB loader with Fresno filter and load issues"`

---

### Task 4: Fixed spike cohort and Table 1

**Files:**
- Create: `spike/cohort.R`, `spike/table1.R`
- Test: `tests/testthat/test-spike-cohort.R`

**Interfaces:**
- Consumes: `pe_build_db()`, `db_connect()`, constants.
- Produces: `spike_cohort(con) -> tibble` (one row per patient: first inpatient admission with a principal I26.x diagnosis, `t0` in `[PE_ENROLL_START, PE_DATA_END - 30]`, age at T0 ≥ 18 capped at 90; columns `patient_id, t0, age, sex, race_group, ethnicity, los_days, inhospital_death`); `spike_table1(df) -> gtsummary::tbl_summary` stratified by `inhospital_death`.

- [ ] **Step 1: Write the failing test**

```r
test_that("spike cohort matches planted PE index admissions", {
  df <- spike_cohort(con)
  expect_equal(nrow(df), m$n_pe_index_admissions_in_window)
  expect_true(all(df$t0 >= as.Date("2020-06-01") & df$t0 <= as.Date("2025-05-01")))
  expect_lte(max(df$age), 90)
  expect_s3_class(spike_table1(df), "tbl_summary")
})
```


- [ ] **Step 2: Run** → FAIL.
- [ ] **Step 3: Implement** `spike_cohort()` as one SQL statement (CTE for qualifying admissions, `row_number() OVER (PARTITION BY patient_id ORDER BY encounterdate)` for the first, join to patients and race), and `spike_table1()` with `gtsummary::tbl_summary(by = inhospital_death) |> add_difference(test = everything() ~ "smd")`.
- [ ] **Step 4: Run** → PASS.
- [ ] **Step 5: Commit** — `git commit -m "Add fixed PE spike cohort and Table 1"`

---

### Task 5: Minimal Shiny app

**Files:**
- Create: `spike/app.R`
- Test: `tests/testthat/test-spike-app.R` (`shinytest2`, Linux CI only)

**Interfaces:**
- Consumes: `pe_build_db()`, `pe_db_summary()`, `spike_cohort()`, `spike_table1()`.
- Produces: `spike_run_app(launch.browser = TRUE)`: screen with a `shinyFiles::shinyDirButton("dir")`, a load button running `pe_build_db()` in a `shiny::ExtendedTask` (via `mirai`) with a progress bar, the `pe_db_summary()` numbers, and the Table 1 rendered with `gtsummary::as_gt()`. `options(shiny.host = "127.0.0.1", shiny.sanitize.errors = TRUE)`.

- [ ] **Step 1: Write the failing test**: `AppDriver` starts the app with `PE_SPIKE_DIR` pointing at a tiny synthetic copy (bypassing the folder dialog), clicks `load`, waits for `output$summary`, and expects the patient count from the manifest and a rendered table with id `table1`.
- [ ] **Step 2: Run** → FAIL.
- [ ] **Step 3: Implement** `spike/app.R`.
- [ ] **Step 4: Run** → PASS. Then manually: launch on the **full** synthetic set and confirm the UI stays responsive during the load (the progress bar moves and the window can be dragged).
- [ ] **Step 5: Commit** — `git commit -m "Add minimal spike app: load folder, show Table 1"`

---

### Task 6: Package with shinyelectron (Option A)

**Files:**
- Create: `tools/package/build_electron.R`, `.github/workflows/package.yml`

**Interfaces:**
- Consumes: `spike/app.R`.
- Produces: unsigned `PatientExploring-<version>-macos-arm64` (`.app` inside a `.zip` or `.dmg`) and `PatientExploring-<version>-windows-x64.exe` as workflow artifacts.

- [ ] **Step 1:** `build_electron.R` calls `shinyelectron::export()` with the **`bundled`** runtime strategy explicitly (the default `shinylive` is WebAssembly and is ruled out by design §5), with `duckdb`, `gtsummary`, `shinyFiles`, `mirai`, `bslib` as app dependencies.
- [ ] **Step 2:** `package.yml` (manual trigger) runs it on `macos-latest` and `windows-latest` and uploads the artifacts.
- [ ] **Step 3: Verify** the workflow produces both artifacts. Record each size in `docs/spike-results.md`. Expected: under 500 MB each.
- [ ] **Step 4: Commit** — `git commit -m "Add shinyelectron bundled packaging workflow"`

---

### Task 7: Acceptance run on real laptops

**Files:**
- Create: `tools/bench/bench.R`, `docs/spike-results.md`

**Interfaces:**
- Produces: `bench_run(data_dir) -> tibble(step, seconds)` for steps `first_load`, `reopen`, `table1_50k`, writing one CSV row per run to `docs/spike-results.md`'s results table (aggregate timings only).

- [ ] **Step 1:** Generate the full synthetic set on each test laptop (16 GB RAM: Steve's Mac, Apple Silicon, macOS 13+; one Windows 10/11 laptop, ideally a department machine with a standard, non-admin account).
- [ ] **Step 2:** Install the Task 6 build **as a standard user**. Record: did it need admin (must be no), how many OS warnings appeared (must be ≤ 1), screenshots of each warning for the install guide.
- [ ] **Step 3:** Run `bench_run()` through the app's "benchmark" hidden button or `Rscript tools/bench/bench.R ~/pe-synth/full`. Targets: `first_load` < 600 s, `reopen` < 30 s, `table1_50k` < 30 s. Also record peak RAM and the size of `pedb.duckdb` vs. the CSVs.
- [ ] **Step 4:** Fill in the decision table in `docs/spike-results.md`: each acceptance check, Mac result, Windows result, pass/fail. If any check fails because of packaging only, build Option B (dev-environment §3.2: portable R + launcher) and rerun Steps 2 to 3 for it. If a performance check fails, profile which step is slow before deciding on Python.
- [ ] **Step 5: Commit** — `git commit -m "Record spike acceptance results"`

---

### Task 8: Real Fresno export checks (Steve's machine only)

**Files:**
- Create: `tools/validate/fresno_checks.R`

**Interfaces:**
- Consumes: `pe_build_db()`, `Sys.getenv("PE_REAL_DATA")`.
- Produces: `fresno_checks(con) -> list of tibbles`, printed to the console only, each holding **aggregates** (counts and shares, no IDs, dates, or free text), and each count from 1 to 10 shown as "<11".

Checks (they answer dev spec open items O2 to O5 and design §4.1):
1. Distinct `data_source` values with row counts, per table (O2).
2. Distinct values of each Yes/No flag column used in v1, with counts (O3).
3. Share of inpatient admissions with a non-null `diagnosis_present_on_admission` on at least one diagnosis; distribution of POA values (O3).
4. Principal diagnosis: among inpatient admissions in the enrollment window, the share with exactly one row where `diagnosis_hospital_diagnosis` and `principal_problem_diagnosis` are both Yes, the share needing the `visit_primary_diagnosis` fallback, and the share with none. Agreement with DRG: for the 10 most common DRGs, the top 3 principal ICD-10 chapters (O4).
5. Share of inpatient admissions with at least one BILLING row with a non-null `billing_procedure_code` (O4).
6. LOS: share with `encounter_los_in_days = 0`, and share with non-null `encounter_los_in_fract_days` (O5).
7. `_load_issues` totals per table and column.

- [ ] **Step 1:** Implement `fresno_checks()`; test it on the tiny synthetic set (it must run and return the 7 tibbles, and no tibble may have a column named `patient_id`, `encounter_id`, or of class `Date`).
- [ ] **Step 2:** Steve runs `Rscript tools/validate/fresno_checks.R` with `PE_REAL_DATA` set, and pastes the printed aggregates into `docs/spike-results.md` (review it first: aggregates only).
- [ ] **Step 3:** Update `R/const.R` (`PE_FRESNO_SOURCE`, Yes/No spellings) and the dev spec's open items with the findings.
- [ ] **Step 4: Commit** — `git commit -m "Record Fresno export checks and set confirmed constants"`

---

## After the spike

`docs/spike-results.md` ends with one line: **R/Option A**, **R/Option B**, or **Python**. Then the v1 implementation plan is written for that platform, following dev spec §13. Code in `spike/` is deleted at that point. The skeleton, data guard, generator, loader, and Fresno checks stay.
