# CLAUDE.md

Guidance for AI coding agents (and humans) working in this repository.

## What this is

`patientexploring` is an R package: a local, no-code app that lets residents answer
basic research questions (Table 1 + regression, framed with target trial emulation)
from PatientExploreR (PEDB) CSV exports. Read these before changing anything:

1. `CONTEXT.md` (the glossary: use its terms in code, screen text and docs)
2. `docs/superpowers/specs/2026-12-16-patientexploring-design.md` (what and why)
3. `docs/superpowers/specs/2026-12-16-patientexploring-dev-spec.md` (how)
4. `docs/dev-environment.md` (machines, CI, packaging)
5. `docs/superpowers/plans/2026-12-20-v1-m4-screens.md` (earlier plans sit beside it)
6. `docs/superpowers/plans/2026-12-22-v1-m8-investigator-builder.md` (current work: Parts 2 and 3; M6 in `2026-12-21-v1-m6-nis-replication.md` is built; earlier plans sit beside them)

## PHI rules (non-negotiable)

- **No real PEDB data anywhere in this repo, CI, logs, or test output.** Synthetic data only.
- Real exports live outside the repo (e.g. `~/PEDB/<export>/`). Code that needs real data
  reads the path from `Sys.getenv("PE_REAL_DATA")` and prints **aggregates only**
  (counts and shares; counts 1-10 shown as "<11"; no IDs, dates, or free text).
- Never `print()`/`message()` data rows. Log through `phi_log()`, which accepts only an
  event name, table/file names, and numbers.
- Never put `conditionMessage()` of a data error into a log: cast errors can quote cell values.
- Data file types (`csv`, `duckdb`, `parquet`, `docx`, `xlsx`, ...) may only live in
  `inst/codesets/`, `inst/dictionary/`, `tests/`. No file over 5 MB. The pre-commit hook
  and CI enforce this (`tools/check_data_guard.R`).
- The repo is public. From the PEDB field dictionary, commit **column names only**
  (v1 tables and the excluded UCSF-only tables), never definitions or CDW source paths.
- No network code in `R/` (no `httr`, `curl`, `download.file`, `url(`, `install.packages`).
  Shiny binds to `127.0.0.1` only.

## Layout

```
R/            package code, files prefixed by layer (const, db_, load_, phi_, ...)
inst/dictionary/  pedb_v1_columns.csv (table, column, type), pedb_excluded_columns.csv
inst/sql/load/    SQL templates used by the loader
tests/testthat/   tests; tests/synthetic/tiny/ = committed synthetic PEDB export
tools/            data guard, pre-commit hook, synthetic generator, bench, validate, packaging
inst/app/app.R    Shiny entry point used by the packaged desktop app
inst/text/        screen help text (help.yaml)
```

## Commands

```bash
git config core.hooksPath tools/hooks        # once per clone: turn on the data guard
Rscript -e 'renv::restore()'                 # install pinned packages
Rscript -e 'testthat::test_local()'          # all tests
Rscript -e 'testthat::test_local(filter = "load")'   # one test file
Rscript tools/synth/generate.R --size tiny --out /tmp/pe-tiny   # synthetic data
Rscript -e 'shiny::runApp("inst/app", launch.browser = TRUE)'   # run the app locally
```

## Conventions

- Constants only in `R/const.R`, each with its source.
- DuckDB: read CSVs with `all_varchar = true` + explicit `TRY_CAST`; never `ignore_errors`.
  Tables are detected by header, never by file name. Column names are lower case.
- PEDB dates are shifted per patient (0-364 days backward): within-patient intervals are
  real, calendar dates are not.
- tidyverse style with `|>`; SQL in lower case with one CTE per step.
