# PatientExploring: development environment plan

**Status:** Draft for Steve's review
**Date:** 2026-12-16
**Companion to:** [design spec](superpowers/specs/2026-12-16-patientexploring-design.md) and [development spec](superpowers/specs/2026-12-16-patientexploring-dev-spec.md)

This covers three machines: **the developer's machine** (Steve, a future maintainer, or an AI coding agent), **CI** (GitHub Actions), and **a resident's laptop** (where the packaged app runs). Facts about tools were checked on 2026-12-16. Sources are linked inline.

---

## 1. Developer machine (Mac or Windows)

### 1.1 What to install, and why each one

| Tool | Version | Install | Why |
|---|---|---|---|
| **rig** (R installation manager) | latest | The Mac `.pkg` or Windows installer from [rig releases](https://github.com/r-lib/rig/releases) (Homebrew also works on Mac). | Installs and switches R versions with one command. In **user mode** it installs R inside your home folder with no `sudo` or admin rights (Mac `~/.local/share/rig/r`, Windows `%APPDATA%\rig\data\r`) ([rig docs](https://rig.r-lib.org/admin-vs-user-mode.html)). That's the same no-admin constraint residents have, so we develop under it too. |
| **R** | 4.6.x (R 4.6.1 released June 2026, [r-help announcement](https://stat.ethz.ch/pipermail/r-help/2026-June/481713.html)) | `rig add 4.6` | Current release. `renv.lock` records the exact version. |
| **Positron** or RStudio | current | [positron.posit.co/download](https://positron.posit.co/download) | Positron is Posit's newer IDE (VS Code–based, R and Python). It's a good fit for someone coming from PHP and Laravel editors, and it works if we end up on the Python fallback. RStudio works just as well. Pick one. |
| **Git** + GitHub access | current | Mac: Xcode command-line tools (`xcode-select --install`). Windows: [Git for Windows](https://git-scm.com/download/win) (has a per-user install option). | Version control. |
| **Claude Code** | current | per Anthropic docs | Optional. The repo's `CLAUDE.md` gives agents the PHI rules and commands. |
| **DuckDB CLI** | matches the R package's DuckDB version | single binary from [duckdb.org](https://duckdb.org/docs/installation/) (you already keep `duckdb.exe` in cocci-cohort) | Handy for poking at `pedb.duckdb` with `LIMIT`-ed queries. The app itself uses the R `duckdb` package (1.5.5 on CRAN as of July 2026, [CRAN](https://cloud.r-project.org/web/packages/duckdb/index.html)), which bundles its own engine. |
| **Google Chrome** | current | normal install | `shinytest2` drives a headless Chrome for UI tests ([shinytest2](https://cran.r-project.org/web/packages/shinytest2/vignettes/shinytest2.html)). |

Not needed: Rtools (Windows) and Xcode's full IDE. Every package we plan to use has CRAN binaries for Windows and macOS. If `renv::restore()` ever tries to compile from source, that means the lockfile pinned a version CRAN no longer has a binary for, and the fix is bumping the lockfile, not installing compilers.

### 1.2 First-time setup

```bash
git clone https://github.com/tringalama2/patientexploring.git
cd patientexploring
git config core.hooksPath tools/hooks   # turns on the pre-commit data guard
```

Then in R, from the repo root:

```r
install.packages("renv")
renv::restore()          # installs the exact package versions in renv.lock
devtools::test()         # all tests should pass on the committed tiny synthetic data
```

*Why renv:* `renv.lock` pins every package version, so a re-run of a study months later gives the same numbers, and CI tests the same versions you develop with. It's the R equivalent of `composer.lock`.

### 1.3 Where data lives (and never lives)

```
~/PEDB/                         real exports, OUTSIDE any git repo
  cocci_2025-08/                one folder per PatientExploreR export
    *.csv
    .patientexploring/          created by the app: pedb.duckdb, tmp/, logs/
~/pe-synth/                     generated synthetic data (medium and full sizes)
~/code/patientexploring/        the repo: code, code sets, tiny synthetic data only
```

- Real PEDB data never goes inside the repo folder, not even in a gitignored subfolder. *Why:* `.gitignore` is a seatbelt, not a wall. `git add -f`, a renamed file, or a cloud-sync tool can still pick it up. Keeping data in a different folder tree removes the possibility.
- Point tools that need real data at it with an environment variable in your user-level `~/.Renviron` (not the repo's): `PE_REAL_DATA=~/PEDB/cocci_2025-08`. Only `tools/validate/` and spike Task 8 read it.
- The pre-commit hook (`tools/hooks/pre-commit`) rejects `*.csv`, `*.duckdb`, `*.parquet`, `*.docx`, and `*.xlsx` outside `inst/codesets/`, `inst/dictionary/`, and `tests/`, plus any file over 5 MB. CI re-runs the same check, so a commit made with `--no-verify` still gets caught before merge.
- Your laptop's disk encryption should be on (FileVault or BitLocker) because the DuckDB file is a full copy of the export. That's UCSF policy for PHI on laptops anyway.

### 1.4 The everyday loop

```r
devtools::load_all()                                   # reload package code
pe_run_app(data_dir = "tests/synthetic/tiny")          # click through the app
devtools::test()                                       # all tests
testthat::test_file("tests/testthat/test-timing.R")    # one file while iterating
lintr::lint_package(); styler::style_pkg()             # style before committing
```

Generating larger synthetic data (not committed):

```bash
Rscript tools/synth/generate.R --size medium --out ~/pe-synth/medium   # ~50k patients, ~1 min
Rscript tools/synth/generate.R --size full   --out ~/pe-synth/full     # ~700k patients, ~4 GB
```

The generator runs inside DuckDB (SQL over `range()`), not R loops, so the 4 GB set takes minutes, not hours. It's deterministic for a given `--seed`.

### 1.5 Branches and reviews

- `main` is always releasable and protected: changes land by pull request with CI green.
- One feature branch per task in the implementation plan. AI agents work on `claude/...` branches and open pull requests. Nothing merges without Steve's review.
- Code-set changes get their own pull requests, because they need Steve's clinical sign-off (dev spec §6.2), separate from code review.

## 2. CI (GitHub Actions)

The repo is currently **public**. Standard GitHub-hosted runners, including macOS and Windows, are free for public repositories ([GitHub billing docs](https://docs.github.com/en/billing/concepts/product-billing/github-actions)). For a private repo on GitHub Free, the monthly $12 allowance covers about 2,000 Linux minutes, but macOS minutes cost about 10 times as much ($0.062 vs. $0.006 per minute), so a Mac + Windows matrix would use it up quickly. Steve decided on 2026-12-17 to keep the repo public, since it holds code, code sets, and synthetic data only.

| Workflow | Trigger | Runners | Does |
|---|---|---|---|
| `check.yml` | every push and pull request | ubuntu, macos (Apple Silicon), windows | `r-lib/actions/setup-r@v2` + `setup-renv@v2`, lint, unit + SQL snapshot + integration tests on tiny synthetic data, the data-guard check over the whole tree, and the "no network code" static check |
| `acceptance.yml` | pull requests into `main` | ubuntu | generate medium synthetic data, then planted-effect tests, T1 to T3 + T5 golden comparisons, and the `shinytest2` happy path |
| `package.yml` | manual, and on version tags | macos, windows | build the desktop app for each OS (section 3) and attach it as a build artifact, or to a GitHub Release on tags |

CI never sees real data. There's no secret, path, or step that could reach it.

## 3. Packaging: getting the app onto a resident's laptop

The constraint from the design spec: no admin rights, Mac (macOS 13+, Apple Silicon) and Windows 10/11, installer under 500 MB, at most one OS warning. Code signing has no budget, so unsigned-app warnings are accepted (design §11).

### 3.1 Option A: shinyelectron, "bundled" strategy (try first)

[`shinyelectron`](https://cran.r-project.org/web/packages/shinyelectron/index.html) (on CRAN, v0.2.x) wraps a Shiny app in Electron. Its `bundled` strategy ships a portable R runtime inside the app, so the resident needs no R install. It produces a `.app` for macOS and an `.exe` for Windows, and it needs macOS 13 or newer ([README](https://rdrr.io/cran/shinyelectron/f/README.md)).

- For: one double-clickable app with its own window, and it looks like a normal desktop program.
- Against: the README says plainly that it "is currently in the prototype/experimental stage" and is "not recommended for production applications at this time." Electron itself adds a sizeable runtime on top of R (the spike measures the real installer size against the 500 MB limit). Its Windows demos are unsigned and trigger SmartScreen on first launch.
- Note: the default strategy is `shinylive` (WebAssembly in the browser), which is exactly what the design spec rejected for the 4 GB memory cap. The build script must ask for `bundled` explicitly.

### 3.2 Option B: portable R + launcher (fallback that stays in R)

The portable R runtime `shinyelectron` uses comes from the [portable-r](https://github.com/portable-r) project, which publishes relocatable R builds for Windows (x86_64 and ARM) and macOS (Apple Silicon and Intel). You unzip it anywhere and run it, with no installer or admin rights. The macOS builds are Developer ID signed and notarized ([portable R for macOS](https://blog.thecoatlessprofessor.com/posts/portable-r-for-macos)).

Option B skips Electron: a zip holding portable R, the package library, and a small launcher (`PatientExploring.command` on Mac, `PatientExploring.bat` or a tiny `.exe` stub on Windows). The launcher runs `Rscript -e "patientexploring::pe_run_app()"`, which opens the resident's default browser at `http://127.0.0.1:<port>`.

- For: fewer moving parts, smaller download, no experimental dependency. R for Windows is officially relocatable and runs from a user folder without admin rights ([R for Windows FAQ §2.2, §2.6](https://cran.r-project.org/bin/windows/base/rw-FAQ.html)).
- Against: the app opens in a browser tab, not its own window, and residents might close the tab and wonder where the app went (the launcher's console window has to stay open). The unsigned launcher still triggers one Gatekeeper or SmartScreen warning.
- Local browser use is still fully local: Shiny binds to `127.0.0.1`, so nothing is reachable from the network and no data leaves the machine.

### 3.3 Option C: Python fallback (design §5)

Only if both R options fail the spike's acceptance checks. The Python route would bundle an interpreter with PyInstaller, which is the most common choice for GUI apps and has hooks for NumPy and similar packages ([pydevtools handbook](https://pydevtools.com/handbook/explanation/how-do-i-ship-a-python-application-to-end-users/)). Its known trade-offs: bundles are large, antivirus tools sometimes flag PyInstaller's stock bootloader, and signing is still on us. The dev spec's language-neutral assets (SQL, code sets, library YAML, study schema, golden tests) carry over.

### 3.4 How the spike decides

The spike builds A first and runs the design §10 acceptance checks on a Mac and a Windows laptop **without admin rights**. If A passes, we use A. If A fails only on packaging (install, warnings, size), we try B with the same app code. If B also fails, or R itself fails the performance checks, we move to C. The results go in `docs/spike-results.md` with the timings, so the decision is on record.

### 3.5 Distribution

- **Builds:** GitHub Releases on the public repo (free and versioned), or a UCSF Box folder if the department prefers residents to download from an institutional site. Both are fine because the app contains no data.
- **Install guide:** a one-page PDF with screenshots of getting past the one unsigned-app warning on each OS (design §11 decision 2): on Mac (macOS 15+), System Settings → Privacy & Security → "Open Anyway" (Sequoia removed the right-click → Open override, [Apple](https://developer.apple.com/news/?id=saqachfa)); on Windows, SmartScreen "More info" → "Run anyway". The guide is written during the spike, when we see the actual dialogs.
- **Updates:** manual download of a new version. No auto-update, because that's network traffic (dev spec §9).

## 4. A resident's laptop

What the resident needs: the downloaded app, a folder of PEDB CSVs, and free disk space of about twice the export's size (the DuckDB file is usually smaller than the CSVs, plus temporary spill space during the first load). The spike measures the real ratio. Nothing else gets installed, and no admin rights are needed.

What the app leaves behind: `.patientexploring/` inside the data folder (database, temp, logs) and a small settings file in the per-user config folder (`tools::R_user_dir()`). Deleting the data folder removes every trace of patient data.

## 5. Checklist for a new developer (or a future chief resident)

1. Install rig, R 4.6, Positron or RStudio, Git, and Chrome (section 1.1).
2. Clone, set `core.hooksPath`, run `renv::restore()` and `devtools::test()` (section 1.2).
3. Read the design spec, then the dev spec, then `CLAUDE.md`.
4. Run the app on `tests/synthetic/tiny` and click through pathway A.
5. Generate medium synthetic data and run `acceptance` tests locally.
6. Never put real data in the repo folder (section 1.3).
