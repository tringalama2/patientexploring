# Spike runbook: Tasks 7 and 8 (Steve's machines)

Tasks 1 to 6 run in the cloud and in CI. These two need real hardware and, for Task 8,
real data. Each step says what to do and why.

## Before either task: one-time setup on your Mac

1. Install R 4.6 without admin rights (dev-environment 1.1): install
   [rig](https://github.com/r-lib/rig/releases), then `rig add 4.6`.
2. Clone and set up:
   ```bash
   git clone https://github.com/tringalama2/patientexploring.git ~/code/patientexploring
   cd ~/code/patientexploring
   git config core.hooksPath tools/hooks        # turns on the data guard
   Rscript -e 'install.packages("renv"); renv::restore()'
   Rscript -e 'testthat::test_local()'          # everything should pass
   ```

## Task 7: acceptance run on real laptops

Do this on your Mac (Apple Silicon, macOS 13+) and on one Windows 10/11 laptop, ideally a
department machine where you log in as a **standard (non-admin) user**.

1. **Get the app.** On GitHub: Actions → *package* → *Run workflow*. When it finishes,
   download the `PatientExploring-mac-arm64` and `PatientExploring-win-x64` artifacts.
2. **Install as a standard user.** Record: did anything ask for an admin password (it
   must not), and how many warning dialogs appeared (must be at most 1). Screenshot each
   warning: they go into the residents' install guide.
   - Mac (macOS 15 Sequoia and later): the first launch shows "Apple could not verify
     'PatientExploring.app' is free of malware" with only *Done* and *Move to Trash*
     (screenshot: `docs/install-guide/mac-01-not-opened.png`). Click **Done**, then open
     System Settings → Privacy & Security, scroll to Security, click **Open Anyway** next
     to the PatientExploring message, and confirm with your login password. Right-click →
     Open no longer works for this since Sequoia
     ([Apple](https://developer.apple.com/news/?id=saqachfa)). Record whether a standard
     (non-admin) account can do this.
   - Windows: SmartScreen → More info → Run anyway.
3. **Make the full synthetic set** (about 4 GB, a couple of minutes). From the repo:
   ```bash
   Rscript tools/synth/generate.R --size full --out ~/pe-synth/full
   ```
   On the Windows laptop without R, copy the `~/pe-synth/full` folder over instead.
   On Windows with R 4.6 installed and the repo cloned, in PowerShell from the repo folder
   (Rscript is usually not on PATH there, so this finds it):
   ```powershell
   $R = (Get-ChildItem "C:\Program Files\R\R-4.6*\bin\Rscript.exe" | Select-Object -Last 1).FullName
   & $R -e "install.packages('renv', repos = 'https://cloud.r-project.org')"   # once
   & $R -e "renv::restore(prompt = FALSE)"
   & $R tools/synth/generate.R --size full --out "$HOME\pe-synth\full"
   ```
   The tiny set in `tests/synthetic/tiny` (2,000 patients) is only for tests; the timings
   need the full set (714,000 patients, about 4 GB).
4. **Time it from the command line** (from the repo). Mac:
   ```bash
   Rscript tools/bench/bench.R ~/pe-synth/full
   ```
   Windows (PowerShell, same `$R` as above):
   ```powershell
   & $R tools/bench/bench.R "$HOME\pe-synth\full"
   ```
   This appends three rows to `docs/spike-results.md`. Also note peak memory: open
   Activity Monitor (Mac) or Task Manager (Windows) during the first load and record the
   highest "Memory" for the R process.
5. **Time it in the installed app.** Open the app, choose `~/pe-synth/full`, click *Load
   data*. Check the progress bar moves and the window can be dragged while it loads.
   The summary card shows the load time. Close and reopen the app, load again: it
   should say "reused" and take seconds.
6. Fill in the acceptance table in `docs/spike-results.md` and commit it on a branch.

If something fails **only because of packaging** (install, warnings, size), the next step
is Option B (portable R + launcher, dev-environment 3.2). If a **timing** fails, profile
which step is slow before deciding anything.

## Task 8: checks on a real Fresno export (Mac or Windows)

These answer the open questions the build depends on: the real `Data_Source` value for
Fresno rows (O2), how Yes/No fields are spelled and how complete POA is (O3), whether the
principal-diagnosis rule works and CPT codes are present (O4), and how often LOS is 0 (O5).

**What the loader expects of the export folder** (learned from the first real run,
2026-12-18): any mix of files and subfolders is fine. Split files (`subset01labs.csv`,
`billing/billing09part1.csv`) are combined. Files holding only `patient_id` (the ID lists
used to split the export) are skipped, as are PEDB tables v1 does not use (allergies,
departments, immunizations, providers) and non-CSV files. **Remove truncated exports**
that a split set replaces (as with the old `labs.csv` and `meds.csv`), or their rows are
counted twice. Fresno is decided per patient from `patients.csv`, which must have the
`data_source` column; the other tables keep the rows of those patients.

1. Keep the export **outside the repo**, for example `~/PEDB/<export>/`.
2. Update the repo first (`git pull` on `main`), so the loader has the fixes above.
3. Run the checks from the repo folder. The first run builds
   `.patientexploring/pedb.duckdb` inside the export folder (a minute or two; the 4 GB
   synthetic set took 32 s on the Windows laptop). It prints small tables of counts and
   shares only. Counts of 1 to 10 show as "<11".
   - Mac (Terminal):
     ```bash
     PE_REAL_DATA=~/PEDB/<export> Rscript tools/validate/fresno_checks.R
     ```
   - Windows (PowerShell):
     ```powershell
     $R = (Get-ChildItem "C:\Program Files\R\R-4.6*\bin\Rscript.exe" | Select-Object -Last 1).FullName
     $env:PE_REAL_DATA = "C:\Users\<you>\PEDB\<export>"
     & $R tools/validate/fresno_checks.R
     ```
4. **Read the output before sharing it.** If it holds only counts, shares, column names
   and code values (like DRG numbers or flag spellings), paste it into
   `docs/spike-results.md` under "Real Fresno export checks", or into the project chat.
5. **If the first table (`data_source`) shows no row marked `is_fresno_value = TRUE`**,
   the Fresno spelling differs from `FRESNO` (the value in the first real export), and
   every table comes out empty. Run step 3 again with the value shown, for example on Windows
   `$env:PE_FRESNO_SOURCE = "<value shown>"` (Mac: put `PE_FRESNO_SOURCE=<value> ` before
   the command). The cached database is rebuilt automatically. Then send the value to
   Claude, who will make it the default in `R/const.R`, together with any flag spelling
   marked "NOT RECOGNIZED" that means Yes or No.
6. The last two tables (`files`, `tables`) show which files were used or skipped and the
   rows read and kept per table. If a table you exported shows 0 files, send the
   `files` table.

Nothing in Task 8 writes into the repo except what you paste. The database lives next
to the data, and `.patientexploring/` can be deleted at any time.

## v1 milestone 1: checks 13 to 17

The same command (Task 8, step 3) now also prints five tables built from the new
admissions tables. Pull `main` (or the milestone 1 branch) first. The first run rebuilds
the cached database, because its layout changed. Paste these back:

- `discharge_dispositions` (13): the real spelling of in-hospital death. If it isn't
  "Expired" or "Deceased", Claude adds it to `PE_DEATH_DISPOSITIONS`.
- `financial_classes` (14): the insurance labels that milestone 2 groups into Medicare,
  Medi-Cal/Medicaid, Commercial and Self-pay/Other.
- `rows_per_hospital_admission` (15): whether one hospital stay ever spans several
  encounter rows.
- `admissions_summary` (16) and `pe_cohort_sizes` (17): admission counts, and the PE
  cohort under the default rule (coded + present on admission) and under principal-only.

- (Added after the first run) `insurance_sources`, `financial_classes_lookback` and
  `benefit_plan_types` (18): where a usable insurance class can be found, because the
  admission's own coverage row is almost always "*Unspecified".

Labels on fewer than 11 admissions, or longer than 60 characters, are folded into one
"other" row, so no rare free-text value is shown.
