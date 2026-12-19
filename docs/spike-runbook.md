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

## Task 8: checks on a real Fresno export (your Mac only)

These answer the open questions the build depends on: the real `Data_Source` value for
Fresno rows (O2), how Yes/No fields are spelled and how complete POA is (O3), whether the
principal-diagnosis rule works and CPT codes are present (O4), and how often LOS is 0 (O5).

1. Keep the export **outside the repo**, for example `~/PEDB/cocci_2025-08/`.
2. Add one line to your **user-level** `~/.Renviron` (not the repo's) and restart R:
   ```
   PE_REAL_DATA=~/PEDB/cocci_2025-08
   ```
3. From the repo:
   ```bash
   Rscript tools/validate/fresno_checks.R
   ```
   The first run builds `.patientexploring/pedb.duckdb` inside the export folder
   (several minutes). It prints 8 small tables of counts and shares only. Counts of
   1 to 10 show as "<11".
4. **Read the output before sharing it.** If it holds only counts, shares, column names,
   code values (like DRG numbers or flag spellings), paste it into
   `docs/spike-results.md` under "Real Fresno export checks".
5. **If the first table shows no row marked `is_fresno_value = TRUE`**, the Fresno
   `Data_Source` spelling differs from the placeholder `FRESNO_PEDB`. Then:
   - set `PE_FRESNO_SOURCE` in `R/const.R` to the value shown,
   - add any flag spelling marked "NOT RECOGNIZED" (that means Yes or No) to
     `PE_FLAG_YES` / `PE_FLAG_NO`,
   - bump `PE_SCHEMA_VERSION` so the cached database is rebuilt,
   - run step 3 again.
6. Commit the `R/const.R` change and the pasted results on a branch, and open a pull
   request (or send them to Claude in the project to do it).

Nothing in Task 8 writes into the repo except what you paste. The database lives next
to the data, and `.patientexploring/` can be deleted at any time.
