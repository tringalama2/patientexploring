# Platform spike results

Results for the [platform spike plan](superpowers/plans/2026-12-16-platform-spike.md).
Aggregate timings and counts only: no real data, IDs, or dates ever go in this file.

## Synthetic data (Task 2)

| Size | Patients | Rows (all tables) | CSV size | Generate time | Machine |
|---|---|---|---|---|---|
| tiny (committed, "light" profile) | 2,000 | ~18,000 | 4.3 MB | 1.3 s | cloud container, 4 cores, 15 GB RAM |
| medium | 50,000 | ~2.2 M | 288 MB | 5.9 s | same |
| full | 714,000 | 31.4 M | 4,174 MB | 76 s | same |

The full profile writes, per patient: 5 encounters (8% inpatient), 3 diagnoses per
encounter, 5 billing rows, 2 procedure orders, 2 coverage rows, 4 medication orders,
8 labs, 2 vitals. The tiny set uses a lighter profile (and plants PE 10x more often) so it
stays under the 5 MB data-guard limit and still has a cohort to test against.

## Loader and Table 1 timings

Target from design section 10: first load < 600 s, reopen < 30 s, Table 1 for 50,000
patients < 30 s, on a 16 GB laptop. The first row block below is a **cloud Linux
container**, not a resident laptop, so it doesn't count toward acceptance; it shows the
loader isn't the bottleneck.

| Date | Machine | Step | Seconds | Result | Note |
|---|---|---|---|---|---|
| 2026-12-17 | Linux container x86_64, 4 cores, 15 GB, R 4.6.2 | first_load | 91.6 | pass | CSV 4,174 MB -> pedb.duckdb 685 MB |
| 2026-12-17 | Linux container x86_64, 4 cores, 15 GB, R 4.6.2 | reopen | 0.1 | pass | |
| 2026-12-17 | Linux container x86_64, 4 cores, 15 GB, R 4.6.2 | table1_50k | 3.0 | pass | 50,000 patients |

Other checks done in the container:
- `enable_external_access = false` still lets DuckDB spill to `.patientexploring/tmp`: a
  10 M-row join + window query finished in 8 s with `memory_limit` forced down to 300 MB
  (dev spec 4.1 asked the spike to confirm this).
- The spike PE cohort on the full set: 1,052 patients (matches the generator's count).

Rows from `tools/bench/bench.R` on real laptops (Task 7) are appended to the last
section of this file.

## Packaging (Task 6)

| OS | Installer | Size (MB) | Under 500 MB? | Notes |
|---|---|---|---|---|
| macOS arm64 | `patientexploring-0.0.0-arm64.dmg` (unsigned) | 300 | yes | built by `package.yml` on GitHub Actions, 2026-12-17; bundles portable R 4.6.2 |
| Windows x64 | `patientexploring-Setup-0.0.0-x64.exe` (unsigned) | 285 | yes | same; NSIS installer. Build took 249 s |

Whether they install without admin rights and with at most one warning is Task 7.

## Acceptance on real laptops (Task 7)

| Check | Target | Mac | Windows |
|---|---|---|---|
| Installs and runs without admin rights | yes | | yes: no admin prompt (2026-12-18) |
| OS warning dialogs on install/first launch | at most 1 | 1: Gatekeeper "Not Opened" on first launch, cleared with Privacy & Security → Open Anyway (2026-12-18, `docs/install-guide/mac-01-not-opened.png`) | 1: SmartScreen "Windows protected your PC", cleared with More info → Run anyway (2026-12-18, `docs/install-guide/win-01-smartscreen.png`) |
| App runs, loads the synthetic set, shows Table 1 | yes | yes (2026-12-18; after the mirai, signature and dialog fixes in PRs 3-5) | yes (2026-12-18) |
| First load of the full synthetic set | < 600 s | | 32.2 s (4,174 MB CSV -> 687 MB DuckDB; `bench.R`, 2026-12-18) |
| Reopen | < 30 s | | 0.1 s |
| Table 1, 50,000 patients | < 30 s | | 2.3 s |
| Installer size | < 500 MB | | 285 MB |
| UI stays responsive during load (progress moves, window can be dragged) | yes | | yes, full set: 678,069 Fresno patients, 271,185 admissions, Table 1 N = 1,052 |
| Peak RAM during first load | record | | |

## Real Fresno export checks (Task 8)

Paste the output of `tools/validate/fresno_checks.R` here after reviewing it (aggregates only).

**First run, 2026-12-18** (Steve's cocci export, Mac). Findings only; counts withheld until
the rerun with the fixes below.

- Layout: patients.csv carries race and the UCSF-only patient columns; coverage.csv repeats
  every patient column; event tables have no `data_source`; patient-ID-only files split
  the export. The loader now handles all of these (PR 8).
- `data_source` for Fresno rows is **`FRESNO`** (O2), now the default `PE_FRESNO_SOURCE`.
- Flag spellings (O3): `Yes`/`No` on diagnosis flags, `0`/`1` on encounter type flags and
  `patient_is_multiracial`, `Inpatient`/`Outpatient` on every `*_encounter_is_inpatient`.
  All are now read. `diagnosis_present_on_admission` also holds `Unknown`, `*Unspecified`
  and `*Not Applicable`; these load as NULL (not as failed casts). Whether v1 needs them
  kept apart (CMS POA "U", "W" and exempt codes) is open for the build.
- O4 and O5 (principal-diagnosis rule, CPT, LOS) are still to run: no rows were kept
  because the Fresno value was wrong.

**Second run, 2026-12-18** (same export, after PR 9). Every row of every table was kept
(a Fresno-only export), and every split file landed in the right table.

- **CPT (O4):** every inpatient admission in the window has at least one BILLING row with
  a procedure code.
- **LOS (O5):** LOS = 0 on 1.7% of admissions, missing on 0.5%; fractional LOS is present on
  99.5%. Use fractional LOS where present.
- **POA (O3):** almost every admission has at least one Yes/No POA value, but only about half
  of diagnosis rows do. About 5% of rows hold a POA label longer than 20 characters that
  the first check could not show (the next run shows labels up to 40 characters).
- **Principal diagnosis (O4): the design 4.1 rule does not hold.** "Hospital diagnosis AND
  principal problem" gives exactly one principal on only 18% of admissions, several on
  52%, and none on 30%. Check 9 (diagnosis type values on admissions) is added to choose a
  better rule. The DRG cross-check is consistent with the flags that do exist (DRG 871/720,
  sepsis: chapter A first).
- **Load issues:** pre-1900 sentinel dates on diagnosis and medication end dates (expected;
  they load as NULL). `vitals_height` fails to cast on about a third of vitals rows; check
  10 shows the shape of those values so the loader can parse them.

**Third run, 2026-12-18.** The POA labels over 20 characters are "Exempt from POA reporting"
and "Clinically Undetermined"; they now map to CMS codes E and W (new `poa_code` column on
`std_diagnoses`: Y, N, U, W, E). Failed heights are all feet-and-inches (`5' 7"`) and now
parse to inches. Diagnosis types on admissions: "Billing Diagnosis" rows cover nearly every
admission but carry no principal flag; "principal problem" sits mostly on Hospital Problem
and Problem List rows, often more than once per admission. Check 11 tests a candidate
principal rule against the billed codes.

**Fourth run, 2026-12-19.** Heights parse on all but a handful of rows (median 66 in, 5th to
95th percentile 60 to 73 in). Check 11: every admission with a principal-problem flag has one
on a Hospital Problem row, so lower levels were never used; that covers about 70% of
admissions, and about 30% have no flag at all. The picked code appears among the admission's
billed diagnosis codes about 76% of the time (89% at the 3-character category); billing rows
carry no sequence, so this is only a loose check.

**Decisions (Steve, 2026-12-19).** Default cohort = condition coded in any position and
present on admission (POA Y, W or E); "principal diagnosis only" is the narrower option, and
each is run as the other's sensitivity analysis. Principal diagnosis = the Hospital Problem
row flagged principal problem (latest start if several); admissions with no flag are not in
the principal-only cohort, and the app reports how many there are. See design spec §4.1.



**v1 milestone 1 checks 13-17, 2026-12-19** (same export, after PR 14). Findings only.

- In-hospital death is spelled **"Deceased/Expired"**, and "*Unspecified" means that no
  disposition was recorded. Both are now in `R/const.R`. Before this fix the app read
  every death as "no".
- Insurance: on almost every admission, the admission's own coverage row has financial
  class **"*Unspecified"**. Check 18 looks for a specified class elsewhere: on the
  patient's other coverage rows in the year before T0, and in the benefit plan
  product type.
- Every hospital admission id has exactly one encounter row, so stays need no
  de-duplication.
- About 70% of admissions have a principal diagnosis (matches check 11). Fractional LOS
  is present on 99.5%.
- PE (I26): the principal-only cohort is roughly a quarter the size of the default
  coded + present-on-admission cohort, and about a quarter of the I26 POA admissions
  have no principal flag at all. On a small export, principal-only will often fail the
  feasibility checks, which the sensitivity-analysis report needs to say plainly.

## Decision

**R/Option A (R + shinyelectron bundled)**, chosen by Steve on 2026-12-19. It installed without admin rights and ran the full load and Table 1 on both Mac (Apple Silicon, after the ad-hoc re-sign in package.yml) and Windows (one SmartScreen warning), and the real Fresno export loads fully. The spike is closed; v1 is built on this stack.

## Bench runs (appended by tools/bench/bench.R; keep this section last)

| Date | Machine | Step | Seconds | Result | Note |
|---|---|---|---|---|---|
