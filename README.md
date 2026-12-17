# PatientExploring

A local, no-code tool that lets residents answer basic clinical research questions from PatientExploreR (PEDB) exports, producing a Table 1 and a regression framed with target trial emulation.

Status: platform spike (Tasks 1 to 6 built). See [the design spec](docs/superpowers/specs/2026-12-16-patientexploring-design.md), the [spike plan](docs/superpowers/plans/2026-12-16-platform-spike.md), [spike results](docs/spike-results.md) and the [runbook for Tasks 7 and 8](docs/spike-runbook.md).

Developer setup is in [docs/dev-environment.md](docs/dev-environment.md) and [CLAUDE.md](CLAUDE.md).

**Never commit real PEDB data.** `.gitignore` blocks CSV, DuckDB and output files outside the code-set and synthetic-test folders.
