# PatientExploring

A local, no-code tool that lets residents answer basic clinical research questions from PatientExploreR (PEDB) exports, producing a Table 1 and a regression framed with target trial emulation.

Status: v1 build, milestone 4 (all nine screens and an internal desktop build). See [the design spec](docs/superpowers/specs/2026-12-16-patientexploring-design.md) and the [M4 plan](docs/superpowers/plans/2026-12-20-v1-m4-screens.md). The finished platform spike is recorded in the [spike plan](docs/superpowers/plans/2026-12-16-platform-spike.md), [spike results](docs/spike-results.md) and the [runbook](docs/spike-runbook.md).

Investigators: start with the [user guide](docs/user-guide.md), which walks through example studies screen by screen.

Developer setup is in [docs/dev-environment.md](docs/dev-environment.md) and [CLAUDE.md](CLAUDE.md).

**Never commit real PEDB data.** `.gitignore` blocks CSV, DuckDB and output files outside the code-set and synthetic-test folders.
