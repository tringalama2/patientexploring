# PatientExploring

A local, no-code tool that lets residents answer basic clinical research questions from PatientExploreR (PEDB) exports, producing a Table 1 and a regression framed with target trial emulation.

Status: design. See [the design spec](docs/superpowers/specs/2026-12-16-patientexploring-design.md).

**Never commit real PEDB data.** `.gitignore` blocks CSV, DuckDB and output files outside the code-set and synthetic-test folders.
