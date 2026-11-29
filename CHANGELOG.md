# Changelog

Notable changes to the IntelliProfiler 2.0 workflow are documented here. Version numbers refer to repository-level releases, independently of individual script revision numbers.

## [v2.1.0](https://github.com/IntelliProfiler/IntelliProfiler2.0/releases/tag/v2.1.0) — 2026-11-29

### Changed

- Script 01 (v1.4): Select the earliest detection timestamp for each animal within each one-second interval. Exact timestamp ties are resolved by board number and then position number.
- Script 02 (v1.3): Calculate hourly TD using movements within each hourly interval, excluding steps across hourly boundaries.

### Validation and compatibility

- Excel outputs matched those of ShinyIP in the comparison performed by the ShinyIP developer.
- Scripts 03–20, file names, directory structure, and output formats were retained.
- Behavioral metric values may differ from those obtained with v2.0.0 because of the revised computational procedures.

## [v2.0.0](https://github.com/IntelliProfiler/IntelliProfiler2.0/tree/v2.0.0) — pre-v2.1 baseline

This tag was created on 2026-11-29 and identifies the repository state of 2026-11-08 (commit `4e2d952`).

### Changed since the publication-era implementation

- Script 01 (v1.3): Refined the correspondence between board numbering, file selection, and spatial coordinate assignment to make raw log file selection more intuitive. Specifically, the Board 2 and Board 3 coordinate assignments were exchanged.
- Updated the example raw log files to accompany the revised workflow.
- Updated the README with the bibliographic details of the published article.

### Validation

- For the data tested, the revised mapping produced identical positional data to the earlier implementation when the corresponding legacy file-selection order was used.
- Script 02 remained at v1.2, with no changes to the behavioral metric calculation code at this stage.

## Publication-era implementation

- [Commit `e68589c`](https://github.com/IntelliProfiler/IntelliProfiler2.0/tree/e68589c73edf6bb334981dfdb58e02bba1b4b198) (2026-05-19) retains the earlier workflow (Scripts 01 and 02, both v1.2).
- To reproduce the legacy coordinate assignment, select input files according to the legacy board-to-coordinate mapping (relative to v2.0.0, exchange the files assigned to Board 2 and Board 3).
- The original publication is available at https://doi.org/10.1016/j.jneumeth.2026.110816.
