# Changelog

Notable changes to the IntelliProfiler 2.0 workflow are documented here. Version numbers refer to repository-level releases, independently of individual script revision numbers.

## [v2.1.1](https://github.com/IntelliProfiler/IntelliProfiler2.0/releases/tag/v2.1.1) — 2026-11-29

### Fixed

- Script 02 (v1.4): Restored the original hourly TD calculation used in v2.0.0. Distances are calculated across consecutive positional records for each animal before aggregation by hour. Movements across hourly boundaries are included and assigned to the hour of the later record.
- Corrected the exclusion of cross-hour movements introduced in v2.1.0, which could underestimate TD.

### Compatibility

- Script 01 (v1.4), including timestamp-based representative position selection, remains unchanged.
- IID and CCR calculation logic, scripts 03–20, file names, directory structure, and output formats remain unchanged.
- Users who calculated TD with v2.1.0 should recalculate it using v2.1.1.

## [v2.1.0](https://github.com/IntelliProfiler/IntelliProfiler2.0/releases/tag/v2.1.0) — 2026-11-29

**Superseded by v2.1.1 due to the hourly TD calculation issue described above.**

### Changed

- Script 01 (v1.4): Select the earliest detection timestamp for each animal within each one-second interval. Exact timestamp ties are resolved by board number and then position number.
- Script 02 (v1.3): Calculate hourly TD using movements within each hourly interval, excluding steps across hourly boundaries.

### Validation and compatibility

- Excel outputs matched those of ShinyIP in the comparison reported by the ShinyIP developer at that time. This agreement did not establish the correctness of the hourly TD calculation.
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
