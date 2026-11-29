# IntelliProfiler 2.0
<img src="images/logo.png" width="200">

### A research workflow for multi-animal behavioral analysis using R

This repository provides the source code for **IntelliProfiler 2.0 and its subsequent updates**, an integrated R-based workflow for analyzing locomotor activity, inter-individual distance, and social proximity in group-housed mice using high-resolution RFID tracking data.

**Current release: [IntelliProfiler 2.1.1 (v2.1.1)](https://github.com/IntelliProfiler/IntelliProfiler2.0/releases/tag/v2.1.1).**

IntelliProfiler processes positional data acquired from a commercially available high-resolution RFID floor plate (eeeHive 2D, Phenovance LLC, Japan; Lipp et al., 2024). The workflow generates automated, quantitative behavioral metrics and visualizations for downstream behavioral and statistical analyses.

> ⚠️ **Note**  
> IntelliProfiler is a *research workflow*. It does **not** include or control any RFID hardware components. Users must obtain compatible RFID tracking systems (e.g., eeeHive 2D) separately.\
> This pipeline has not been validated with other hardware configurations.

---

## Versions and reproducibility

- [v2.1.1](https://github.com/IntelliProfiler/IntelliProfiler2.0/releases/tag/v2.1.1): Retains timestamp-based representative position selection and restores the original hourly travel distance (TD) calculation, including movements across hourly boundaries. Recommended for current analyses.
- [v2.1.0](https://github.com/IntelliProfiler/IntelliProfiler2.0/releases/tag/v2.1.0): Superseded by v2.1.1. This release introduced timestamp-based position selection but excluded movements across hourly boundaries, which could underestimate TD. Users who calculated TD with v2.1.0 should recalculate it using v2.1.1.
- [v2.0.0](https://github.com/IntelliProfiler/IntelliProfiler2.0/tree/v2.0.0): Pre-v2.1 baseline, including a post-publication refinement of board numbering and coordinate assignment to simplify raw log file selection.
- [Publication-era code snapshot](https://github.com/IntelliProfiler/IntelliProfiler2.0/tree/e68589c73edf6bb334981dfdb58e02bba1b4b198): Earlier implementation associated with the published IntelliProfiler 2.0 workflow. The legacy board mapping requires the corresponding file-selection order; see [CHANGELOG.md](CHANGELOG.md).

For the data tested, the revised board mapping in v2.0.0 produces identical positional data to the earlier implementation when the corresponding legacy file-selection order is used. In v2.1.1, the behavioral metric calculation logic is restored to that of v2.0.0. However, the updated representative position selection may affect behavioral metric values when raw logs are reprocessed.

For reproducible analyses, use a specific tag or commit and report the version used rather than referring only to the current `main` branch. See [CHANGELOG.md](CHANGELOG.md) for details.

---

## 🧩 Prerequisites

The following R packages are required to run the core scripts:

- `tidyverse`
- `openxlsx`
- `lubridate`
- `doParallel`
- `foreach`
- `writexl`
- `RColorBrewer`

Additional packages may be required depending on the selected modules.

---

## ⚠️ Large files and Git LFS

This repository contains large example data files that are managed using **Git Large File Storage (Git LFS)**. When cloning or pushing this repository—especially from a remote server—please ensure that Git LFS is installed and properly configured in your environment. If the example logs are present only as LFS pointer files, retrieve the actual data with `git lfs pull` after checking out the intended version.

---

## 🗂️ Directory Structure

```text
IntelliProfiler2.0/
├─ scripts/         # R scripts
├─ data/
│  └─ example/      # Example RFID log files
├─ results/
│  └─ example/      # Example output directory
├─ images/          # Figures used in README
├─ LICENSE
├─ .gitignore
├─ README.md
├─ CHANGELOG.md
└─ CITATION.cff
```

---

## 📝 Citation

If you use IntelliProfiler 2.0 or its subsequent updates in your research, please cite the following publication and specify the software version or commit used.

### IntelliProfiler 2.0 (original publication)

Ochi S, Azuma M, Hara I, Inada H, Takabayashi K, Osumi N. IntelliProfiler 2.0: An integrated R pipeline for long-term home-cage behavioral profiling in group-housed mice using eeeHive 2D. Journal of Neuroscience Methods. 2026;433:110816. https://doi.org/10.1016/j.jneumeth.2026.110816

### Previous version (IntelliProfiler 1.0)

Ochi S, Inada H, Osumi N. IntelliProfiler: a research workflow for analyzing multiple animals with a high-resolution home-cage RFID system. Lab Animal. 2026;55:48–63. https://doi.org/10.1038/s41684-025-01668-4

---

## 📜 License

This project is licensed under the MIT License. See the [LICENSE](LICENSE) file for details.
