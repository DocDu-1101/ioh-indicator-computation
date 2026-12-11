# ioh-indicator-computation

Analysis code for the paper "How computation rules and record coverage affect a 15-minute quality indicator for intraoperative hypotension: a retrospective cohort study in two perioperative databases".

This is a clean copy of the authors' development repository, prepared on 10 December 2026. The paper was submitted at tag `ms-final-v19`. The development history is not included; the tags cited in the paper are listed with their commits and dates in `TAGS.md`. The repository contains no patient data and no row-level output.

## Run the example (no data needed)

`examples/synthetic_bp/` runs the exposure engine, the approximation of the published specification and the classification by H and U on six made-up cases, and checks every result against hand-worked values. It needs no data: `Rscript examples/synthetic_bp/U38c_run_example.R` from the repository root (see the README in that folder).

## What is here

| Location | Contents |
|---|---|
| repository root | Discovery analysis (`01`–`08`), pre-submission review (`R2`–`R15`), supplementary modules of versions 1.1 and 2.0 (`U1`–`U18`, `U_*`), the exposure engine (`R_exposure_engine.R`), integrity checks (`99_verify.R`), `config.R`, `config_template.R` |
| `R/` | Post hoc sets (`U23`–`U26`), confirmation population (`UC0*`), power simulations (`U27*`), the frozen version 3.0 analysis code (`U28_*`), real runs and reports (`U29*`), manuscript assembly and checks (`U19`–`U25*`) |
| `tests/` | Unit tests |
| `reproduce/` | One-command re-run of the registered analyses and the later post hoc analyses from a fresh clone, with a PASS/FAIL hash comparison |
| `protocol/` | Registered protocols, implementation notes, post hoc plans and the registration copy with the frozen code package; `protocol/external/` holds the source record (address and SHA-256) and an itemised summary of the 2020 public MPOG specification, not the source PDF itself |
| `renv_v4.lock`, `renv.lock`, `renv/`, `.Rprofile` | Package environment |
| `manuscript/`, `output_safe/` | Aggregate result tables and the Figure 1 input only (listed under Contents in `DEVELOPMENT_NOTES.md`) |

## From the paper to the code

| Paper | Code |
|---|---|
| Q1: computation rules and determinability (Methods and Results; Table 2; Fig. 2) | Module M of the frozen version 3.0 code (`R/U28_lib_m.R`, `R/U28_m.R`); case pools (U35), masking stress test (U42–U44), indeterminate and excluded cases (U65, U67) |
| Q2: reclassification and outcome (Fig. 3) | Module L of the frozen version 3.0 code (`R/U28_lib_l.R`, `R/U28_l.R`); bootstrap diagnosis and sensitivity (U29c, U29d) |
| Q3: confirmatory hypotheses (Supplement S10) | Module C1 of the frozen version 3.0 code (`R/U28_lib_c1.R`, `R/U28_c1.R`); event count and power simulation (U27) |
| Table 1, Figure 1 | `R/U29d_figures.R` and the scripts of the manuscript assembly of each draft (`R/U46_figures.R`, `R/U69_figure1.R`) |
| Supplement S1–S12 | Section S2 lists the tags and checks; sections S7 and S8 cite the code lines of each definition |

## Data access

- **MOVER** (Medical Informatics Operating Room Vitals and Events Repository; University of California, Irvine; Samad et al., JAMIA Open 2023;6(4):ooad084). Access requires signing the MOVER data use agreement (https://doi.org/10.24432/C5VS5G). The analyses use the EPIC EMR tables and the cleaned EPIC flowsheets; the SIS subset and waveform files are not used. The code does not read the file that maps medical record numbers to patient identifiers. The data may not be redistributed.
- **VitalDB** (Lee and Jung, VitalDB version 1.0.0, PhysioNet, doi:10.13026/czw8-9p62; Lee et al., Sci Data 2022;9:279). The analyses use the clinical data file and intraoperative blood-pressure tracks (`U_vitaldb_prep.R` and the `U9b_T8a_vitaldb_*` scripts). The clinical data were obtained from PhysioNet (version 1.0.0, CC BY 4.0) and the blood-pressure tracks from the open VitalDB API (api.vitaldb.net), both used under their published terms.

## Setting up

1. Install R 4.6.1 and restore the packages with `renv::restore(lockfile = "renv_v4.lock")`. `renv_v4.lock` lists 139 packages: the 130 packages of the original `renv.lock` with identical versions, plus askpass, formula.tools, logistf, operator.tools, pdftools, png, qpdf and sys, and mgcv (a recommended package shipped with R).
2. Copy `config_template.R` to `config.R` (replacing the frozen copy, or keep the frozen copy aside) and set `DATA_DIR` to the folder with the unpacked MOVER files and `VITALDB_DIR` to the VitalDB folder. Everything else in the template is identical to the frozen `config.R`: the output folders (`OUT_DIR = "output_safe"` for aggregate output; `LOCAL_DIR = "derived_local"` for row-level intermediate files, which must never be shared), the small-cell threshold (`MIN_CELL = 11`) and the helper functions used by all scripts.
3. Run scripts from the repository root with `Rscript <script>`; every script sources `config.R`. The PowerShell and bash wrappers call R at `C:\Program Files\R\R-4.6.1\bin\Rscript.exe`; adjust that path if R is installed elsewhere.
4. Scripts that analyse real outcomes run only when the environment variable `U_REAL_OUTCOME` holds the gate value written in the code. This value was a procedural safeguard set only after the corresponding registration (Supplement S2 of the paper); it is not a secret and is also stated in the registered protocols.

Some files frozen with the registered analysis contain absolute paths on the first author's computer (for example C:/mover/...). They are kept unchanged so that they match the registered code package; set the paths in config.R before running the code.

## Registrations

- Version 1.1 (supplementary plan, Modules A–D): https://osf.io/4dp58, registered 11 October 2026.
- Version 2.0 (supplementary plan, Modules E, F, H, I and two sensitivity models): https://osf.io/dujma, registered 14 October 2026.
- Version 3.0 (confirmation protocol, Modules C1, M and L): https://osf.io/u49w2, registered 23 October 2026. The registration includes the frozen analysis code package (`protocol/registration/v3_frozen_analysis_code.zip`, included here unchanged so that its SHA-256 matches the registration).
- All three registrations are public.

## Development notes

`DEVELOPMENT_NOTES.md` is the earlier, longer README of this repository. It was written as the analyses progressed and gives, stage by stage, the run order and tags, the scripts and result files behind each table and figure, the checks on synthetic cases, the files left out of this copy, and how small MOVER counts are masked.

Code comments, most post hoc analysis plans and implementation notes in `protocol/`, the deviation log (`deviations.md`) and the internal reports in `output_safe/` are written in Chinese; the registered protocols are in English, and the paper's Supplementary File 2 gives the complete deviation log in English (section A2).

## License

The code in this repository is released under the MIT License (see LICENSE). The repository contains no patient-level data. MOVER and VitalDB data are not included and remain subject to their own data use agreement and published terms.

## Citation

Please cite the paper and the archived version of this code (https://doi.org/10.5281/zenodo.25007104).
