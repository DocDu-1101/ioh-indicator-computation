# Development notes for ioh-indicator-computation (the earlier README of this repository; start with README.md)

> This clean copy was prepared on 10 December 2026 from the authors' development repository at tag `ms-final-v18` (commit 194a900): the code package of draft v17 (tag `u69-release-r7`, commit 200c72e) with the plans, scripts and synthetic test cases added since. The submitted version of the paper is tag `ms-final-v19`, which changed the manuscript files and their assembly but not the analysis code. The development history is not included; the tags cited in the paper are listed with their commits and dates in `TAGS.md`. MOVER counts below 11 are masked in this copy (see Small counts).

## Contents

- R code for all analyses in the paper and its Supplementary Material, unit tests, and the PowerShell and bash wrappers used to run them on Windows (except the few internal files listed under "Files not included"). Code comments, most post hoc analysis plans and implementation notes in `protocol/`, the deviation log (`deviations.md`) and the internal reports in `output_safe/` are written in Chinese; the registered protocols are in English, and the paper's Supplementary File 2 gives the complete deviation log in English (section A2).
- The protocols, implementation notes and post hoc analysis plans, including the three registered protocols and the frozen analysis code package uploaded with the version 3.0 registration (`protocol/`, `protocol_frozen_v1.md`).
- The package environment: `renv_v4.lock` (complete lock file, use this one), `renv.lock` (the original lock file, kept unchanged), `renv/` and `.Rprofile`.
- `config.R` exactly as frozen (it contains the authors' local data folders) and `config_template.R` with placeholder paths (see Setting up).
- Aggregate result tables: `manuscript/tables_v4/Table1.md` (Table 1), `manuscript/flow_counts.md` (discovery-cohort flow counts), `manuscript/figures_v4/figure_sources.md` (sources of Figures 1–4 of draft v4), `output_safe/V2_moduleE_results_E3.csv` and `output_safe/U9_tables/V2_moduleF_*.csv` (registered version 2.0, Modules E and F).
- Aggregate input for Figure 1: `output_safe/C0b_exposure_r3.md` (flow of the confirmation cohort; an internal report written in Chinese) and `output_safe/vitaldb_flow_primary.csv` (flow of the VitalDB cohort: steps and remaining cases), both read by `R/U29d_figures.R`.
- **No data.** The repository contains no patient data and no row-level output. Intermediate files (`derived_local/`), internal reports and all data files are excluded. The complete aggregate results are given in the Supplementary Material of the paper.

## Data access

- **MOVER** (Medical Informatics Operating Room Vitals and Events Repository; University of California, Irvine; Samad et al., JAMIA Open 2023;6(4):ooad084). Access requires signing the MOVER data use agreement (https://doi.org/10.24432/C5VS5G). The analyses use the EPIC EMR tables and the cleaned EPIC flowsheets; the SIS subset and waveform files are not used. The code does not read the file that maps medical record numbers to patient identifiers. The data may not be redistributed.
- **VitalDB** (Lee and Jung, VitalDB version 1.0.0, PhysioNet, doi:10.13026/czw8-9p62; Lee et al., Sci Data 2022;9:279). The analyses use the clinical data file and intraoperative blood-pressure tracks (`U_vitaldb_prep.R` and the `U9b_T8a_vitaldb_*` scripts). The clinical data were obtained from PhysioNet (version 1.0.0, CC BY 4.0) and the blood-pressure tracks from the open VitalDB API (api.vitaldb.net), both used under their published terms.

## Setting up

1. Install R 4.6.1 and restore the packages with `renv::restore(lockfile = "renv_v4.lock")`. `renv_v4.lock` lists 139 packages: the 130 packages of the original `renv.lock` with identical versions, plus askpass, formula.tools, logistf, operator.tools, pdftools, png, qpdf and sys, and mgcv (a recommended package shipped with R).
2. Copy `config_template.R` to `config.R` (replacing the frozen copy, or keep the frozen copy aside) and set `DATA_DIR` to the folder with the unpacked MOVER files and `VITALDB_DIR` to the VitalDB folder. Everything else in the template is identical to the frozen `config.R`: the output folders (`OUT_DIR = "output_safe"` for aggregate output; `LOCAL_DIR = "derived_local"` for row-level intermediate files, which must never be shared), the small-cell threshold (`MIN_CELL = 11`) and the helper functions used by all scripts.
3. Run scripts from the repository root with `Rscript <script>`; every script sources `config.R`. The PowerShell and bash wrappers call R at `C:\Program Files\R\R-4.6.1\bin\Rscript.exe`; adjust that path if R is installed elsewhere.
4. Scripts that analyse real outcomes run only when the environment variable `U_REAL_OUTCOME` holds the gate value written in the code. This value was a procedural safeguard set only after the corresponding registration (Supplement S2 of the paper); it is not a secret and is also stated in the registered protocols.

Some files frozen with the registered analysis contain absolute paths on the first author's computer (for example C:/mover/...). They are kept unchanged so that they match the registered code package; set the paths in config.R before running the code.

## Structure

| Location | Contents |
|---|---|
| repository root | Discovery analysis (`01`–`08`), pre-submission review (`R2`–`R15`), supplementary modules of versions 1.1 and 2.0 (`U1`–`U18`, `U_*`), the exposure engine (`R_exposure_engine.R`), integrity checks (`99_verify.R`), `config.R`, `config_template.R` |
| `R/` | Post hoc sets (`U23`–`U26`), confirmation population (`UC0*`), power simulations (`U27*`), the frozen version 3.0 analysis code (`U28_*`), real runs and reports (`U29*`), manuscript assembly and checks (`U19`–`U25*`) |
| `tests/` | Unit tests |
| `reproduce/` | One-command re-run of the registered analyses and the later post hoc analyses from a fresh clone, with a PASS/FAIL hash comparison |
| `protocol/` | Registered protocols, implementation notes, post hoc plans and the registration copy with the frozen code package; `protocol/external/` holds the source record (address and SHA-256) and an itemised summary of the 2020 public MPOG specification, not the source PDF itself |
| `renv_v4.lock`, `renv.lock`, `renv/`, `.Rprofile` | Package environment |
| `manuscript/`, `output_safe/` | Aggregate result tables and the Figure 1 input only (see Contents) |

## Stages, run order and tags

Tags refer to the authors' development repository, whose history is not published here (commits and dates in `TAGS.md`). The sections below were written as the analyses progressed and keep the numbering of figures, tables and supplement sections of the draft current at the time; for example, Figure 4 of earlier drafts is Figure S10.2a of the submitted paper. "Draft v4" in the table below is tag `ms-draft-v4-pre2`, whose Table 1 and Figures 1–4 were regenerated in the clean-environment reproduction (Supplement S2.6 of the paper). The correspondence to the submitted paper is given under Correspondence to the paper.

| Stage | Part of the paper | Scripts, in order | Tags |
|---|---|---|---|
| Discovery analysis (MOVER, 730 patients; protocol committed locally, not registered) | Supplementary Material S4 | `02_feasibility.R` → `03_intraop_bp_exposure.R` → `04_outcomes_covariates.R` → `04a_data_audit.R` → `05e_blood_scan.R` → `05_main_analysis.R real` → `05_main_analysis.R real spec` → `05b_posthoc.R`, `05c_posthoc2.R`, `05d_posthoc3.R` → `07_manuscript_tables.R` → `R2`–`R10` → `R9_spec_curve.R` → `R15_exposure_bins.R` → `06_figures.R` | `v2-post-review-r1` |
| Version 1.1, Modules A–D (registered, osf.io/4dp58) | S5 | `U1`–`U9` scripts, with `U_moduleA_engine.R` and `U_outcome_guard.R` | `u-prereal-freeze-r2` (code freeze), `u-real-r1` (real runs) |
| Version 2.0, Modules E, F, H, I and two sensitivity models (registered, osf.io/dujma) | S5 | `U10`–`U18` scripts; Module E through `U14_double_run.ps1 -Plan U15_moduleE_plan.ps1`; `U12_moduleH.R`; `U12_moduleI.R`; `U13_sensitivity.R`; Module F through `U16_pilot_plan.ps1` and `U18_moduleF_driver.ps1` | `u2-prereal-freeze-r2`, `u2-postreg-fix-r1`, `u2-real-r1`, `u2-sim-r1` |
| Post hoc sets and discovery reference values | S6, S11 | `R/U23_posthoc_clinical.R`, `R/U24_clinical_impact.R`, `R/U24b_explore.R`, `R/U24c_compare.R`, `R/U26_composite.R`, each through its `R/U2*_plan.ps1` and `U14_double_run.ps1` | `u23-real-r1`, `u24-real-r1`, `u24b-real-r1`, `u24c-real-r1`, `u26-real-r1` |
| Confirmation population and power (version 3.0) | Methods; S10 | `R/UC0b3_exposure.R`; `R/U27r2_run.R` → `R/U27r2_report.R` | `c0b-exposure-r3`, `u27-power-r2` |
| Confirmation analyses (registered version 3.0, osf.io/u49w2) | Results Q1–Q3, Table 2, Figs 2–4; S7–S9 | Frozen code `R/U28_*`; real runs in the order `R/U28_m.R R0`, `C`, `VDB` → `R/U28_m6.R` → `R/U28_c1.R` → `R/U28_l.R C`, `R0`, `VDB` (two independent runs, `R/U29_real.sh`); report `R/U29_report.R`; checks `R/U29b_checks.R`; bootstrap diagnosis `R/U29c_lboot_diag.R` | `v3-prereal-freeze-r2` (frozen code), `v3-registered`, `v3-real-r1` (results), `u29b-checks-r1`, `u29c-diag-r1` |
| Table 1 and Figures 1–4 | Table 1, Figs 1–4 | `R/U25d_table1.R` (builds on `R/U25c_table1.R`); `R/U29d_figures.R` (builds on `R/U25b_figures.R` and `R/U25d_figures.R`; reads the VitalDB flow from `output_safe/vitaldb_flow_primary.csv`; PDF with embedded fonts and 500-dpi TIFF) | `ms-draft-v4-pre2` (draft v4) |
| Post hoc analyses after the registered runs | S9–S12 | `R/U29d_lboot_sens.R` (bootstrap sensitivity of Module L); `R/U30_aggregation.R` (decomposition of the aggregation effect); `R/U31F_run.R` (robustness check against an unverified description of the BP-03 exclusions); `R/U32_poststrobe.R` (unadjusted estimates and length of stay); each with two independent runs and a finalize script | `u29d-r1`, `u30-r1`, `u31f-r1`, `u32-r1` |
| Independent re-run | — | `reproduce/U32_reproduce_all.sh` (clone from the bundle, restore `renv_v4.lock`, re-run every tag above, compare the MD5 of every result file with the original run) | `ms-draft-v4-pre2` (draft v4) |
| Post hoc check against the 2020 public BP-03 specification | S11.4 | `R/U33_run.R` (two independent runs) and `R/U33_finalize.R`; `R/U33_vdb_scan.R` (checks that no VitalDB case-level identifiers appear in the public materials) | `u33-r1` (not yet included in `reproduce/`) |
| Post hoc description of indeterminate classifications and intervals between readings | S11.5 | `R/U34_run.R` (two independent runs) and `R/U34_finalize.R` | `u34-r1` (not yet included in `reproduce/`) |
| Post hoc database-wide pass rates by implementation | S11.6 | `R/U35_run.R` (two independent runs, in blocks with completion markers) and `R/U35_finalize.R` | `u35-r1` (not yet included in `reproduce/`) |

| Tag | Commit | Date |
|---|---|---|
| `v2-post-review-r1` | bf49b04 | 2026-10-10 |
| `u-prereal-freeze-r2` | 5fcf9e0 | 2026-10-11 |
| `u-real-r1` | 3c5f9fc | 2026-10-11 |
| `u2-prereal-freeze-r2` | 18e2013 | 2026-10-14 |
| `u2-postreg-fix-r1` | 49afa90 | 2026-10-14 |
| `u2-real-r1` | eef5baf | 2026-10-14 |
| `u2-sim-r1` | d3e33c7 | 2026-10-16 |
| `u23-real-r1` | fb791fa | 2026-10-20 |
| `u24-real-r1` | 8da08b3 | 2026-10-20 |
| `u24b-real-r1` | a2b4c34 | 2026-10-20 |
| `u24c-real-r1` | c0bb46a | 2026-10-21 |
| `u26-real-r1` | 90ca542 | 2026-10-21 |
| `c0b-exposure-r3` | d84af83 | 2026-10-21 |
| `u27-power-r2` | ee9c6b1 | 2026-10-22 |
| `v3-prereal-freeze-r2` | 597159d | 2026-10-22 |
| `v3-registered` | a87dad1 | 2026-10-23 |
| `v3-real-r1` | 0ccd810 | 2026-10-23 |
| `u29b-checks-r1` | 04438fc | 2026-10-23 |
| `u29c-diag-r1` | 9998cd5 | 2026-10-23 |
| `u29d-r1` | fda48ba | 2026-10-24 |
| `u30-r1` | 9cf7cb0 | 2026-10-24 |
| `u31f-r1` | 7d562f5 | 2026-10-24 |
| `u32-r1` | 39bca37 | 2026-10-24 |
| `u33-r1` | aa9fef1 | 2026-10-24 |
| `u34-r1` | a474cc8 | 2026-10-25 |
| `u35-r1` | 9ee581e | 2026-10-25 |
| `u69-release-r7` | 200c72e | 2026-11-07 |

## Tables and figures

Every number in the tables and figures is read by script from the result files of a tagged run; nothing is typed in by hand. Draft v8c of the manuscript (tag `ms-draft-v8c-pre`).

| Item | Script | Results read (tag) |
|---|---|---|
| Table 1 | `R/U25b_table1.R` (counts), with the later layout steps `R/U25c_table1.R`, `R/U25f_table1.R`, `R/U25g_table1.R`, `R/U36_table1.R` and `R/U38_table1.R` | `v3-real-r1` (module M per-case files and C1 estimates; module L descriptions), `c0b-exposure-r3` (confirmation-cohort covariates), `u32-r1` (postoperative stay) |
| Table 2 | Numbers written in the manuscript text; checked against the result files by `R/U38_number_check.R` | `v3-real-r1` (module M items 1–6) |
| Figure 1 | `R/U38_figures.R` (built on `R/U25b_figures.R`, `R/U25e_figures.R` and `R/U36_figures.R`) | dates of git tags and of the deviation log; population flow counts (`c0b-exposure-r3`, `manuscript/flow_counts.md`, VitalDB cohort report) |
| Figure 2 | `R/U38_figures.R` with `R/U38_figures_new.R` | `v3-real-r1` (module M item 4); `u35-r1` (Table B of the database-wide pass rates) |
| Figure 3 | `R/U38_figures.R` with `R/U38_figures_new.R` | `v3-real-r1` (module L) |
| Figure 4 | `R/U38_figures.R` | `v3-real-r1` (C1 estimates); discovery-cohort references from the protocol table (`u26-real-r1`) |
| Supplementary Figures S10.5a, S11.1a, S11.6a, S12.1a | `R/U38_figures.R` | `v3-real-r1`; `u35-r1` |

The result files read for each figure are listed in `manuscript/figures_v8c/figure_sources.md`. All numbers in the main text are matched to a result file by `R/U38_number_check.R` (report V8c).

## Synthetic example

`examples/synthetic_bp/` runs the exposure engine, the approximation of the published specification and the classification by H and U on six made-up cases, and checks every result against hand-worked values. It needs no data: `Rscript examples/synthetic_bp/U38c_run_example.R` from the repository root (see the README in that folder).

## Post-registration correction and post hoc analyses after draft v8c (U42–U44)

Exposure data only; no outcome data are read by U43 or U44. Results are reported in the Supplementary Material; this README gives methods and run instructions only.

| Stage | What it does | Scripts | Tags |
|---|---|---|---|
| Correction of `m_segments_d3` (U42; plan `protocol/U42_plan.md`) | Corrects the carry-forward of cuff values in the last minute of a valid five-minute median window: a cuff value is not carried forward when that whole minute is covered by a valid median that is higher than it. Only the five-minute-median combinations of Module M and the post hoc analyses built on them are affected; the frozen version remains at tag `v3-prereal-freeze-r2`. | `R/U28_lib_m.R` (corrected function), `R/U42_*`; check V42 in `99_verify.R` | `u42-d3fix-code-r1` (corrected code), `u42-d3fix-r1` (reruns) |
| Data feasibility inventory (U43; plan `protocol/U43_plan.md`) | Counts from exposure data: arterial-line records with full reference coverage, window lengths, and recording intervals of cuff readings in MOVER patients outside the study cohorts. | `R/U43_feasibility.R`, `R/U43_run.sh` | `u43-r1` |
| Masking stress test (U44, post hoc; plan frozen as `protocol/U44_plan.md`; presentation commitment `protocol/U44_presentation_commitment.md`, both committed before any result) | Applies masks, including cuff recording times taken from other MOVER patients, to reconstructed arterial reference records; reruns the specification algorithm on the arterial source alone with carry-forward limits of 1–15 minutes; compares the masked three-state classification with the reference. Masks are generated in batches of 50 cases with checkpoints and stored as tables; all carry-forward limits read the same masks. | Library `R/U44_lib.R`; driver `R/U44_run.R` with `R/U44_report.R` and `R/U44_finalize.R`; background driver `R/U44_run.sh`; synthetic tests `tests/test_U44.R`, `tests/smoke_U44_report.R` | `u44-code-dev-r1`, `u44-devrun-r1`, `u44-plan-r1`, `u44-present-r1`, `u44-prereal-r1`, `u44-r1` |

**Running U44.**

- Synthetic tests (no data needed): `Rscript --vanilla tests/test_U44.R out.md`. In the development repository the frozen timing functions are exported from tag `u42-d3fix-code-r1` with `git show`; in this package (no git history) set `U44_FROZEN_LOCAL=1`, so that the copies of `R_exposure_engine.R`, `U_moduleA_engine.R` and `R/U28_lib_m.R` in the package (identical to that tag) are used: `U44_FROZEN_LOCAL=1 Rscript --vanilla tests/test_U44.R out.md`. Two independent runs give byte-identical output.
- With data access: `bash R/U44_run.sh precheck` (development-set checks: batched and unbatched runs must be byte-identical), then `bash R/U44_run.sh formal` (two independent runs, then `R/U44_finalize.R` compares them and writes the report). Adapt the project and R paths at the top of `R/U44_run.sh`.
- The runs stop without reporting results if, under a 1-minute carry-forward limit, any masked replicate does not contain the reference value; if the unmasked records do not reproduce the reference under limits of 2–15 minutes; if any replicate violates monotonicity across carry-forward limits; if the registered Module M results are not reproduced; or if the two runs differ.

## Manuscript assembly, checks and source map (draft v11b)

The manuscript drafts were assembled and checked by scripts; the wording itself was written separately (see the deviation log). This section lists where each table and figure of the main text and the main numbers of the abstract come from. Result files under `derived_local/` are not in this package (they are produced from row-level data); the scripts that produce them are.

| Item of the main text | Produced by | Result files read |
|---|---|---|
| Table 1 | `R/U25b_table1.R`, then formatting and wording only through `R/U25c_table1.R`, `R/U25d_table1.R`, `R/U25e_table1.R`, `R/U25f_table1.R`, `R/U36_table1.R` and `R/U38_table1.R` | Local analysis datasets of the three cohorts |
| Table 2 | Module M: `R/U28_lib_m.R` and `R/U28_m.R`, run by `R/U29_real.sh` (tag `v3-real-r1`); the five-minute median side rerun after the U42 correction (`R/U42_rerun.sh`) | `M_<cohort>_item1.csv`, `M_<cohort>_item2.csv` |
| Figure 1 | `R/U46_figures.R` (wrapping `R/U38_figures.R` and `R/U36_figures.R`) | Git tags; `deviations.md`; `manuscript/flow_counts.md`; `output_safe/C0b_exposure_r3.md`; `output_safe/vitaldb_flow_primary.csv` |
| Figure 2 | `R/U46_figures.R` | `M_<cohort>_item4.csv` (rerun after U42); table B of the U35 results (`R/U35_run.R`, `R/U35_finalize.R`; rerun after U42) |
| Figure 3 | `R/U46_figures.R` | Module L (`R/U28_lib_l.R`, `R/U28_l.R`; tag `v3-real-r1`): `L_<cohort>_<primary|secondary>_adjusted.csv` |
| Figure 4 | `R/U46_figures.R` | Module C1 (`R/U28_lib_c1.R`, `R/U28_c1.R`; tag `v3-real-r1`): `C1_estimates.csv`, `C1_spec_exposure.csv`; R0 reference values in protocol version 3.0, section 4 |
| Abstract: agreement of specification and engine, effects of aggregation and of source order, indeterminate share | Module M | `M_<cohort>_item1.csv`, `M_<cohort>_item2.csv`, `M_<cohort>_item4.csv` |
| Abstract: keeping one reading every 5 minutes | U30 (`R/U30_aggregation.R`, `R/U30_finalize.R`; rerun after U42) | U30 results |
| Abstract: broader case pools | U35 (`R/U35_run.R`, `R/U35_finalize.R`; rerun after U42) | U35 results |
| Abstract: risk of patients who lost the flag on aggregation | Module L | `L_<cohort>_secondary_adjusted.csv` |
| Abstract: odds ratios and P values of the confirmatory hypotheses | Module C1 | `C1_estimates.csv` |

- **Number check:** every number of the main text is matched to a cell of a result file by `R/U25b_number_check.R` with the lists `R/U46_number_check_list.R`, `R/U48_number_check_list.R`, `R/U49_number_check_list.R` and `R/U50_number_check_list.R` (latest run: `R/U51_number_check.R`). The list gives the result file and cell of each number.
- **Assembly scripts by draft:** `R/U46_*` (draft v9), `R/U48_*` (v9b), `R/U49_*` (v10), `R/U50_*` and `R/U50b_text.R` (v11), `R/U51_*` (v11b). Each wraps the previous version's scripts without editing them.
- **Checklists:** `R/U51_checklists.R` (STROBE and RECORD for draft v11; wraps `R/U48_checklists.R`).

## Post hoc description of indeterminate classifications and draft v16 assembly (U65, R25)

U65 uses exposure data and the non-outcome variables of Table 1 only; no outcome data are read. Results are reported in the Supplementary Material (S11.9); this README gives methods and run instructions only.

| Stage | What it does | Scripts | Tags |
|---|---|---|---|
| Indeterminate classifications (U65, post hoc, descriptive; plan `protocol/U65_plan.md`, committed before running) | Describes indeterminate classifications by their transitions under five-minute median aggregation, by record coverage and by patient, operative and monitoring characteristics, using the corrected per-case Module M results and the exposure data | `R/U65_run.R` (one process per cohort; two independent runs), `R/U65_finalize.R` (compares the two runs and writes the report) | `u65-plan-r1`, `u65-r1` |
| Draft v16 assembly (R25) | Draws the six-panel Figure 3 from the registered Module L results (tag `v3-real-r1`) and checks it against Supplementary Material S12.1; checks the summary tables across cohorts (Supplementary Material S12.0) cell by cell against the Module L result files | `R/U66_figure3.R` (wrapping `R/U46_figures.R`), `R/U66_figure3_check.R`, `R/U66_s12_0_cells.R`, `R/U66_s12_0_check.R`; the other `R/U66_*` scripts assemble and check the manuscript files of draft v16 | `u69-release-r7` |

- **Running U65** (data access needed): `U65_OUT=derived_local/U65/run1 Rscript R/U65_run.R <R0|C|VDB>`, one process per cohort, and again with `derived_local/U65/run2`; then `Rscript --vanilla R/U65_finalize.R` compares the two runs and writes the report. Adapt the project and R paths to the local setup.

## Cases excluded for inadequate blood-pressure data, test cases with expected values, and draft v17 assembly (U67, U68, R26)

U67 uses exposure data and the non-outcome variables of Table 1 only; no outcome data are read. U68 uses synthetic data only. Results are reported in the Supplementary Material (S11.10 and S2.8); this README gives methods and run instructions only.

| Stage | What it does | Scripts | Tags |
|---|---|---|---|
| Cases excluded for inadequate blood-pressure data (U67, post hoc, descriptive; plan `protocol/U67_plan.md`, committed before running) | Rebuilds each cohort's selection to the step that requires adequate blood-pressure data, counts the excluded cases by reason, classifies all cases at this step with the frozen Module M functions and compares excluded and included cases on non-outcome variables | `R/U67_run.R`, `R/U67_finalize.R`, `manuscript/_u67_build/U67_run.sh` | `u67-plan-r1`, `u67-r1` |
| Test cases with expected values derived from the written rules (U68, method check, synthetic data only; plan `protocol/U68_plan.md`, committed before the code was written) | Runs the frozen exposure, outcome, covariate and statistical functions on synthetic test cases twice; compares the program values, committed before the sealed expected values were opened, with the expected values; exports the values plotted in Figures 1–4 | `R/U68_run_A.R`, `R/U68_run_B.R`, `R/U68_run_C.R`, `R/U68_finalize.R`, `R/U68_compare.R`, `R/U68_figure_data.R`, `manuscript/_u68_build/U68_run.sh` | `u68-plan-r1`, `u68-program-r1`, `u68-r1` |
| Draft v17 assembly (R26) | Assembles the main text, Supplementary Material and online archive of draft v17; adds the excluded counts to the blood-pressure boxes of Figure 1B; checks the assembly | `R/U69_*.R`, `R/U69_*.ps1` | `ms-draft-v17-pre` |

- **Running U67** (data access needed): `U67_OUT=derived_local/U67/run1 Rscript R/U67_run.R <R0|VDB|C>`, one process per cohort, and again with `derived_local/U67/run2`; then `Rscript --vanilla R/U67_finalize.R` compares the two runs and writes the report. Adapt the project and R paths to the local installation.
- **Running U68** (no patient data needed; development repository only): `Rscript R/U68_run_<A|B|C>.R derived_local/U68/run1` and again with `run2`, then `Rscript --vanilla R/U68_finalize.R` and `Rscript --vanilla R/U68_compare.R`. These scripts do not run in this copy: the run scripts check the frozen files against their git tags and source `config.R` (which requires the project's renv library and data folder), and `R/U68_compare.R` reads the sealed archive of expected values, which is not included. The files they used and wrote are included: the synthetic inputs are in `manuscript/v4_input/U68_cases/`; the expected values, their derivations and the check scripts are in `manuscript/v4_input/U68_expected/`. The two archives were `U68_cases.zip` (MD5 2cf385e4c3500efbc3f7daf65c3fca6c) and `U68_expected_sealed.zip` (MD5 1949fd8544c879c3e8cbd0037e16b305); the expected values were opened only after the program results had been committed (tag `u68-program-r1`). Program results and the comparison are in `output_safe/U68/`, `output_safe/U68_runs_compare.md`, `output_safe/U68_comparison.md` and `output_safe/U68_comparison_rows.csv`; the values plotted in Figures 1–4 are in `manuscript/_supp_parts/U68_figure_data/`.

## Hand calculation by the first author, targeted check of study records, and draft v18 assembly (U68b, U71, R30)

U68b uses synthetic data only. U71 was planned as a comparison of the first author's recomputation of six study cases from the raw database records with sealed program values. The cases were selected and the program values sealed, but the first author did not complete the recomputation before submission, so no comparison was made and the paper reports no U71 result; its case keys, times and sealed values are not included in this repository. The U68b results are reported in the paper's Supplement S2.8; this README gives methods and run instructions only.

| Stage | What it does | Scripts | Tags |
|---|---|---|---|
| Hand calculation by the first author (U68b, method check, synthetic data only; plan `protocol/U68b_plan.md`, committed before the code was written) | The first author calculated three new synthetic exposure cases by hand; the record was committed before the frozen functions were run twice; the program values, committed before the sealed expected values were opened, were compared with the expected values and with the first author's record | `R/U68b_run_A.R`, `R/U68b_finalize.R`, `R/U68b_compare.R`, `manuscript/_u68b_build/U68b_run.sh` | `u68b-plan-r1`, `u68b-author-r1`, `u68b-program-r1`, `u68b-r1` |
| Targeted check of study records (U71; plan `protocol/U71_plan.md` with three addenda, committed before the first author's record was fixed) | Selects six study cases within strata, seals the program values for them, and checks the plan and the frozen code before the comparison | `R/U71_select.R`, `R/U71_program_values.R`, `R/U71_r27b_precheck.R`, `R/U71_r27e_precheck.R`, `R/U71_r27f_precheck.R`, `R/U71_s14_counts.R` | `u71-plan-r1`, `u71-select-r1`, `u71-sealed-r1`, `u71-plan-add1` to `u71-plan-add3` |
| Draft v18 assembly (R30) | Assembles and checks the main text, figures, Supplementary Digital Content, online archive and reporting checklists of draft v18, and prepares this clean copy | `R/U72_*.R`, `R/U72_*.ps1` | see `TAGS.md` |

- **Running U68b** (no patient data needed; development repository only): `Rscript R/U68b_run_A.R derived_local/U68b/run1` and again with `run2`, then `Rscript --vanilla R/U68b_finalize.R` and `Rscript --vanilla R/U68b_compare.R`. The synthetic inputs are in `manuscript/v4_input/U68b_cases/`; the expected values and their derivation are in `manuscript/v4_input/U68b_expected/`. As for U68, these scripts do not run in this copy; the comparison is in `output_safe/U68b_comparison.md`, and the program outputs (`output_safe/U68b/`) are not included.

protocol/U68b_author_record.md is a byte-identical copy of the first author's hand-calculation record for the synthetic U68b cases (originally manuscript/v4_input/U68b_作者手算_完成.md at tag u68b-author-r1; in Chinese). output_safe/U68b_comparison.md compares the program output with the sealed rule-derived expected values; this copy was regenerated after tag u68b-r1 (commit 2fe3be1, 8 November 2026) only to note the adjudication (a) on the one row that differed, in that row and in the column list of the row table, with no value changed.
tests/archive/test_F19_f19-a-r1.R is a byte-identical copy of tests/test_F19.R at tag f19-a-r1 (Part A of the F19 post hoc step), kept so that the tests of that step can be rerun in the development repository (both versions read `R/U28_lib_m.R` at tag `v3-real-r1` with `git show`, so they do not run in this copy); tests/test_F19.R is the version from tag f19-code-r1 on.

## Confidence intervals added before submission (F19, post hoc)

Plan `protocol/F19_plan.md` (tag `f19-plan-r1`, committed before the code was written); scripts `R/F19_lib.R`, `R/F19_partA.R`, `R/F19_spline_ci.R`, `R/F19_finalize_B.R`, `R/F19_run_real.sh` and `R/F19_bundle.sh`; test `tests/test_F19.R` (development repository only, see above); summary reports in `output_safe/F19/` (MOVER counts of 1 to 10 shown as <11). They compute the confidence intervals added before submission (Supplement S2.10): intervals for kappa and for the order of combining sources from exposure data only (tag `f19-a-r1`), and the intervals and test of nonlinearity of the registered spline models (tags `f19-code-r1` and `f19-real-r1`).

## Correspondence to the paper

| Paper | Code |
|---|---|
| Q1: computation rules and determinability (Methods and Results; Table 2; Fig. 2) | Module M of the frozen version 3.0 code (`R/U28_lib_m.R`, `R/U28_m.R`); case pools (U35), masking stress test (U42–U44), indeterminate and excluded cases (U65, U67) |
| Q2: reclassification and outcome (Fig. 3) | Module L of the frozen version 3.0 code (`R/U28_lib_l.R`, `R/U28_l.R`); bootstrap diagnosis and sensitivity (U29c, U29d) |
| Q3: confirmatory hypotheses (Supplement S10) | Module C1 of the frozen version 3.0 code (`R/U28_lib_c1.R`, `R/U28_c1.R`); event count and power simulation (U27) |
| Table 1, Figure 1 | `R/U29d_figures.R` and the scripts of the manuscript assembly of each draft (`R/U46_figures.R`, `R/U69_figure1.R`) |
| Supplement S1–S12 | Section S2 lists the tags and checks; sections S7 and S8 cite the code lines of each definition |

## Registrations

- Version 1.1 (supplementary plan, Modules A–D): https://osf.io/4dp58, registered 11 October 2026.
- Version 2.0 (supplementary plan, Modules E, F, H, I and two sensitivity models): https://osf.io/dujma, registered 14 October 2026.
- Version 3.0 (confirmation protocol, Modules C1, M and L): https://osf.io/u49w2, registered 23 October 2026. The registration includes the frozen analysis code package (`protocol/registration/v3_frozen_analysis_code.zip`, included here unchanged so that its SHA-256 matches the registration).
- All three registrations are public.

## Files not included

The following 6 internal files are left out because they contain the user name or user directory of the authors' computer (as a path, or as a search term in the release-scanning scripts); they are diagnostic or release tooling, not analysis code:

- `R/U25c_env_diag_addendum.R`
- `R/U25c_release_draft.R`
- `R/U25c_release_scan.R`
- `R/U25d_release_draft.R`
- `R/U29_attempts.R`
- `R/U42_u29_attempts_redact.R`
Also not included in this clean copy: the U71 worksheet and all outputs of U71 (the U68b record is included, see above); the internal reports in `output_safe/`, apart from those of the code package r7, `output_safe/U42_impact_counts.md` (cited in Supplement S2.8; counts below 11 suppressed), `output_safe/U68b_comparison.md` and the summary reports of F19 in `output_safe/F19/` (counts of 1 to 10 shown as <11); the manuscript files and the scripts of the final assembly and its checks (`F18_*`, `F21_*`, `F22_*` and `F23_*`); and the instructions for the authors in Chinese (`reproduce/`).

## Small counts

MOVER counts of 1 to 10 that describe outcomes or patient characteristics are not published. The paper shows them as <11, gives survivor denominators as ranges (1,680–1,689 in the confirmation cohort and 720–729 in the discovery cohort) and masks counts from which such a count could be calculated. In this copy the same masked forms replace such numbers in 23 lines of 13 files: expected text and numbers of earlier drafts in assembly and check scripts (`99_verify.R`, `R/U25e_s7_definitions.R`, `R/U36_table1.R`, `R/U48_number_check_list.R`, `R/U62_outputsafe_inventory.R`, `R/U66_number_check_list.R`, `R/U66_s12_0_check.R`, `R/U69_number_check_list.R` and `R/U72_number_check_list.R`), the aggregate tables `manuscript/tables_v4/Table1.md` and `manuscript/flow_counts.md`, and the plotted data of Figure 3, panels D and E (`manuscript/_supp_parts/U68_figure_data/Figure3_D.csv` and `Figure3_E.csv`), where the event count of the concordantly flagged group is written as masked, as in the Supplementary Digital Content. In `R/U25e_s7_definitions.R` and `R/U62_outputsafe_inventory.R` an exact count was replaced by the range `1680:1689`. These lines therefore differ from the development repository, and the checks that use them no longer match the drafts for which they were written. Numbers already published in the registered protocol (osf.io/u49w2), such as the discovery cohort's non-home discharge of 64 of 729 survivors, are left unchanged in code, tests and protocol copies.

## Licence

**License.** The code in this repository is released under the MIT License (see LICENSE). The repository contains no patient-level data. MOVER and VitalDB data are not included and remain subject to their own data use agreement and published terms.

## Citation

Please cite the paper and the archived version of this code (https://doi.org/10.5281/zenodo.25007104).
