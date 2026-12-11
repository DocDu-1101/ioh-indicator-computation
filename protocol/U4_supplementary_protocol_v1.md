# Supplementary analysis plan, version 1.0 (11 October 2026)

**Study:** Intraoperative hypotension and prolonged postoperative hospital stay after major gastrointestinal cancer surgery
**Purpose of this document:** to fix, before any of the analyses below are run, the definitions and decision rules for three additions to the completed MOVER analysis (tag `v2-post-review-r1`, called R0): (A) a within-patient experiment on blood-pressure measurement processing, (B) a replication in an independent public cohort (VitalDB), and (C, D) prespecified exploratory and bias analyses.
**Status:** written after the R0 results were known. It is a supplementary plan, not an original pre-registration, and it does not change the identity of any R0 analysis (pre-specified, secondary or post hoc).

---

## 0. What was already known when this plan was written

Disclosed so that readers can judge which decisions could have been influenced by results.

**MOVER (R0, all results known).** Pre-specified spline overall test P = 0.004; secondary linear OR per 10 minutes 1.10 (1.04–1.17); all sensitivity, post hoc and specification-curve results in R0. Measurement-related results already seen: arterial-line-only analysis (n = 320, OR 1.09, 1.03–1.16); carry-forward limits of 10, 5 and 1 minute; monitor chosen at each time point; anaesthesia-start-to-end window (OR 1.10, 1.04–1.17); arterial–cuff Bland–Altman (7,621 pairs, bias −3.2 mmHg). MOVER feasibility (U1): arterial interval median 1 minute; intraoperative MAP percentiles (P5 = 63, P10 = 66.3 mmHg).

**VitalDB (no association seen).** Cohort definitions and flow (U2, U3, U3b): primary cohort 1,363 (colorectal 668, gastric 557, pancreatic 138); all five groups 1,619. Exposure distribution only (median 10 minutes MAP < 65, IQR 3–22; 85.3% any; 37.5% ≥ 15 minutes). Number of in-hospital deaths in the candidate set (11). Count of stays < 1 day. No outcome distribution by exposure, and no model including the outcome, has been computed in VitalDB.

**Not yet computed anywhere:** any exposure–outcome association using the degraded exposure versions of Module A; any VitalDB association; any day-14 or longest-episode association.

---

## 1. Objectives

- **A (main addition).** In the same patients, quantify how the cumulative time with MAP < 65 mmHg, and its association with prolonged stay, change when blood pressure is recorded less frequently (cuff-like sampling) or processed as in a public de-identified release (5-minute medians, percentile binning).
- **B.** Estimate the same association in an independent cohort (VitalDB, Seoul National University Hospital, 2016–2017) using harmonised definitions, and compare with MOVER.
- **C (exploratory).** Day-14 outcome; longest continuous episode of MAP < 65 mmHg.
- **D (bias analysis).** Benchmark the E-value against the strength of measured confounders.

---

## 2. Data sources

- **MOVER:** R0 analysis cohort (730 surgeries), unchanged.
- **VitalDB:** PhysioNet version 1.0.0 (CC BY 4.0): `clinical_data.csv`, `lab_data.csv`, and the numeric tracks Solar8000/ART_MBP and Solar8000/NIBP_MBP. Cohort defined by the fixed text whitelist in `U3_whitelist.R` (second round), the procedure-group mapping to the five MOVER groups, exclusion of patients with more than one eligible surgery, and the R0 blood-pressure quality rule (≥ 10 readings and ≥ 50% coverage).

---

## 3. Module A: within-patient measurement-processing experiment

### 3.1 Populations
- **A-MOVER:** R0 surgeries whose blood-pressure source was arterial (n = 320).
- **A-VitalDB:** VitalDB primary-cohort surgeries with an ART_MBP track that meets the quality rule within the window below.

### 3.2 Observation window
From the first to the last valid arterial reading within the anaesthesia window (VitalDB) or the operating-room window (MOVER). All versions of a patient are computed on this same window, and errors are computed only over time that is observed in both the reference and the version being compared.

### 3.3 Reference and degraded versions
Artefact range 20–200 mmHg throughout.

| Version | MOVER | VitalDB |
| --- | --- | --- |
| R-hi (reference, VitalDB only) | — | native ART_MBP (about every 2 s), each value carried forward ≤ 10 s |
| R1 (reference for MOVER; 1-minute version for VitalDB) | arterial MAP as recorded (1 min), carried forward ≤ 2 min | per-minute median of ART_MBP, carried forward ≤ 2 min |
| D1 | one reading every 3 min (phase 0 = window start) | same, from R1 |
| D2 | one reading every 5 min (phase 0) | same, from R1 |
| D3 | median of each 5-min window aligned to window start; a window is valid only if ≥ 80% of it is observed | same, from R1 |
| D4 | D3, then each value replaced by the nearest 5th-percentile value; values below P2.5 or above P97.5 set to those values | same |

- In D1 and D2, each reading is carried forward until the next reading, at most 3 or 5 minutes respectively.
- D4 percentiles are computed from all intraoperative MAP readings of the cohort's own primary population (MOVER: the 730 R0 surgeries; VitalDB: the 1,363 primary-cohort surgeries). This simulates the INSPIRE processing rule; it does not reproduce INSPIRE's actual bin edges.
- Sensitivity: phases 1–2 (D1) and 1–4 (D2, D3), reported as ranges over phases. No phase is selected as primary on the basis of results.
- **Optional D5 (sensitivity only):** D1 with cuff-type error added, drawn from the MOVER arterial–cuff paired differences stratified by MAP level.

### 3.4 Exposure metrics
- **Primary:** cumulative minutes with MAP < 65 mmHg.
- **Secondary:** AUC65 (mmHg·min), TWA65 (mmHg), and classification as ≥ 15 versus < 15 minutes.

### 3.5 Measurement-error outcomes (descriptive; no outcome data involved)
For each version against the reference:
- mean signed error and mean absolute error (patient bootstrap, 2,000 resamples, percentile CI);
- distribution of errors (median, IQR, P5, P95);
- proportion misclassified at ≥ 15 minutes;
- proportion with reference 0 but version > 0, and the reverse;
- errors by record quality (tertiles of the reference's observed fraction).

### 3.6 Association comparison
- **Outcome:** R0 primary outcome (MOVER) or the harmonised outcome in §4.3 (VitalDB).
- **Model (identical across versions within a cohort):** logistic regression with exposure as a linear term per 10 minutes, adjusted for age, ASA class (1–2, 3, 4–5), procedure group, surgical approach and log case duration. A reduced model is used because events in the arterial subsets are limited.
- **Primary estimand:** difference in log OR per 10 minutes, version minus reference (MOVER: D1–D4 vs R1; VitalDB: R1 and D1–D4 vs R-hi). Reported as the ratio of ORs with a 95% CI from a paired patient bootstrap (2,000 resamples; each resample refits all versions in the same patients).
- **Secondary:** OR for ≥ 15 versus < 15 minutes under each version; standardised risk difference for 30 versus 0 minutes, only if both 0 and 30 minutes have support (≥ 20 patients at or above 30 minutes) under both versions being compared.
- **Interpretation rules (fixed now):**
  - If the 95% CI of the ratio of ORs excludes 1, processing changed the estimate.
  - If it includes 1 and lies within 0.95–1.05, the change is described as negligible.
  - Otherwise the result is described as inconclusive; no claim of "no effect" is made.
- **Precision check before the real analysis:** simulate outcomes from the observed covariates and observed exposure versions under (i) no association and (ii) OR 1.10 per 10 minutes for the reference version, and report the expected CI width of the ratio of ORs. Simulated results are stored separately and not reported as findings.
- **Failure rule:** bootstrap resamples with non-convergence or separation are counted and reported; if they exceed 5%, the analysis is described as unstable and the linear model is not replaced by another model on the basis of results.

---

## 4. Module B: replication in VitalDB

### 4.1 Populations
- **Primary:** colorectal, gastric and pancreatic groups (n = 1,363).
- **Secondary:** all five groups (n = 1,619).
- **Sensitivity populations (each reported):**
  - random single surgery per patient with multiple surgeries (fixed seed);
  - adding GIST and neuroendocrine tumours;
  - adding the "sensitivity" diagnosis group;
  - adding gastric wedge and small-bowel resections;
  - excluding emergency operations (`emop`);
  - excluding postoperative stay < 1 day.

### 4.2 Exposure
Same engine and rules as R0:
- source arterial if ART_MBP meets the quality rule, otherwise cuff (NIBP_MBP);
- arterial values as per-minute medians; cuff values as measurement change-points (about 6% of measurements are estimated to be merged when consecutive values are identical, and this is reported as a limitation);
- artefact range 20–200 mmHg; carry-forward ≤ 15 minutes; anaesthesia start to end as the window.

### 4.3 Outcome
- Postoperative stay = (dis − opend) / 86,400 days.
- **Prolonged stay:** stay greater than the 75th percentile of the cohort's own procedure group (same quantile algorithm as R0), or in-hospital death. Groups with fewer than 30 surgeries are handled as in R0.
- The cut-offs are computed within VitalDB, so the outcome means prolonged relative to the local norm.

### 4.4 Covariates (harmonised)
- age, sex, ASA class (1–2, 3, 4–5), procedure group, approach (open vs laparoscopic/robotic), log case duration (VitalDB: anaesthesia end − anaesthesia start, because operating-room entry and exit are not recorded; MOVER: as in R0);
- hypertension and diabetes (preoperative fields);
- chronic kidney disease: eGFR < 60 mL/min/1.73 m² from preoperative creatinine (CKD-EPI 2021);
- anaemia: haemoglobin < 13 g/dL in men or < 12 g/dL in women.

These definitions differ from MOVER's diagnosis-based ones, which is reported as a limitation. Covariates with ≤ 5% missing are analysed as complete cases; multiple imputation (m = 20) is used if any exceeds 5%.

### 4.5 Analyses
- **Primary:** logistic regression with a restricted cubic spline for the exposure, with knots fixed at the MOVER locations (1, 15 and 74 minutes). Primary inference is the overall Wald test of the exposure terms.
- **Secondary:** linear OR per 10 minutes; spline contrasts 10, 30 and 60 versus 0 minutes, reported only where supported.
- **Comparison with MOVER:** ratio of the linear ORs per 10 minutes (VitalDB / MOVER anaesthesia-window version) with a CI assuming independence.
- **Replication classification (fixed now):**
  - (i) same direction and VitalDB CI excludes 1: consistent;
  - (ii) same direction, CI includes 1 but upper limit ≥ the MOVER point estimate: inconclusive (imprecise);
  - (iii) CI includes 1 and upper limit < the MOVER point estimate: not replicated at the MOVER magnitude;
  - (iv) opposite direction with CI excluding 1: discordant.
- **VitalDB-only adjustment sensitivity analyses** (these variables were unavailable in MOVER):
  - (a) adding preoperative haemoglobin and creatinine as continuous variables;
  - (b) adding intraoperative blood loss;
  - (c) adding transfusion and vasopressor totals, interpreted as possible mediators or treatment responses rather than confounders.
- **Specification curve (secondary):** the R0 specification curve with the same dimensions, applied to VitalDB with 2,000 null replicates (seed 20261009) and the same summary statistics. Dimensions that cannot be applied are listed and dropped, not replaced.
- **No pooling** of MOVER and VitalDB data, and no meta-analysis of two cohorts.

---

## 5. Module C: exploratory analyses (supplement only)

- **Day-14 outcome:** still in hospital on postoperative day 14, or died in hospital before day 14, in both cohorts. Same models as the respective primary analyses. Event counts are reported by procedure group. Interpreted only as status of the index stay; post-discharge events are not available.
- **Longest continuous episode of MAP < 65 mmHg:** in the Module A populations (reference versions only), in patients with any exposure. Model with cumulative minutes and longest episode (per 5 minutes) plus the reduced covariates. Episode boundaries that fall in unobserved time are flagged, and those patients are excluded from this analysis. The error of the longest episode under D1–D4 is also reported. Not presented as a novel contribution.

---

## 6. Module D: E-value benchmarking (MOVER, and VitalDB if B is completed)

For each measured covariate in the primary model:
- its association with the exposure (≥ 15 vs < 15 minutes, as a risk ratio);
- its association with the outcome (risk ratio, adjusted for other covariates);
- the covariate's E-value-scale strength, shown alongside the E-value of the linear OR per 10 minutes and of the 60-versus-0 contrast.

E-values are not interpreted as ruling out confounding.

---

## 7. Reporting, multiplicity and integrity

- Each module has one primary estimand (A: ratio of ORs for D3 vs reference; B: overall spline test and linear OR). No adjustment for multiple comparisons; all results are reported regardless of direction or significance.
- All new code uses the `U` prefix. R0 files and results are not modified, and `99_verify.R` continues to check that R0 results are unchanged.
- Any change to this plan is recorded in `deviations.md` with the date, the reason, and whether it was made before or after the relevant result was seen.
- Software R 4.6.1 (renv lockfile). Seed 20261009 for all resampling.
- This plan is committed to git before any Module A association, Module B association, or Module C/D computation is run, and is registered on OSF by the first author; the registration date is reported.
