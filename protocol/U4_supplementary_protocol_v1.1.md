# Supplementary analysis plan, version 1.1 (11 October 2026)

**Study:** Intraoperative hypotension and prolonged postoperative hospital stay after major gastrointestinal cancer surgery

**Versions:**
- **v1.0** (git commit e147609, 11 October 2026) is kept unchanged.
- **v1.1** resolves the inconsistencies and incomplete definitions listed in `output_safe/U4_protocol_check.md` (A1–A5, B1–B15, C1–C4). It also adds the information that became known while the analyses were being prepared. These preparatory steps involved no outcome data: exposure versions, measurement errors, and precision simulations with simulated outcomes.
- **No real exposure–outcome association from any module below had been computed when v1.1 was written.** The association code had been run only on data with outcomes randomly permuted across patients, with all numerical output masked.

**Purpose:** to fix, before the analyses are run, the definitions and decision rules for the following additions to the completed MOVER analysis (tag `v2-post-review-r1`, called R0):
- (A) a within-patient experiment on blood-pressure measurement processing;
- (B) a replication in an independent public cohort (VitalDB);
- (C, D) prespecified exploratory and bias analyses.

**Status:** written after the R0 results were known. It is a supplementary plan, not an original pre-registration, and it does not change the status of any R0 analysis (pre-specified, secondary or post hoc).

---

## 0. What was already known when this plan was written

This section is disclosed so that readers can judge which decisions could have been influenced by results.

### MOVER (R0)

All R0 results were known. The main ones:
- pre-specified spline overall test P = 0.004;
- secondary linear OR per 10 minutes 1.10 (1.04–1.17);
- all sensitivity, post hoc and specification-curve results in R0.

Measurement-related results already seen:
- arterial-line-only analysis (n = 320; OR 1.09, 1.03–1.16);
- carry-forward limits of 10, 5 and 1 minute;
- monitor chosen at each time point;
- anaesthesia-start-to-end window (OR 1.10, 1.04–1.17);
- arterial–cuff Bland–Altman (7,621 pairs; bias −3.2 mmHg).

MOVER feasibility (U1):
- arterial recording interval median 1 minute;
- intraoperative MAP percentiles P5 = 63 and P10 = 66.3 mmHg.

### VitalDB (no exposure–outcome association seen)

- Whole database: 57 in-hospital deaths among 6,388 cases; distribution of the discharge time `dis` relative to case start (median about 4.6 days, with P5 and P95). This is partial information on length of stay; it was not split by exposure.
- Candidate set: 11 in-hospital deaths; counts of discharge before end of surgery (0 in the final cohorts) and of stays under 1 day.
- Cohort definitions and flow (U2, U3, U3b): primary cohort 1,363 (colorectal 668, gastric 557, pancreatic 138); all five groups 1,619.

### Exposure and covariate distributions (U3b, U3c), no outcome involved

| Cohort | MAP < 65 minutes, median (IQR) | Any MAP < 65 | ≥ 15 minutes | Arterial source |
| --- | --- | --- | --- | --- |
| MOVER, OR window | 9 (2–27) | 79.6% | 38.9% | 43.8% |
| MOVER, anaesthesia window | 9 (2–27) | 79.6% | 39.2% | 43.8% |
| VitalDB primary | 10 (3–22) | 85.3% | 37.5% | 54.7% |
| VitalDB, five groups | 10 (3–23) | 86.7% | 39.3% | 61.8% |

- Exposure distributions by procedure group in both cohorts were also seen.
- Covariates: ASA 3 was 82.1% in MOVER and 6.4% in VitalDB; laparoscopic or robotic surgery 71.8% and 55.9%.

### Module A preparation (U5), no outcome involved

Measurement errors of the degraded versions at phase 0, in minutes with MAP < 65, version minus reference:
- D1 (3-minute sampling) and D2 (5-minute sampling): approximately unbiased (signed error −0.4 to +0.9), with mean absolute error 2.4–6.0.
- D3 (5-minute medians): systematic underestimation, −5.8 in MOVER and −2.5 in VitalDB. 20% (MOVER) and 28% (VitalDB) of patients with reference exposure > 0 had 0 minutes under D3.
- D4 (D3 plus binning): added little to D3.
- The longest continuous episode was overestimated by 1–3 minutes under all degraded versions.
- In VitalDB, D1 at phase 0 showed a higher AUC65 than at other phases, because low values are frequent at the start of arterial monitoring.

Precision simulation (simulated outcomes only):
- expected width of the 95% CI of the ratio of ORs: 0.014–0.031 (MOVER) and 0.014–0.038 (VitalDB);
- no convergence failures.

### Not yet computed anywhere

Any exposure–outcome association using the Module A versions, any VitalDB association, and any Module C or D association.

---

## 1. Objectives

- **A (main addition).** In the same patients, quantify how cumulative time with MAP < 65 mmHg, and its association with prolonged stay, change when blood pressure is recorded less frequently (cuff-like sampling) or processed as in a public de-identified release (5-minute medians, percentile binning).
- **B.** Estimate the same association in an independent cohort (VitalDB, Seoul National University Hospital, 2016–2017) using harmonised definitions, and compare it with MOVER.
- **C (exploratory).** Day-14 outcome; longest continuous episode of MAP < 65 mmHg.
- **D (bias analysis).** Benchmark the E-value against the strength of measured confounders.

---

## 2. Data sources

**MOVER:** the R0 analysis cohort (730 surgeries), unchanged.

**VitalDB:** PhysioNet version 1.0.0 (CC BY 4.0).
- Files used: `clinical_data.csv` and the numeric tracks Solar8000/ART_MBP and Solar8000/NIBP_MBP. `lab_data.csv` is not used; preoperative creatinine and haemoglobin are taken from `clinical_data.csv`.
- Cohort definition:
  - the fixed text whitelist in `U3_whitelist.R` (second round);
  - procedure groups mapped to the five MOVER groups;
  - exclusion of patients with more than one eligible surgery;
  - the R0 blood-pressure source and quality rules (§4.2).

---

## 3. Module A: within-patient measurement-processing experiment

### 3.1 Populations

- **A-MOVER:** R0 surgeries whose blood-pressure source was arterial under the R0 rule (n = 320).
- **A-VitalDB:** VitalDB primary-cohort surgeries whose source was arterial under the same R0 rule (≥ 10 arterial readings in the anaesthesia window), and which met the R0 quality rule (≥ 10 readings and ≥ 50% coverage of the anaesthesia window). n = 745.

### 3.2 Observation window

The Module A window runs from the first to the last valid arterial reading within the operating-room window (MOVER) or the anaesthesia window (VitalDB).
- All versions of a patient are computed on this same window.
- **Measurement-error metrics (§3.5)** are computed on the time observed in both the reference and the version being compared.
- **Association analyses (§3.6)** use each version's own exposure over the Module A window, as an analyst with that kind of data would.

### 3.3 Reference and degraded versions

The artefact range is 20–200 mmHg throughout.

| Version | MOVER | VitalDB |
| --- | --- | --- |
| R-hi (reference, VitalDB only) | — | native ART_MBP (about every 2 s), each value carried forward ≤ 10 s |
| R1 (reference for MOVER; secondary version for VitalDB) | arterial MAP as recorded (1 min), carried forward ≤ 2 min | per-minute median of ART_MBP, carried forward ≤ 2 min |
| D1 | one value every 3 min | same |
| D2 | one value every 5 min | same |
| D3 | median of each 5-min window | same |
| D4 | D3, then binned | same |

How each degraded version is built:
- **D1 and D2.** At each sampling time, the value of R1 in effect at that time is taken. A sampling time in unobserved R1 time produces no value. Each value is carried forward until the next sampling time, at most 3 or 5 minutes.
- **D3.** Each 5-minute window takes the median of the R1 readings in it, and is valid only if R1 observes ≥ 80% of the window. A partial first window follows the same rule.
- **D4.** Each D3 value is replaced by the nearest of 21 bin values: the 2.5th, 5th, 10th, …, 95th and 97.5th percentiles. Values below P2.5 or above P97.5 take those values, and a value exactly at a midpoint goes to the lower bin.
  - Percentiles for MOVER: all intraoperative readings of the R0-selected source within the R0 window, for the 730 surgeries (P5 = 63, P10 = 66.33).
  - Percentiles for VitalDB: per-minute values of the primary cohort (P5 = 62, P10 = 66).
  - This simulates the INSPIRE processing rule; it does not reproduce INSPIRE's actual bin edges.

**Phases.** D1 is built at phases 0–2, and D2, D3 and D4 at phases 0–4; phase 0 is the start of the Module A window. Because low values cluster at the start of arterial monitoring, estimates are summarised over phases rather than at a single phase (§3.6). Phase-specific results are reported in the supplement.

**Optional D5 (sensitivity only):** D1 with cuff-type error added, drawn from the MOVER arterial–cuff paired differences stratified by MAP level.

### 3.4 Exposure metrics

- **Primary:** cumulative minutes with MAP < 65 mmHg.
- **Secondary:** AUC65 (mmHg·min), TWA65 (mmHg), and classification as ≥ 15 versus < 15 minutes.

### 3.5 Measurement-error outcomes (descriptive; already computed at phase 0, to be completed over all phases)

For each version against the reference:
- mean signed error and mean absolute error (patient bootstrap, 2,000 resamples, percentile CI);
- the error distribution;
- the proportion misclassified at ≥ 15 minutes;
- the proportion with reference 0 but version > 0, and the reverse;
- errors by tertile of the reference's observed fraction (equal-sized rank tertiles);
- error of the longest continuous episode.

### 3.6 Association comparison

**Outcome:** the R0 primary outcome (MOVER) or the harmonised outcome in §4.3 (VitalDB).

**Model:** logistic regression with exposure as a linear term per 10 minutes, adjusted for age, ASA class (1–2, 3, 4–5), procedure group, surgical approach and log case duration. The model is identical across versions within a cohort.

**Primary estimand (one per cohort):** the ratio of ORs per 10 minutes for D3 versus the reference (MOVER: D3 vs R1; VitalDB: D3 vs R-hi).
- Computed as the mean over phases 0–4 of the phase-specific log ratio, then exponentiated.
- 95% CI from a paired patient bootstrap: 2,000 resamples, each refitting all versions and phases in the same patients.

**Secondary estimands:**
- the same phase-averaged ratio for D1, D2 and D4, and, in VitalDB, for R1 versus R-hi;
- the OR for ≥ 15 versus < 15 minutes under each version;
- the average standardised risk difference per additional 10 minutes, by g-computation from the linear model. This replaces the v1.0 contrast of 30 versus 0 minutes, which lacks support because fewer than 20 patients with arterial monitoring have 0 minutes under the reference. The decision is based only on the exposure distribution.

**Interpretation rules (fixed now):**
- If the 95% CI of the ratio of ORs excludes 1, processing changed the estimate.
- If the CI includes 1 and lies within 0.95–1.05, the change is negligible.
- Otherwise the result is inconclusive, and no claim of "no effect" is made.

**Failure rule:** bootstrap resamples with non-convergence or separation are counted and reported, with up to 3 refitting attempts for transient software errors. If failures exceed 5%, the analysis is described as unstable, and the model is not changed on the basis of results.

---

## 4. Module B: replication in VitalDB

### 4.1 Populations

- **Primary:** colorectal, gastric and pancreatic groups (n = 1,363; 1,326 after complete-case restriction).
- **Secondary:** all five groups (n = 1,619).
- **Sensitivity populations:**
  - one surgery per patient with multiple surgeries, chosen at random (seed 20261011, as already drawn and recorded in `deviations.md`);
  - adding GIST and neuroendocrine tumours;
  - adding the "sensitivity" diagnosis group;
  - adding gastric wedge and small-bowel resections;
  - excluding emergency operations (`emop`).

The v1.0 sensitivity analysis excluding stays under 1 day is dropped, because no such stays remain in the cohort and that analysis would be identical to the primary.

### 4.2 Exposure

Same engine and rules as R0:
- **Source:** arterial (per-minute medians of ART_MBP) if there are ≥ 10 arterial readings in the window; otherwise cuff (NIBP_MBP, as measurement change-points).
- **Quality rule** (applied after source selection): ≥ 10 readings and ≥ 50% coverage.
- **Processing:** artefact range 20–200 mmHg; carry-forward ≤ 15 minutes; window from anaesthesia start to anaesthesia end.
- About 6% of cuff measurements are estimated to be merged when consecutive values are identical; this is reported as a limitation.

### 4.3 Outcome

**Postoperative stay:**
- VitalDB: (dis − opend) / 86,400 days, starting from the end of surgery.
- MOVER (R0): starts from operating-room exit.
- The difference is minutes to about an hour, and its effect is limited because cut-offs are cohort-specific.

**Prolonged stay:** stay greater than the 75th percentile of the cohort's own procedure group, or in-hospital death.
- Percentiles use R type 7, as in R0.
- Groups with fewer than 30 surgeries are combined into "other", as in R0. In the five-group VitalDB analysis this group contains only the 22 oesophageal resections and is not combined further; its cut-off is reported as unstable.

### 4.4 Covariates

**Each cohort's full model:**
- **VitalDB:**
  - age, sex, ASA class (1–2, 3, 4–5), procedure group, approach (open vs laparoscopic or robotic);
  - log case duration (anaesthesia end − anaesthesia start);
  - hypertension and diabetes (preoperative fields);
  - chronic kidney disease: eGFR < 60 mL/min/1.73 m² (CKD-EPI 2021, preoperative creatinine);
  - anaemia: haemoglobin < 13 g/dL in men or < 12 g/dL in women.
- **MOVER:** as in R0.

**Common minimal model**, used for the cross-cohort comparison: age, sex, ASA class, procedure group, approach, log case duration, hypertension and diabetes, each in the cohort's own definition. CKD and anaemia are omitted because they cannot be defined comparably: MOVER's laboratory values are missing in 83%.

Covariates with ≤ 5% missing data (ASA 1.2% in VitalDB) are handled by complete-case analysis. Multiple imputation (m = 20) is used if any covariate exceeds 5%.

**ASA:** the ASA distributions differ markedly (class 3: 82% in MOVER, 6% in VitalDB), probably reflecting institutional practice. A sensitivity model without ASA is fitted in both cohorts.

### 4.5 Analyses

**Primary analysis:** logistic regression with a restricted cubic spline for the exposure, with knots fixed at the exact MOVER locations (1.00, 15.00 and 73.90 minutes), in the VitalDB full model. The primary inference is the overall Wald test of the exposure terms.

**Secondary analyses:**
- linear OR per 10 minutes;
- spline contrasts 10, 30 and 60 versus 0 minutes, each reported only if ≥ 20 patients have exposure at or above that level.

**Comparison with MOVER:** the ratio of linear ORs per 10 minutes (VitalDB divided by MOVER), in the common minimal model, with MOVER using the anaesthesia window. The CI assumes independence. The same ratio from each cohort's full model is secondary.

**Replication classification (fixed now):**
- (i) same direction and the VitalDB CI excludes 1: consistent;
- (ii) same direction, CI includes 1, upper limit ≥ MOVER point estimate: inconclusive;
- (iii) CI includes 1 and upper limit < MOVER point estimate: not replicated at the MOVER magnitude;
- (iv) opposite direction with CI excluding 1: discordant.

**VitalDB-only adjustment sensitivity analyses:**
- (a) adding preoperative haemoglobin and creatinine as continuous variables;
- (b) adding intraoperative blood loss;
- (c) adding transfusion and vasopressor totals, interpreted as possible mediators or treatment responses.

**Specification curve (secondary):** the R0 dimensions, without the two relative-threshold levels (rel20 and rel30), which need a preoperative baseline MAP that VitalDB does not have. This gives 384 specifications, with 2,000 null replicates (seed 20261009) and the R0 summary statistics. For comparison, the same 384-specification subset is summarised in MOVER from the stored R0 null replicates.

**No pooling** of MOVER and VitalDB data.

---

## 5. Module C: exploratory analyses (supplement only)

**Day-14 outcome:** not discharged alive by postoperative day 14, that is, stay > 14 days or in-hospital death at any time (neither database records the time of death).
- Analysed in both cohorts with the same models as each primary analysis.
- Event counts are reported by procedure group.
- Interpreted only as the status of the index stay.

**Longest continuous episode of MAP < 65 mmHg:** analysed in the Module A populations, using reference versions only, in patients with any exposure.
- Model: cumulative minutes and longest episode (per 5 minutes), plus the Module A covariates.
- Patients whose longest episode is truncated by unobserved time are excluded (37 MOVER, 71 VitalDB).
- Errors under D1–D4 are reported.
- Not presented as a novel contribution.

---

## 6. Module D: E-value benchmarking (MOVER, and VitalDB if B is completed)

For each measured covariate in the primary model (continuous covariates dichotomised at the median), report:
- its association with the exposure (≥ 15 vs < 15 minutes);
- its association with the outcome (adjusted risk ratios);
- the resulting bias factor.

These are shown alongside the E-values of the linear OR per 10 minutes and of the 60-versus-0 contrast. E-values are not interpreted as ruling out confounding.

---

## 7. Reporting, multiplicity and integrity

**Primary estimands:**
- Module A: the phase-averaged ratio of ORs, D3 versus reference, in each cohort.
- Module B: the overall spline test, and the linear-OR ratio from the common minimal model.

There is no adjustment for multiple comparisons. All results are reported regardless of direction or significance.

**Code and outcome protection:** new code uses the `U` prefix. Real outcomes are used only when the environment variable `U_REAL_OUTCOME=YES_AFTER_OSF` is set, which happens after OSF registration. R0 files and results are not modified, and `99_verify.R` checks R0 outputs against the MD5 manifest.

**Deviations:** any change to this plan is recorded in `deviations.md` with the date, the reason, and whether it was made before or after the relevant result was seen.

**Software and seeds:** R 4.6.1 (renv lockfile). Seed 20261009 for all resampling, except the already-drawn random choice in §4.1 (20261011).

**Registration:** this plan is committed to git and registered on OSF by the first author before the real-outcome analyses are run. The registration date and link are reported.
