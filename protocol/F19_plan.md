# F19 post hoc plan: bootstrap intervals for agreement statistics, and completion of registered secondary analysis 2

- Version 1, 7 December 2026 (Asia/Taipei). Written by Claude (project supervision) after the first author decided, on 7 December 2026, to adopt the pre-submission review recommendations D2 and D3 and to run one further computation before final assembly.
- Status: **post hoc**. Proposed after all registered results and all earlier post hoc results were known. This file is committed unchanged as `protocol/F19_plan.md` (tag `f19-plan-r1`) before any code for it is written or run.
- Nothing in this plan tests a registered hypothesis, uses an outcome that has not already been analyzed, or introduces a new population, exposure definition, covariate or model.

## 1. Purpose

1. **Part A (exposure and covariate data only; no outcome is read).**
   - Add patient-level bootstrap 95% confidence intervals (CIs) to the 12 Cohen's kappa values shown in Table 2 of the main text.
   - Add a 95% CI to the difference in flagged proportion between the two source-combination orders of the specification approximation (6 estimates now shown without a CI).
   - Count two covariates of Table 1 (malignancy and non-elective status) where an existing derived variable allows it.
2. **Part B (outcome data; run started by the first author).** Registered secondary analysis 2 (protocol version 3.0, §6, item 2: restricted cubic spline models for O1, O2 and O4 with knots at 1, 15 and 73.9 minutes and the adjustment sets of the main analysis) was reported with odds ratios (ORs) at 15, 30 and 60 minutes against 0 minutes and an overall P value, without CIs. Part B adds:
   - Wald 95% CIs for these ORs;
   - one test of non-linearity per model.

## 2. Part A

### A1. Kappa intervals (12 values)

| Row | Source of the published value | Subset | Cohorts |
|---|---|---|---|
| K1 | Module M, Item 1: engine >15 vs specification >15 | All cases | Discovery, confirmation, VitalDB |
| K2 | Module M, Item 1: engine ≥15 vs specification ≥15 (sensitivity) | All cases | Discovery, confirmation, VitalDB |
| K3 | U33 variant G3 (G1 + G2; 2020 public rules), Item 1: engine >15 vs specification >15 | All cases | Discovery, confirmation, VitalDB |
| K4 | Module M, Item 2: specification at full resolution vs five-minute medians, start at minute 0 (after correction u42-d3fix-r1) | Arterial-line cases | Discovery, confirmation, VitalDB |

Method:

1. For each row, regenerate the 2,000 patient-level resamples that produced the published net-difference CI of the same row, using the frozen code that produced it and its original random-number settings.
2. **Reproduction requirement.** The regenerated lower and upper limits of the net difference must equal the values stored in the frozen output files to full stored precision. If they do not, that row is not computed further and the discrepancy is reported. No other seed or resampling scheme is tried without a written decision.
3. In each resample, compute kappa with the same function that produced the published point estimate. The point estimate must equal the published kappa.
4. The 95% CI is the percentile interval over the 2,000 resamples, with the same quantile type as the published net-difference CI.
5. If kappa is undefined in any resample (expected agreement equal to 1), the row stops and the number of such resamples is reported.

### A2. Difference between the two source-combination orders (6 estimates)

- **Contrast:** flagged proportion (>15 minutes) under the specification approximation with each source carried forward first and then the higher value ("other order"), minus that under the specification approximation with sources combined first. Within the same patients, so the comparison is paired.
- **Subsets and cohorts:** all cases and arterial-line cases, in each of the three cohorts.
- **Expected point estimates** (from the frozen counts in Supplement S11.1, Item 1), which must be reproduced exactly:

| Cohort | All cases | Arterial-line cases |
|---|---|---|
| Confirmation | (443 − 488) / 1,690 = −2.66 points | (203 − 248) / 534 = −8.43 points |
| Discovery | (250 − 265) / 730 = −2.05 points | (166 − 181) / 320 = −4.69 points |
| VitalDB | (451 − 475) / 1,363 = −1.76 points | (269 − 293) / 745 = −3.22 points |

- **CI:** the frozen reclassification function of Module M (the one that produced net_diff, net_lo and net_hi in Supplement S11.1), called with reference = sources combined first and comparison = other order, on the frozen per-patient classifications. 2,000 patient-level resamples, percentile interval, resampling within the subset in the same way as the frozen function does for subset rows. The seed is set to 20261207 immediately before each of the 6 comparisons.
- The same call also returns the directional counts (flagged → not flagged, not flagged → flagged) and kappa; these are reported as well.

### A3. Table 1 covariate counts

- **Confirmation cohort:** the number of patients with any malignancy = 1 and with non-elective status = 1 in the covariate data of the full adjustment set. Expected: 830 (the n of subgroup "Malignant indication" in secondary analysis 4) and 48 (main-text limitations). It is also reported whether the variable defining the subgroup "Malignant indication" is the covariate "any malignancy".
- **Discovery cohort:** malignancy is 730 of 730 by selection (verified). Non-elective status is counted only if the frozen function that derives it for the confirmation cohort (protocol version 3.0, Appendix A) can be applied unchanged to the discovery-cohort index operations; otherwise it is reported as not derivable.
- **VitalDB:** a count is reported only for a variable that already exists in the derived VitalDB data and was used in an existing analysis (file and line given). No new variable is defined.
- No count is derived by a new definition. MOVER counts of 1 to 10 are shown as <11.

### A4. Runs

- Synthetic tests first (Section 4).
- Two independent runs in separate R processes; all output files byte-identical (first line may carry a run label only).
- Tag `f19-a-r1` after both runs agree.

## 3. Part B

### B0. Before any outcome is read (code reading only)

From the frozen Module C1 code (`R/U28_lib_c1.R` and the code that calls it at tag `v3-real-r1`), record: the spline basis function and knots; the adjustment set and the analysis population of each of the three models; whether any of them used the Firth fallback; and the type of test that produced `p_overall` (likelihood-ratio or Wald).

### B1. Reproduction (guard)

Refit the three registered spline models with the frozen function, unchanged. Before anything new is written, check that:

- `fit_ok`, `p_overall`, `or15`, `or30` and `or60` equal the frozen outputs to full stored precision (printed values: O1 full 5.50e-06, 1.507, 2.016, 2.656; O2 core 0.006, 1.674, 2.399, 3.318; O4 core 0.033, 1.503, 1.975, 2.420);
- the nested linear model of B3 (same patients, same adjustment set, linear minutes in place of the spline) reproduces the registered OR per 10 minutes and its CI for that outcome and set to full stored precision (printed values: O1 full 1.12 (1.06–1.19); O2 core 1.09 (1.03–1.17); O4 core 1.06 (1.00–1.12)).

If any check fails, the program writes only which check failed and stops; no CI or test result is computed or written.

### B2. Confidence intervals

For x = 15, 30 and 60 minutes: log OR(x vs 0) = (b(x) − b(0))ᵀβ, where b is the frozen spline basis and β the fitted spline coefficients; SE from the fitted model's variance–covariance matrix; 95% Wald CI exp(log OR ± 1.959964 × SE), as for the registered logistic models (protocol version 3.0, §6). If B0 finds that any of the three fits used the Firth fallback, Part B stops for that outcome before fitting and the case is reported.

### B3. Test of non-linearity

One test per model, of the same type as the frozen `p_overall` (recorded in B0): if `p_overall` is a likelihood-ratio test, a 1-df likelihood-ratio test of the spline model against the nested linear model; if it is a Wald test, the 1-df Wald test of the non-linear spline coefficient. No other test is reported.

### B4. Runs

- The program reads outcomes only through the existing outcome gate of the frozen code. The first author starts the real runs; the gate value is never written into any file or given to anyone.
- Two independent runs in separate processes; all output files byte-identical apart from a first-line run label.
- Tag `f19-real-r1` after both runs agree.

### B5. Reporting commitment (made before any result is seen)

- Results go into Supplement S10.3, in the table of secondary analysis 2: or15, or30 and or60 with 95% CIs, and the P value for non-linearity, labeled post hoc, whatever their values.
- P values are descriptive; no threshold is applied and no claim of linearity or non-linearity is based on them.
- The main text reports no Part B number; the Methods sentence on secondary analyses names the splines.
- No further spline analysis (other knots, outcomes, adjustment sets or reference points) will follow.
- Adjusted model sizes and event counts are shown under the same masking as Supplement S10.2 (O2: n 1,680–1,689).

## 4. Synthetic tests (before any real run)

- Kappa on hand-made 2 × 2 tables agrees with hand calculation.
- The resample wrapper reproduces the frozen bootstrap function's limits exactly on synthetic data, and its kappa percentiles agree with a direct computation.
- The paired difference on synthetic flags with known counts agrees with hand calculation.
- The spline contrast CI agrees between two independent computations (matrix algebra, and differences of linear predictions with their covariance).
- The likelihood-ratio statistic equals twice the difference in log-likelihoods, with 1 df.
- Masking turns counts 1–10 into <11 and leaves other counts unchanged.
- Without the gate value, the Part B entry point refuses real mode and writes nothing else.
- All tests pass in two independent processes, with byte-identical output.

## 5. Records

- An entry in the repository's deviation and post hoc log: date, reason (pre-submission review recommendations D2 and D3, 7 December 2026), this plan and its tags, and any change after `f19-plan-r1`.
- Tags: `f19-plan-r1` (this plan), `f19-a-r1` (Part A completed), `f19-code-r1` (Part B code and synthetic tests, before any real run), `f19-real-r1` (Part B real runs completed).
- Supplement S2 will list these tags (written by Claude in the next supplement change list, not by this run).
