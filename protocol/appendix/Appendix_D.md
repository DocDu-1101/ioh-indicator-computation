# Appendix D. U27 simulation summary (U27 r2, with the r1–r2 comparison)

English summary of `output_safe/U27_power_v2_r2.md` (U27 r2, tag `u27-power-r2`, commit ee9c6b1). The r2 plan and code were committed before r2 was run (tag `u27-power-r2-plan`, commit 68284a7). The first run, U27 r1 (tag `u27-power-r1`, commit 174939a; plan and code a2f7b19, with a later pre-run commit 264665e that changed only result saving and the run driver), is retained. Outcomes were simulated; no real outcome of population C was read.

## What changed between r1 and r2

- **r2 uses the registered procedure grouping in the core set:** gastrointestinal 577 (colorectal, upper gastrointestinal, hepatopancreatobiliary), urological 477 (cystectomy, nephrectomy or nephroureterectomy, prostatectomy), hysterectomy 413, and exenteration, cytoreduction or HIPEC 223. The counts are asserted in the code.
- **r1 used a different grouping:** the four broad categories of the C0b r3 variable `big`: gastrointestinal 577, urological 477, gynaecological 593 and other 43.
- Nothing else changed: scenarios, 1,000 replicates per scenario, seeds, outcome generation, R0 coefficients, the seven procedures and the selection rule.
- The grouping enters only the core set, that is, CH3a and CH3b when an outcome has 45–199 events, and the exploratory Firth estimate when an outcome is skipped. The full set uses the eight procedure groups. Event counts and all results of CH1 and CH2 were identical between r1 and r2 in all 13,000 replicates; only CH3a and CH3b changed.

## Data and generation

- Population C exposures and covariates (n = 1,690; tag c0b-exposure-r3).
- Covariate effects for the covariates shared with R0 (age, sex, ASA class, approach, log case duration, hypertension, diabetes, chronic kidney disease, anaemia) were taken from R0 models refitted for this purpose (post hoc), whose exposure ORs reproduced the reported values: O1 primary full model 1.10 (1.04–1.17); O2 non-home discharge, R0 classification, full model 1.12 (1.05–1.20); O3 return to the operating room, Firth 1.14 (1.04–1.23). Any malignancy, non-elective status and procedure group had no effect on O2 and O3.
- O1: one intercept per procedure group (eight groups), solved so that the expected O1 proportion in each group was 25%. O2 and O3: one common intercept, solved so that the expected marginal proportion equalled the target rate. Deaths were not simulated, so all 1,690 patients counted for O2.
- Outcomes were correlated through a shared patient-level latent normal variable (Gaussian copula); the pairwise latent correlation was 0.2 in the primary scenario.
- Seeds: scenario s (1–13), replicate r: `set.seed(27000000 + 10000 × s + r)`. 1,000 replicates per scenario.
- Reproducibility: in r2, the 1,000 replicates of the primary scenario were run a second time with the same seeds and agreed exactly, column by column. (In r1, the whole run was repeated and all 13,000 replicates agreed exactly.)

## Scenarios

Primary: OR 1.08 per 10 minutes for O1, O2 and O3 (no additional step at 15 minutes); O2 5.3% and O3 3.5%; correlation 0.2. Sensitivity scenarios changed one feature at a time: OR 1.05 or 1.10; O2 and O3 at 0.75, 1 or 1.25 times the R0 rates (non-home 64/729, return to the operating room 29/730); correlation 0 or 0.4; a pure step at 15 minutes (OR 1.3 or 1.5) with no continuous effect; and three null or partial-null scenarios.

## Analysis in each replicate

CH1 (O1, full set, logistic, Wald); CH2 (likelihood-ratio test of linear minutes added to the ≥15-minute indicator and the full set); CH3a (O2, logistic, Wald); CH3b (O3, Firth, profile penalised likelihood). Adjustment sets were chosen from the simulated event counts (≥200 full set; 45–199 core set; <45 skipped, with an exploratory Firth estimate). Logistic models that failed the v1.1 rule or the v2.0 stability check fell back to Firth; Firth failures entered as tested and not confirmed. Seven procedures were compared on the same replicates: the six fixed sequences with CH1 first, and CH1 as gatekeeper followed by Holm.

## Results (r2) and comparison with r1

Primary scenario (1,000 replicates; Monte Carlo SE ≤ 1.6 percentage points):

| | CH1 | CH2 | CH3a | CH3b |
|---|---|---|---|---|
| Stand-alone power (P < 0.05 and OR > 1), r1 | 85.0% | 67.4% | 70.3% | 67.9% |
| Stand-alone power, r2 | 85.0% | 67.4% | 71.4% | 69.5% |
| Confirmation under CH1 gatekeeper + Holm, r1 | 85.0% | 58.5% | 53.9% | 50.2% |
| Confirmation under CH1 gatekeeper + Holm, r2 | 85.0% | 59.0% | 55.2% | 51.8% |

| Quantity | r1 | r2 |
|---|---|---|
| Expected number confirmed, primary scenario, CH1 gatekeeper + Holm | 2.476 | 2.510 |
| Expected number confirmed, primary scenario, six fixed sequences | 2.170–2.272 | 2.211–2.296 |
| Probability of falsely confirming at least one true-null hypothesis, all seven procedures, five null, partial-null and step-only scenarios | 0.016–0.038 | 0.017–0.041 |
| Largest of these probabilities per procedure | 0.029–0.038 | 0.030–0.041 |
| The same probability under CH1 gatekeeper + Holm | 0.020–0.033 | 0.021–0.033 |
| Eligible procedures (threshold 0.05 + 2 Monte Carlo SE = 0.0638 in every one of the five scenarios) | all seven | all seven |
| Selected procedure | CH1 gatekeeper + Holm (no tie) | CH1 gatekeeper + Holm (no tie) |

- Selection rule (fixed before the r1 simulation and unchanged in r2): among eligible procedures, the largest expected number confirmed in the primary scenario; ties within 0.02 resolved in a pre-specified order. **Selected in both runs: CH1 as gatekeeper, then Holm.**
- Type I error of CH2 under the pure-step mechanism (identical in r1 and r2): 3.1% (step OR 1.3) and 2.8% (step OR 1.5) for directional confirmation (6.0% two-sided).
- Expected number confirmed under the selected procedure, r2: 0.96 (OR 1.05) to 3.39 (OR 1.10), and 2.41 to 2.76 when only the event rates or the outcome correlation changed (r1: 0.95 to 3.37, and 2.37 to 2.73).
- O2 used the core set in all primary-scenario replicates; O3 used the core set in 97.0% and was skipped in 3.0% (18.5% at 0.75 times the R0 rate). These proportions are identical in r1 and r2, because the event counts are identical.
- No logistic or Firth model failed in any of the 13,000 replicates of r2 (nor of r1).
- The record kept for the earlier rule: the stand-alone power of CH2 in the primary scenario was 67.4%, below 80%.
