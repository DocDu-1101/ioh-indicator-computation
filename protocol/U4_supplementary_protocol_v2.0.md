# Supplementary analysis plan, version 2.0 (12 October 2026)

**Study:** Intraoperative hypotension and prolonged postoperative hospital stay after major gastrointestinal cancer surgery

**Relationship to earlier plans**
- **v1.1** (registered on OSF on 11 October 2026, https://osf.io/4dp58; implementation notes registered with it) is unchanged. All v1.1 analyses (Modules A–D) have been run and reported.
- **v2.0 adds analyses; it does not modify any v1.1 definition, estimand or decision rule.** The R0 analysis (tag `v2-post-review-r1`) and the v1.1 results (tag `u-real-r1`, commits 0b889db and fe48138) are not modified.
- v2.0 was written **after all v1.1 results were known.** §0 lists everything that was known. Analyses in this plan that use real outcomes (Modules E, H and I) have not been run in any form other than masked dry runs with permuted outcomes. Design-stage computations with simulated outcomes are listed in §0.4.

**Purpose**
- **F (primary component).** A plasmode simulation study (ADEMP framework) to identify the conditions under which blood-pressure data processing leaves the estimated association unchanged, the conditions under which it does not, how much it costs in precision, and how often decision rules such as that of Module A give misleading verdicts.
- **H (real outcomes).** Compare how well eight hypotension metrics, corresponding to the Module F mechanisms, fit the association with prolonged stay.
- **I (real outcomes).** Estimate the association within individual tumour types.
- **E (secondary, descriptive).** Extend the Module A comparison from the per-10-minute linear scale to clinically used scales: specific exposure contrasts, absolute risks, and the shape of the dose–response curve.

A full-database real-outcome analysis across all surgical specialties is not performed, because the outcome definition and case mix would be too heterogeneous (clinical author's decision, 12 October 2026).

**Status:** a supplementary, post hoc plan, registered before the analyses it describes are run. It does not change the status of any R0 or v1.1 analysis. The code implementing every analysis in this plan was written and tested with permuted or simulated outcomes before registration, and is frozen at git tag `u2-prereal-freeze-r1`; the file list and MD5 checksums are in `output_safe/U15_freeze_manifest.md`.

---

## 0. What was already known when this plan was written

### 0.1 R0 (MOVER, n = 730)

- Pre-specified spline (knots 1.00, 15.00, 73.90 minutes) overall Wald P = 0.004; likelihood-ratio P = 0.0023.
- Secondary linear OR per 10 minutes 1.10 (1.04–1.17).
- Spline contrasts against 0 minutes have wide CIs; for example, 60 versus 0 minutes OR 1.53 (0.83–2.83). A post hoc, explanatory-only contrast of 60 versus 15 minutes gave OR 1.45 (1.05–2.01).
- All R0 sensitivity, post hoc and specification-curve results.

### 0.2 v1.1 results (real outcomes)

**Module A** (A-MOVER n = 320; A-VitalDB n = 745, 738 complete cases):
- Reference ORs per 10 minutes: 1.08 (MOVER, R1) and 1.06 (VitalDB, R-hi).
- Primary estimand (D3 vs reference, phase-averaged ratio of ORs per 10 minutes):
  - MOVER 0.995 (0.984–1.004);
  - VitalDB 0.997 (0.984–1.010);
  - both "negligible" under the v1.1 rule.
- Secondary ratios:
  - MOVER D1 0.9987 (0.9970–0.9997) and D2 0.9961 (0.9916–0.9994): CIs exclude 1 ("changed"), although both lie within 0.95–1.05;
  - MOVER D4 and all VitalDB versions (D1, D2, D4, R1): "negligible".
- Average risk difference per 10 minutes, version minus reference: between −0.09 and +0.04 percentage points.
- ORs for ≥ 15 versus < 15 minutes varied across versions and phases: MOVER reference 1.25, versions 1.06–1.37; VitalDB reference 1.09, versions 1.05–1.42.
- **Rescaling of the linear results is known.** Under the linear model, the ratio for a 60-minute difference is the 10-minute ratio raised to the sixth power. For MOVER D3 this is 0.971 (0.908–1.027), computed from the full-precision v1.1 estimates (the earlier figure 0.970 (0.908–1.024) was obtained from the rounded values 0.995 (0.984–1.004); raising to the sixth power amplifies the rounding), which lies partly outside 0.95–1.05.

**Module B** (VitalDB):
- Primary spline overall P = 0.358 (n = 1,326).
- Linear OR per 10 minutes 1.05 (0.98–1.12) in the full model and 1.06 (0.99–1.13) in the common minimal model.
- Ratio VitalDB/MOVER 0.957 (0.878–1.042), classification (ii).
- Spline contrasts in VitalDB: 30 vs 0 OR 1.12 (0.77–1.64); 60 vs 0 OR 1.30 (0.84–2.04).
- All sensitivity and specification-curve results.

**Module C:** exploratory; unstable or null.

**Module D:** E-values (CI limit): MOVER 1.28 (1.16) for the linear OR and 1.78 (1.00) for 60 vs 0 minutes; VitalDB 1.18 (1.00) and 1.55 (1.00).

### 0.3 Post hoc exposure-only analyses after v1.1 (no outcome data; recorded in `deviations.md`)

**T1 – threshold transportability:**
- No version–threshold combination was classified "not transportable".
- At 5 minutes, all combinations were only "partly transportable".
- At D3 and 15 minutes, a conversion rule learned in MOVER performed worse in VitalDB than no conversion (κ 0.74 vs 0.85). Using the same nominal 15-minute cut-off misclassified about 7–9% of patients.

**T2 – error sources:**
- D1 and D2 mainly re-rank patients, with little systematic shift (Kendall τ 0.82–0.91).
- D3 and D4 underestimate exposure (mean −7.3 minutes in A-MOVER and −2.6 in A-VitalDB, on each version's own observed time; on time observed by both the reference and the version, −6.0 and −2.5):
  - The error grows with exposure: −2.2, −7.7 and −12.0 minutes by MOVER reference tertile.
  - There is mild compression: slope of version on reference 0.94; SD ratio 0.95.
- Most lost minutes come from episodes shorter than 3 minutes: 67% (MOVER) and 82% (VitalDB) of minutes lost under D3. Episodes of ≥ 10 minutes lose 4–6%.
- Conditional regression-calibration factors λc ≈ 1.00 (MOVER) and 0.96 (VitalDB). They predict the observed ratios approximately.
- **Interpretation under evaluation (Module F):** the negligible change may arise because compression and noise approximately cancel.

**Phase and observed time:**
- Between-phase SD of the log ratio is 0.003–0.013.
- Unobserved time is not counted as normotension.

**T4 feasibility:**
- Full-database extension is feasible.
- Multiple surgeries per patient: 30.3% (MOVER) vs 3.9% (VitalDB).
- Day-case or < 1-day stays: 45.5% vs 13.5%.

**T8a – full-database measurement analysis** (exposure data only; completed 02:53, 12 October 2026; summary in `output_safe/U9b_summary.md`). In both databases, the patients overlapping with Module A reproduce the Module A version metrics exactly: 306 of 320 in MOVER and 740 of 745 in VitalDB. The remaining patients are not in the full-database cohorts because their first eligible arterial surgery was a different one.

*MOVER cohort*
- 64,354 EPIC surgeries → 52,461 with eligible blood-pressure data → 10,656 surgeries with an arterial source (8,303 patients).
- The first such surgery per patient is retained, giving 8,303 surgeries. Of these, 8,292 have computable exposure under every version and phase.
- The 306 patients overlapping with A-MOVER reproduce the A-MOVER version metrics exactly.
- Reference exposure: median 16.0 minutes (IQR 5.0–42.0); 53.0% have ≥ 15 minutes.
- Specialty is a crude keyword classification of procedure names that has not been reviewed manually; 46% are unclassified.

*MOVER measurement error under D3*
- Phase-averaged signed error: −3.94 minutes on time observed by both the reference and the version; −4.88 minutes on each version's own observed time.
- About 20% of patients with reference exposure > 0 have 0 minutes under D3.
- 84% of reference minutes in episodes shorter than 3 minutes are lost; these account for 65% of all lost minutes, and for 62–71% within every specialty.
- λc = 0.971 overall (A-MOVER: 1.001), and 0.91–1.14 across specialties; the 1.14 comes from a specialty with only 41 patients.
- Threshold transportability within MOVER (50/50 split): 23 combinations "transportable", 17 "partly", none "not transportable". At D3 and 15 minutes, κ is 0.84 and about 8% of patients are misclassified, with or without conversion.

*Use of length of stay*
- A subset with postoperative stay ≥ 1 day (MOVER 7,568 of 8,292) was used only as a descriptive filter.
- Length of stay was not analysed against exposure. Counts by specialty were seen.

*VitalDB cohort*
- 6,388 cases → 3,724 with an arterial MAP track (all downloaded and parsed) → 3,653 with eligible blood-pressure data → 3,446 with an arterial source (3,325 patients) → first case per patient (smallest caseid; VitalDB has no absolute dates): n = 3,325, none excluded.
- Reference exposure (R-hi): median 8.6 minutes (IQR 2.3–21.5); 34.7% have ≥ 15 minutes.
- Specialty is taken from the VitalDB `optype` field.

*VitalDB measurement error*
- D3 signed error: −2.07 minutes on time observed by both the reference and the version; −2.19 minutes on each version's own observed time.
- The per-minute version (R1) itself loses 0.70 minutes relative to the native signal.
- Under D3, 57% of reference minutes in episodes shorter than 3 minutes are lost; these account for 83% of all lost minutes.
- λc for D3: 0.957 (A-VitalDB: 0.958).

*Threshold transportability in the full databases*
- No combination was classified "not transportable".
- Across cohorts, D3 at 15 minutes: the equal-percentile rule derived in MOVER (use 10 minutes) gave κ 0.78 in VitalDB, with 10.6% misclassified. Using 15 minutes without conversion gave κ 0.86, with 6.4% misclassified.
- This repeats the first-batch finding that conversion rules are source-specific.
- Lowest specialty κ (D3, 15 minutes, rule from the other cohort): MOVER cardiac 0.68; VitalDB colorectal and thyroid 0.69.

*Use of length of stay in VitalDB*
- The postoperative stay ≥ 1 day subset (3,250 of 3,325) was used only as a descriptive filter.
- Results in this subset were nearly identical to those in the full cohort.

**Interpretive point recognised after the v1.1 results (no new outcome analysis)**
- Under the regression-calibration approximation, OR_version / OR_reference ≈ OR_reference^(λ − 1).
- The Module A reference ORs per 10 minutes are small: 1.08 in MOVER and 1.06 in VitalDB. At these sizes, the v1.1 margin of 0.95–1.05 per 10 minutes is exceeded only if the log OR is attenuated by more than about 67% (MOVER) or 88% (VitalDB).
- The margin is therefore almost uninformative. A "negligible" verdict under v1.1 effectively means that no difference was detected (the CI includes 1). The paired design is precise, so the CI itself is informative.
- The observed ratios correspond approximately to the following changes in the log OR, treating the reference OR as known:
  - MOVER: −6.5%, with a CI compatible with −21% to +6%;
  - VitalDB: −5%, with a CI compatible with −28% to +17%.
- This motivated the choice of scale in Module E (§2.4). Because θ_ref and the ratio are known, the attenuation κ is a re-expression of known results (E5).

### 0.4 Design-stage computations after the first draft (U10–U15, 12 October 2026; no real outcomes)

The labels U10–U15 are the dated computation batches recorded in `deviations.md`; each has a summary file `output_safe/U1x_summary.md` in the frozen repository. None used real outcomes.

**Support for Module E reference points** (reference version; A-MOVER n = 320 / A-VitalDB n = 745):
- reference exposure ≤ 0, ≤ 5, ≤ 10, ≤ 15 minutes: 17 / < 11, 72 / 202, 116 / 352, 149 / 456;
- ≥ 30 and ≥ 60 minutes: 131 / 141 and 65 / 41.

**Permuted-outcome dry run of Module E:** the code runs on all versions and phases; bootstrap failures 0.3% (MOVER) and 0% (VitalDB); all values masked.

**Expected precision of Module E** (simulated outcomes: reference linear OR 1.10 per 10 minutes, marginal risk 0.25, γ = 0, r = 5; 200 MOVER and 136 VitalDB simulations, 200 bootstrap resamples each):

| Cohort | Version | Expected 95% CI width, E1 ratio, c = 30 | c = 60 | E2 difference in risk difference, c = 60 (percentage points) |
| --- | --- | --- | --- | --- |
| MOVER | D1 | 0.09 | 0.11 | 1.7 |
| MOVER | D2 | 0.17 | 0.19 | 3.1 |
| MOVER | D3 | 0.48 | 0.60 | 9.3 |
| MOVER | D4 | 0.48 | 0.60 | 9.4 |
| VitalDB | D1 | 0.12 | 0.12 | 2.3 |
| VitalDB | D2 | 0.14 | 0.14 | 2.9 |
| VitalDB | D3 | 0.22 | 0.24 | 4.6 |
| VitalDB | D4 | 0.23 | 0.26 | 5.1 |
| VitalDB | R1 | 0.11 | 0.11 | 2.1 |

- No simulated CI for D3 or D4 at c = 60 lay within 0.95–1.05 or within 0.90–1.11.
- So the spline-contrast comparisons for D3 and D4 cannot establish equivalence in these samples. This is why Module E is secondary and descriptive in this plan.

**Covariate coefficients:** the R0 outputs report only the exposure terms; no covariate coefficients are available without refitting an outcome model. Covariate effects in the simulations are therefore fixed in advance (§3.2).

**Mechanism components** (reference version; Spearman correlation with total minutes < 65 in P1 / P2 / P3 / P4):
- minutes beyond 15: 0.95 / 0.88 / 0.94 / 0.85;
- log(1 + minutes): 1.00 in all;
- AUC65: 0.93 / 0.90 / 0.93 / 0.91;
- minutes in episodes < 3 minutes: 0.84 / 0.83 / 0.77 / 0.90;
- minutes in episodes ≥ 10 minutes: 0.65 / 0.51 / 0.71 / 0.51; 73% / 87% / 71% / 88% of patients have none;
- minutes in the first 30 minutes of monitoring: 0.52 / 0.67 / 0.52 / 0.73.

**Development runs of Module F** (P1 only, M0 and M1, 50 replicates each, γ = 0; for code checking):
- M0: true ρ between 0.9995 and 1.0000 for all versions.
- M1: β = 0.0946; the reference working-model OR is 1.1000 after calibration.
  - True κ: D1 0.986, D2 0.950, D3 0.992, D4 0.992. The λc predictions were close to the true ρ.
  - The v1.1 rule labelled D1 "changed" in 61% and D2 in 78% of replicates, although the true change in the log OR was only 1.4% and 5.0%. It labelled D3 "negligible" in 94%.
  - Coverage of the sandwich CIs was 0.92–0.94.
- Unit tests: the ratio of sandwich SE to 500-resample bootstrap SE was 0.90–0.94.

**R0 results relevant to Modules H and I (already known):**
- Exploratory subgroups in R0 (per-10-minute OR): upper gastrointestinal, pancreatic and hepatobiliary surgery (n = 301) 1.11 (1.04–1.18); colorectal (n = 429) 1.09 (0.98–1.22); interaction P = 0.84. Open (n = 206) 1.13 (1.05–1.22); laparoscopic or robotic (n = 524) 1.06 (0.98–1.15); interaction P = 0.21.
- MOVER composition: colorectal 429, pancreatic 184, gastric 53, oesophageal 50, hepatobiliary 14. VitalDB primary cohort with complete covariates (n = 1,326): colorectal 648, gastric 547, pancreatic 131 (before the complete-case restriction, n = 1,363: 668, 557, 138).
- Module A populations: A-MOVER (320) pancreatic 183, colorectal 79, oesophageal 41, gastric and hepatobiliary < 11 each (suppressed); A-VitalDB (745) gastric 370, colorectal 246, pancreatic 129.
- Module C: the longest continuous episode showed no clear association independent of cumulative minutes.
- Module A secondary: AUC65 and TWA65 were computed as exposure metrics, but no outcome model with them has been fitted.

**U11–U13 (12 October 2026; simulated outcomes and exposure data only):**
- *Reference point r* (rule in §2.3; covariate effects of §3.2; 200 bootstrap resamples per simulation). Expected 95% CI width of the D3, c = 60 E1 ratio:

| r | A-MOVER (200 simulations) | A-VitalDB (200 simulations) | Mean |
| --- | --- | --- | --- |
| 5 | 0.648 | 0.245 | 0.446 |
| 10 | 0.504 | 0.197 | 0.351 |
| 15 | 0.384 | 0.165 | 0.275 |

  r = 15 was selected, the same choice after 4, 102 and 200 VitalDB simulations. The R process on the analysis computer crashed repeatedly during long runs (exit code 0xC000008F), for reasons unrelated to the code. The VitalDB simulations were therefore completed in chunks of 12 simulations per R process (§3.7). Before completion, simulations 1–10 were re-run in a new process and reproduced the saved results exactly.
- *Expected 95% CI widths at r = 15* (E1 on the OR-ratio scale; E2 in percentage points):

| Cohort | Version | E1, c = 30 | E1, c = 60 | E2, c = 30 | E2, c = 60 |
| --- | --- | --- | --- | --- | --- |
| MOVER | D1 | 0.046 | 0.063 | 0.71 | 1.12 |
| MOVER | D2 | 0.086 | 0.117 | 1.31 | 2.06 |
| MOVER | D3 | 0.247 | 0.384 | 3.72 | 6.32 |
| MOVER | D4 | 0.249 | 0.388 | 3.75 | 6.38 |
| VitalDB | D1 | 0.055 | 0.070 | 1.05 | 1.48 |
| VitalDB | D2 | 0.068 | 0.083 | 1.30 | 1.82 |
| VitalDB | D3 | 0.106 | 0.165 | 1.95 | 3.32 |
| VitalDB | D4 | 0.113 | 0.190 | 2.08 | 3.80 |
| VitalDB | R1 | 0.051 | 0.065 | 0.96 | 1.36 |

  For D3 at c = 60, no simulated CI lay within 0.95–1.05 in either cohort; 33.5% (VitalDB) and 0% (MOVER) lay within 0.90–1.11. For D1 at c = 60, 62% (MOVER) and 41.5% (VitalDB) lay within 0.95–1.05.
- *Permuted-outcome dry run of the revised Module E code (E3 over 0–60 minutes):* bootstrap failures 0.3% (MOVER) and 0% (VitalDB); values masked.
- *Why D3 is imprecise relative to the reference* (exposure data only; phase-averaged): D3 moves many low-exposure patients to 0 minutes (A-MOVER 5.3% → 27.4%; A-VitalDB < 11 patients → 30.1%), and the share of patients between the spline knots at 1 and 15 minutes falls (A-MOVER 41% → 29%; A-VitalDB 56% → 39%). The D3 and reference contrasts are therefore less correlated (about 0.92, against about 0.997 for D1), which widens the CI of their ratio.
- *Ratio of empirical SEs of each version's own spline contrast to the reference's* (A-MOVER, 200 simulations): D1 0.94–0.95, D2 0.88–0.90, D3 and D4 0.86–0.87; P1 development runs: D3 and D4 0.79–0.85. All are below 1. This ratio does not account for attenuation of the contrast itself, so it is not used as the efficiency measure (§3.5).
- *Development runs of Module F with the covariate effects of §3.2* (P1, M0 and M1, 50 replicates each): M1 β = 0.0965, calibrated OR 1.1000; true κ D1 0.985, D2 0.950, D3 0.997; sandwich CI coverage 0.96–0.98.
- *Spline-contrast efficiency* (P1, M1, 50 replicates, r = 15): RE = (ψ_v/SE_v)²/(ψ_ref/SE_ref)² was D1 1.03–1.05, D2 1.14–1.20, D3 1.51–1.87, D4 1.50–1.85. For D3 the true contrast was 4–10% larger than the reference's and its SE 15–19% smaller. Because D3 lowers every patient's minutes, a fixed 15-to-60-minute contrast on the D3 scale spans a steeper part of the curve. This measure therefore mixes a change of exposure scale with information loss, and it is not used as the primary efficiency measure (§3.5).

**Covariate diagnostics (U12; covariate data only):**
- Largest GVIF^(1/(2·df)) across all models and cohorts: 1.39 (log case duration). Procedure group 1.05–1.20; approach 1.09–1.29; ASA 1.01–1.05; exposure 1.06–1.18. The §2.6 rule (> 2.24) was not triggered.
- Cramér's V: procedure group × approach 0.34–0.60; ASA × comorbidities 0.07–0.16; procedure group × ASA 0.07–0.20.
- Variance of log case duration explained (η²): by procedure group 0.18–0.34; by approach 0.00–0.13; by ASA 0.00–0.04; jointly 0.21–0.41.
- Condition number (scaled columns, with intercept): 57–70.

**Module H and I code checks (U12; permuted or simulated outcomes only):**
- Hypotension metrics: Spearman correlation with H1 — H2 0.86–0.95, H3 1.00, H4 0.90–0.95, H5 0.62–0.74, H6 0.83–0.84, H7 0.51–0.65, H8 0.52–0.67. H7 is 0 in 73.1% (A-MOVER) and 86.7% (A-VitalDB) of patients.
- Module H with outcomes generated from H1 (50 simulations): H1 had the lowest AIC in 18–48% of simulations, and was "indistinguishable" from the best metric in 80–90%. Another metric was wrongly classified "preferred" in 1 of 50 simulations per population, and never in both primary cohorts at once.
- Module I with a common true OR of 1.10 (50 simulations): expected CI widths of group ORs — MOVER colorectal 0.24, pancreatic 0.15, oesophageal 0.68, gastric 1.16 (the gastric group met the reporting rule in only 30% of simulations); VitalDB 0.23–0.26. Rejection rate of the interaction test without heterogeneity 2–10% (MCSE 2–4 percentage points). With a separate hepatobiliary interaction term, 6 of 50 MOVER fits failed; after this term was removed (§2c.2), 1 of 50 failed, the rejection rate was 2.0%, and the gastric group met the reporting rule in 33% of simulations.
- *Primary efficiency measure RE_lin* (P1, M1, 50 replicates): D1 1.006 (MCSE 0.002), D2 1.003 (0.005), D3 0.962 (0.044), D4 0.961 (0.044); ratios of true θ 0.985, 0.950, 0.997, 0.997. RE_lin equalled 1 to within 1e-14 when a version was an affine transformation of the reference. *Phase-specific RE_lin* (secondary): D1 0.995, D2 0.963, D3 0.953, D4 0.951.

**U14 (12 October 2026; covariate data, permuted or simulated outcomes only):**
- P3 and P4 covariate missingness: age, sex and log case duration 0%; ASA class 0.16% (P3) and 2.35% (P4). All four covariates are used; complete cases give P3 n = 8,279 and P4 n = 3,247.
- Smoke tests of the Module F code on random subsets of 300 patients from P3 and P4 (M1, 2 replicates, truth from 5 stacked copies) ran without model failures; numerical results were not inspected. At the β cap, about 1.4% of long-exposure patients in P3 have simulated probabilities numerically 0 or 1, which produces a benign glm warning on the stacked data (rule in §3.7). A unit test on synthetic data showed that glm can report convergence without any warning under complete separation; this motivated the stability check in §2.5 and §3.7.
- Resumable calibration and truth computations reproduced the one-step computations exactly; a completed step re-run in a new process reproduced the cached results exactly.
- Duplicate-execution wrapper: permuted-outcome runs of Modules H, I, E and the §2.6 models were identical between two processes (maximum difference 0) once run-diagnostic lines (timestamps, run times, within-process retry counts) were excluded from the comparison; injected differences of 1e-9 in a result, a changed number in a report, or an extra file were all detected.

### 0.5 Not computed anywhere

- Any spline-based, contrast-based or absolute-risk comparison between Module A versions using real outcomes.
- Any real-outcome analysis in the full-database (T8a) populations.
- Any Module F result other than the development runs in §0.4.
- Any outcome model using a hypotension metric other than cumulative minutes < 65 mmHg, the ≥ 15-minute indicator, or the longest episode (Module C).
- Any tumour-type-specific estimate finer than the two R0 subgroups above.
- Any primary-outcome model in either cohort that omits case duration or ASA class (§2.6).

---

## 1. Objectives

Module F is the primary component of this plan. Module E is secondary and descriptive, because the design-stage precision estimates (§0.4) show that its contrasts cannot establish equivalence for D3 and D4 in the available samples.

**E.** In the Module A populations, describe whether data processing (D1–D4) changes:
- the estimated association at specific exposure contrasts (30 and 60 minutes against a low-exposure reference point);
- the corresponding standardised absolute risks;
- the dose–response curve.

The decision rules in §2.4 report whether a difference is detected and whether it is practically important, as two separate statements.

**F.** Using real exposure series and covariates with simulated outcomes generated under known mechanisms, determine:
- for which harmful components of hypotension the Module A conclusion ("negligible change per 10 minutes") holds, and for which it fails;
- how much processing reduces the precision of the estimated dose–response curve;
- how often the v1.1 decision rule declares "negligible" when the true change is outside the margin (false reassurance);
- whether the regression-calibration approximation (λc) predicts the change.

**H.** Determine which of eight pre-specified hypotension metrics best fits the association with prolonged stay, using fixed comparison rules, and state in advance that the metrics are highly correlated and may be indistinguishable in these samples.

**I.** Estimate the per-10-minute association within tumour types (colorectal, gastric, oesophageal, pancreatic) in both cohorts and test for heterogeneity.

---

## 2. Module E: scale extension of the within-patient experiment (real outcomes)

### 2.1 Populations, versions and phases

As in v1.1 §3.1–3.3: A-MOVER (n = 320) and A-VitalDB (n = 745; 738 complete cases).
- Versions: reference (MOVER R1; VitalDB R-hi), D1–D4, and VitalDB R1.
- Phases as in v1.1, and the same covariates as v1.1 §3.6.

### 2.2 Model

Logistic regression with the exposure (cumulative minutes with MAP < 65 mmHg under each version) modelled as a restricted cubic spline.
- **Knots** are fixed at the R0 locations (1.00, 15.00, 73.90 minutes) for every version and both cohorts. Fixed knots ensure that differences between versions are not caused by different knot placement.
- **Sensitivity analysis:** knots placed at each version's own quantiles, using the same quantile rule as R0. Under D3 and D4, 27–30% of patients have 0 minutes (§0.4). The R0 knot algorithm (Hmisc `rcspline.eval`, 3 knots) first sets aside heavily repeated minimum values before taking quantiles, so in these data it gives three distinct knots for every version and phase (checked on exposure data only). If the algorithm cannot give three distinct knots for a version and phase (it then warns or fails), that sensitivity analysis is reported as "not estimable" and the knots are not chosen by hand.

### 2.3 Estimands

**Reference point r.**
- Eligible values are 5, 10 and 15 minutes; r = 0 is not eligible, because fewer than 20 A-VitalDB patients have 0 minutes (§0.4).
- Among the eligible values, r is the one that minimises the expected 95% CI width of the D3, c = 60 E1 ratio, averaged over the two cohorts. Widths are estimated with simulated outcomes only (as in §0.4, with the covariate effects of §3.2).
- The same r is used for every version. **r = 15 minutes** (confirmed with 200 simulations in each cohort; recorded in `deviations.md`).
- With r = 15, the E1 and E2 contrasts describe the curve above 15 minutes only. Differences below 15 minutes are described by E3 (below) and by the threshold analyses already reported (§0.3).
- Background: v1.1 dropped the 30-versus-0 contrast because fewer than 20 arterial-line patients had 0 minutes.

**Comparison points c ∈ {30, 60} minutes.** Each is reported only if at least 20 patients in each cohort have reference exposure ≥ c (the v1.1 support rule).

**E1 (primary for Module E):** for each cohort, version and comparison point c, the ratio of the spline-based ORs for c versus r (version / reference).
- The log ratio is averaged over phases.
- 95% CI from a paired patient bootstrap: 2,000 resamples, refitting all versions and phases in each resample, seed 20261009.
- **The primary contrast is D3 at c = 60.** The other versions and c = 30 are secondary.

**E2:** standardised (g-computation) risk at exposure r and at c under each version, computed by setting every patient's exposure to that value in the version's own fitted model and averaging.
- Reported: the risk difference (c − r) under each version, and the version-minus-reference difference in that risk difference, in percentage points, with paired-bootstrap CIs.

**E3 (descriptive):** the version-minus-reference difference in the log-OR curve (each curve relative to its value at r) on a 1-minute grid from 0 to 60 minutes.
- Summary: the maximum absolute difference over the grid, with a bootstrap percentile CI.
- A figure shows the pointwise differences with 95% bands.
- No test is attached to E3.

**E5 (re-expression of known results; not a new test):** κ_v = θ_v / θ_ref, where θ is the phase-averaged log OR per 10 minutes from the linear Module A model.
- Because θ_ref and exp(θ_v − θ_ref) are already known from v1.1 (§0.2), the point estimate of κ_v is determined by known results. It is reported, with its paired-bootstrap CI, only to express the v1.1 results on a scale that does not depend on the effect size.
- κ_v is reported only in cohorts in which the 95% CI of the reference OR per 10 minutes excludes 1; otherwise it is reported as "not estimable". This CI is the percentile CI of the reference θ from the same 2,000 paired bootstrap resamples used for κ_v, so that the two intervals rest on the same resamples.
- No decision rule is attached to E5.

**E4 (reported for completeness; already known):** the linear-model ratios for 30- and 60-minute differences, obtained by rescaling the v1.1 per-10-minute results. These are deterministic transformations of known results (§0.2) and are not new tests.

### 2.4 Interpretation (dual reporting; margins fixed now)

For each E1 ratio, two statements are reported:
- **(a) Statistical difference:** does the 95% CI exclude 1?
- **(b) Practical equivalence:** does the 95% CI lie entirely within the margin?

The combination gives four categories:

| CI excludes 1? | CI within margin? | Category |
| --- | --- | --- |
| No | Yes | No difference detected; practically equivalent |
| Yes | Yes | Difference detected but within the margin (not practically important) |
| Yes | No | Difference detected and possibly important |
| No | No | Inconclusive (no claim of "no effect") |

**Why c = 60 is the primary contrast.**
- A ratio of ORs for a contrast of size Δ approximately equals OR_ref(Δ)^(λ − 1). How much a margin on the OR-ratio scale can detect therefore depends on the size of the contrast (§0.3).
- For Δ = 10 minutes and the observed effect sizes, a margin of 0.95–1.05 is exceeded only by attenuations of the log OR larger than about 67%.
- For c = 60 versus a low reference point, the same margin corresponds approximately to a change of 11% (MOVER) to 15% (VitalDB) in the log OR. This is the scale on which a change would matter for the interpretation of a study.

**Margins**
- **E1 primary margin: 0.95–1.05 on the OR-ratio scale for every contrast.** This is the v1.1 numerical margin, unchanged, now applied to each contrast's OR rather than only to the per-10-minute OR.
  - This choice is stricter than rescaling the per-10-minute margin. It was made knowing that the rescaled linear MOVER result for 60 minutes (0.971, 0.908–1.027) would be "inconclusive" under it.
  - **Sensitivity margin: 0.90–1.11.** It is reported alongside the primary margin, never in place of it.
- **E2 margin: ±1 percentage point** for the version-minus-reference difference in the c-versus-r risk difference. This is the E1 margin expressed on the risk scale: at the cohorts' outcome risk of about 0.25, a 5% change in an OR changes the risk by about 0.25 × 0.75 × ln(1.05) ≈ 0.9 percentage points. The two margins are therefore one criterion on two scales; neither is a clinical threshold, and E2 is descriptive.

**Expected precision (known before registration; §0.4).** At r = 15 and c = 60, the expected CI widths of the D3 and D4 E1 ratios (0.38–0.39 in MOVER and 0.17–0.19 in VitalDB) are wider than the primary margin (width 0.10). In VitalDB they are close to the sensitivity margin (width 0.21): 33.5% of simulated D3 CIs lay within it.
- **An "inconclusive" category is therefore expected for D3 and D4 in both cohorts, whatever the true change.** The rules are not changed. Module E results for D3 and D4 are interpreted as descriptive estimates, and the inconclusive category is not reported as evidence for or against a difference.
- For D1 and D2 the expected widths (0.06–0.12 at c = 60) are close to the margin widths, and the four categories are informative.
- The expected E2 widths for D3 and D4 (3.3–6.4 percentage points) are likewise wider than the ±1 point margin; E2 for these versions is descriptive.

### 2.5 Failure rules

As in v1.1:
- bootstrap resamples with non-convergence or separation are counted and reported;
- up to 3 refitting attempts are allowed for transient software errors;
- failures above 5% mean the analysis is reported as unstable;
- no model change is made on the basis of results.

**Stability check (added in v2.0 for all v2.0 real-outcome fits: Modules E, H, I and the §2.6 models, including every bootstrap refit).** A synthetic-data test showed that glm can report convergence without any warning under complete separation (§0.4), which the v1.1 rule does not detect. Therefore, after each fit that passes the v1.1 rule, the model is refitted from the converged estimates with a stricter convergence tolerance; if any exposure coefficient changes by more than 1e-6 in relative terms, the fit is counted as failed. The number of fits that fail only because of this check is reported separately, so that any effect of the added rule is visible. The v1.1 analyses already reported are not re-run.

### 2.6 Covariate diagnostics (exposure and covariate data only; performed before registration)

For the R0 full model, the common minimal model and the Module A model, in each cohort:
- generalised variance inflation factors (GVIF^(1/(2·df))) for every covariate;
- pairwise associations: Cramér's V between categorical covariates (procedure group × approach, ASA × hypertension, diabetes, CKD, anaemia), and the proportion of variance of log case duration explained by procedure group, approach and ASA class (η²);
- the condition number of the design matrix.

Results are reported in the supplement. **Rule fixed in the first version of this section:** if any covariate has GVIF^(1/(2·df)) > 2.24 (equivalent to VIF > 5), a sensitivity model omitting that covariate is added to Modules H and I. The diagnostics were computed before registration (§0.4) and the rule was not triggered.

**Pre-specified sensitivity models, regardless of the diagnostics (real outcomes):**
- R0 contains no analysis of the primary outcome that omits case duration or ASA class. Its duration-related analyses changed how duration was modelled (stratification by tertile; a four-knot spline of log duration; a procedure × duration interaction; stratification by procedure type) and did not remove it. The common minimal model without ASA was fitted only in Module B.
- Case duration may lie partly on the pathway from hypotension to prolonged stay (hypotension and its treatment can prolong surgery; DAG in R6), so adjusting for it may over-adjust. ASA class is associated with comorbidities and, weakly, with duration.
- Therefore, in both cohorts, the primary association (linear OR per 10 minutes and the spline overall test) is re-estimated in the cohort's full model (a) without log case duration and (b) without ASA class. Both are reported beside the main estimate. They are sensitivity analyses and do not replace it.

---

## 2b. Module H: which hypotension metric fits best (real outcomes)

### 2b.1 Populations
- Primary: A-MOVER (n = 320) and A-VitalDB (n = 738), because the episode- and timing-based metrics need continuous arterial data.
- Secondary: the R0 cohort (n = 730) and the VitalDB primary cohort (n = 1,326), for the metrics that the R0 exposure engine can compute from intermittent cuff data as well (H1–H5). Episode- and timing-based metrics (H6–H8) are not computed there.
- Events and parameters: about 80 prolonged-stay events in A-MOVER against about 10 model parameters (Module A covariates plus one metric), and about 180 events in A-VitalDB. A-MOVER is at the lower limit of about 8 events per parameter; its estimates are reported with this caveat.

### 2b.2 Metrics
All computed from the reference version with the R0 artefact and carry-forward rules, and expressed per interquartile range (IQR) of that cohort so that ORs are comparable:

| Code | Metric | Module F mechanism |
| --- | --- | --- |
| H1 | cumulative minutes with MAP < 65 mmHg | M1 |
| H2 | minutes beyond 15 (max(0, minutes − 15)) | M2 |
| H3 | log(1 + minutes) | M3 |
| H4 | area under 65 mmHg (mmHg·min) | M4 |
| H5 | cumulative minutes with MAP < 55 mmHg | M4 (depth) |
| H6 | minutes in episodes shorter than 3 minutes | M5 |
| H7 | minutes in episodes of ≥ 10 minutes (per 10 minutes where the cohort's IQR is 0, as in A-VitalDB; marked in tables) | M6 |
| H8 | minutes with MAP < 65 in the first 30 minutes of arterial monitoring | M7 |

### 2b.3 Models and comparison
- Each metric is entered alone, as a linear term, into the Module A covariate model (primary populations) or the cohort's full model (secondary populations). The outcome is the cohort's prolonged-stay outcome.
- Reported for each metric: OR per IQR with 95% CI; AIC difference from the H1 model (ΔAIC = AIC_k − AIC_H1); c-statistic with bootstrap CI.
- **Ranking stability:** in 2,000 patient bootstrap resamples, the proportion of resamples in which each metric has the lowest AIC.
- **Added value beyond cumulative minutes:** for each metric k ≠ H1, the likelihood-ratio test of adding k to the H1 model, and of adding H1 to the k model.

### 2b.4 Interpretation (fixed now)
- Metrics whose ΔAIC lies within 2 of the best metric are reported as indistinguishable.
- A metric is "preferred" in a cohort only if its AIC is at least 4 lower than that of H1 **and** it has the lowest AIC in at least 70% of bootstrap resamples. A preference is "replicated" only if it holds in both primary cohorts.
- No metric is interpreted as the causal mechanism. The result describes which summary of the blood-pressure record fits the outcome best in these data.
- **Expectation recorded in advance:** H2–H4 and H6 correlate 0.83–1.00 with H1 (§0.4), so they are expected to be indistinguishable. H5, H7 and H8 correlate 0.51–0.74 with H1 and could differ. With about 80 (A-MOVER) and 180 (A-VitalDB) events, the comparison has limited power: in simulations in which H1 was the true metric, H1 had the lowest AIC in only 18–48% of simulations (§0.4). An indistinguishable result is therefore likely and is not evidence that the metrics are equally harmful.
- There is no adjustment for multiplicity; all metrics and populations are reported.

### 2b.5 Relation to Module F
Module F reports all mechanisms regardless of Module H. In the discussion, the processing effects simulated under each mechanism are read alongside the empirical fit of the corresponding metric; neither is used to modify the other after the results are seen.

---

## 2c. Module I: association within tumour types (real outcomes)

### 2c.1 Populations and groups
- MOVER R0 cohort (n = 730): colorectal (429), pancreatic (184), gastric (53), oesophageal (50). Hepatobiliary (14) keeps its own main effect but no interaction term: its exposure slope is that of the reference group (colorectal), and it is not reported separately.
- VitalDB primary cohort (n = 1,326): colorectal (648), gastric (547), pancreatic (131).
- Composition tables (counts and percentages by tumour type, with the number of prolonged-stay events per group) are reported for both cohorts. MOVER counts below 11 are suppressed in the analysis outputs, with complementary suppression where a suppressed count could be recovered by subtraction (small-cell rule of this project, §6).

### 2c.2 Model
- The cohort's full model with an exposure (linear, per 10 minutes) × tumour-type interaction; other covariates common across groups.
- Reported: group-specific OR per 10 minutes with 95% CI (forest plot), and the likelihood-ratio test of the interaction (3 df in MOVER, 2 df in VitalDB).
- **Reporting rule (small-cell rule of this project):** a group-specific estimate is reported only if the group has at least 11 events and at least 11 non-events; otherwise it is reported as "not reported (small cells)". The rule serves two purposes: it avoids estimates from very sparse strata, and it keeps the small-cell rule applied to all MOVER analysis outputs in this project (§6). The hepatobiliary group is "not reported separately (no interaction term)", which is a different reason.
- Secondary: the same in the Module A populations for the reference version only. Groups with fewer than 50 patients are excluded from this model entirely (A-MOVER: colorectal and pancreatic, n = 262; A-VitalDB: all three groups, n = 738).

### 2c.3 Interpretation (fixed now)
- Group-specific estimates are descriptive. Heterogeneity is claimed only if (i) the interaction test gives P < 0.05 in a cohort, **and** (ii) among the tumour types present in both cohorts (colorectal, gastric, pancreatic) **that meet the reporting rule of §2c.2 in both cohorts**, the group with the largest and the group with the smallest OR in that cohort have their ORs in the same order in the other cohort. An estimate that cannot be reported is not used as evidence of heterogeneity. If fewer than two groups qualify, or the interaction model of either cohort fails, condition (ii) is "not assessable" and the result is reported as "no consistent heterogeneity (not assessable)". Otherwise the result is reported as "no consistent heterogeneity".
- Oesophageal surgery is present only in MOVER, so a difference confined to that group cannot be replicated and is reported as descriptive only.
- The R0 two-group subgroup result (§0.4) is already known; Module I refines it and does not replace it.
- Within-patient measurement error by tumour type (exposure data only) is computed before registration and reported in the supplement.

---

## 3. Module F: plasmode simulation study (ADEMP)

The simulation is planned and reported following Morris, White and Crowther (Stat Med 2019;38:2074–2102), using the plasmode approach of Franklin et al. (Comput Stat Data Anal 2014;72:219–226): real exposure series and covariates, with simulated outcomes.

### 3.1 Aims

1. For each assumed harmful component of hypotension (mechanism), quantify how processing (D1–D4) changes the per-10-minute OR, the ≥ 15-minute OR, and the spline contrasts of Module E, relative to the full-resolution reference.
2. Estimate how often the v1.1 decision rule would declare "negligible" when the true change is outside 0.95–1.05 (false reassurance), and how often it would declare "changed" when the true change is negligibly small.
3. Assess whether the conditional regression-calibration factor λc predicts the change.
4. Quantify how much information on the association is lost by processing (relative efficiency, §3.5), separately from any change in the estimate.

### 3.2 Data-generating mechanisms

**Base populations.** The exposure series and covariates are fixed; only outcomes, and in P3s/P4s the sampled patients, vary between replicates.

| Code | Population | n per replicate |
| --- | --- | --- |
| P1 | A-MOVER (Module A, complete cases) | 320 |
| P2 | A-VitalDB (Module A, complete cases) | 738 |
| P3 | T8a MOVER full arterial population, first surgery per patient, with exposure computable under all versions and phases and complete covariates | 8,279 |
| P3s | P3, random subsample drawn afresh in each replicate | 750 |
| P4 | T8a VitalDB full arterial population, first case per patient, with complete covariates | 3,247 |
| P4s | P4, random subsample drawn afresh in each replicate | 750 |

**Outcome model:** logit P(Y = 1) = α + γᵀZ + f_m(X).
- **X:** the patient's reference blood-pressure series: MOVER R1 (P1, P3); VitalDB R-hi (P2, P4). R-hi was built for the full VitalDB population in T8a.
- **Z and γ (fixed in advance; not estimated from any outcome data).** The R0 outputs contain no covariate coefficients (§0.4). Covariate effects are therefore set to round values that represent moderate effects:
  - age: OR 1.15 per 10 years;
  - ASA class 3 vs 1–2: OR 1.5; ASA 4–5 vs 1–2: OR 2.5 (in populations where ASA class is available);
  - open vs laparoscopic or robotic approach: OR 1.5 (P1 and P2 only);
  - log case duration: OR 2.0 per unit (that is, per 2.7-fold longer case);
  - sex, procedure group, specialty, hypertension, diabetes, chronic kidney disease and anaemia: no effect.
- **Working models** adjust for the Module A covariates (P1, P2), or for age, sex, ASA class where available and log case duration (P3, P4).
- **P3 and P4 covariates:** complete cases on age, sex, ASA class and log case duration. If a covariate is missing in more than 5% of a population, it is omitted from that population's outcome and working models. This was decided from covariate data only (§0.4): no covariate exceeded 5%, all four are used, and the complete-case populations are P3 n = 8,279 and P4 n = 3,247.
- **Sensitivity analysis:** γ = 0 in P1 and P2 under M1 and M5.
- **α:** calibrated numerically in each population and mechanism so that the marginal outcome risk is 0.25. This approximates the prolonged-stay definition (> 75th percentile) and does not use real outcome data.

**Mechanisms f_m(X).** All are computed from the reference series using the R0 artefact and carry-forward rules.

| Code | Harmful component | f_m(X) | Expected effect of D3 (from T2) |
| --- | --- | --- | --- |
| M0 | None | 0 | — (null scenario) |
| M1 | Cumulative minutes < 65 (linear) | β·minutes/10 | Small (the T2 cancellation) |
| M2 | Minutes beyond 15 only (threshold) | β·max(0, minutes − 15)/10 | To be determined |
| M3 | Saturating | β·log(1 + minutes) | To be determined |
| M4 | Depth: area under 65 mmHg | β·AUC65/100 (mmHg·min) | To be determined |
| M5 | Short episodes (< 3 min) only | β·(minutes in episodes < 3 min)/10 | Expected largest attenuation: in the full databases, D3 loses 84% (MOVER) and 57% (VitalDB) of these minutes. These minutes correlate 0.77–0.90 with total minutes (§0.4), so the size is uncertain |
| M6 | Long episodes (≥ 10 min) only | β·(minutes in episodes ≥ 10 min)/10 | Expected smallest attenuation. 71–88% of patients have no such minutes (§0.4), so the β cap may bind |
| M7 | Timing: hypotension in the first 30 min of arterial monitoring only | β·(minutes < 65 in first 30 min)/10 | To be determined; correlation with total minutes 0.52–0.73, so the β cap may bind. Included: the clinical author asked that the mechanisms be compared rather than chosen in advance |

**Effect size (calibration rule).** For each population and mechanism other than M0, β is chosen so that the large-sample OR per 10 minutes of the **reference-version linear working model** equals 1.10, the R0 MOVER estimate.
- So every mechanism produces the same apparent association when full-resolution data are analysed. Only the processing is varied.
- The value is found by root-finding on a stacked dataset of 100 outcome draws (seed fixed in advance), and β is reported.
- **Additional effect size:** working-model OR 1.25 for M1 and M5, in all six populations (Appendix to §3.6).
- **If the target cannot be reached:** a component only weakly correlated with total minutes (possibly M5 or M7) may need an implausibly large β to reach OR 1.10. β is therefore capped so that the OR per 10 minutes of the mechanism's own component is at most 3.0 (per 100 mmHg·min for M4; per unit of log(1 + minutes) for M3).
  - If the cap binds, the capped β is used, and the reference working-model OR actually achieved is reported.
  - The cap is fixed now and is not changed after the calibration results are seen.

### 3.3 Estimands and their true values

For each version v ∈ {D1, D2, D3, D4} and each scenario:
- θ_v: log OR per 10 minutes in the linear working model (Module A model), averaged over phases;
- ρ_v = exp(θ_v − θ_ref): the Module A estimand;
- κ_v = θ_v / θ_ref: the attenuation of the log OR (not defined under M0). **This is the main descriptive quantity of Module F**, because unlike ρ_v it does not depend on the effect size;
- ψ_v: log OR for ≥ 15 versus < 15 minutes, and its ratio to the reference;
- the E1 spline-contrast ratios (c = 30 and 60 versus r) of Module E.

**True values** are defined separately for each scenario as large-sample values conditional on the fixed base population. They are obtained by fitting the working models to a stacked dataset of 200 independent outcome draws from that population (P3s/P4s use the full P3/P4 population). With 200 copies, the Monte Carlo error of each true value is negligible relative to the performance measures; this is checked and reported.

**Note on the target.** The target is **agreement between processed and full-resolution analyses** (ρ_v), not the causal effect of hypotension. The reference-version working-model estimand is itself a summary: it is not the true effect under nonlinear mechanisms, and is not interpreted as one.

### 3.4 Methods evaluated

1. The v1.1 Module A procedure:
   - linear logistic working model, phase-averaged ratio, v1.1 three-category rule;
   - the dual-reporting rule of §2.4.
2. The ≥ 15-minute dichotomised model.
3. The Module E spline procedure (E1).
4. The regression-calibration prediction exp((λc,v − 1)·θ_ref), where λc,v is the slope from regressing reference exposure on version exposure and the covariates, compared with the true ρ_v.

**CIs in the simulation**
- The 2,000-resample paired bootstrap is too costly for 1,000 replicates per scenario. Instead, the phase-averaged log ratio uses a sandwich (influence-function) variance from the stacked estimating equations of all version–phase fits, clustered by patient.
- **Validation:** in P1–M1 and P1–M5, 100 replicates are also analysed with a 500-resample paired bootstrap, and the two coverages are compared and reported.

### 3.5 Performance measures

For each scenario and version:
- the true κ_v (with its Monte Carlo SE from the stacked truth), which is the main summary of how processing affects each mechanism;
- bias of log ρ̂ relative to the true log ρ;
- empirical SE, mean model-based SE, and their ratio;
- coverage of the 95% CI for the true ρ;
- the proportion of replicates in each decision category (v1.1 rule and §2.4 rule);
- **false reassurance:** among scenarios whose true ρ_v lies outside 0.95–1.05, the proportion of replicates classified "negligible"; also reported for E1 (c = 60), using the E1 margin;
- **false reassurance on the attenuation scale:** among scenarios whose true κ_v lies outside 0.90–1.10, the proportion of replicates in which the v1.1 rule (per 10 minutes) declares "negligible". Under the v1.1 rule a "negligible" verdict is effectively "no difference detected" (§0.3), so this proportion is driven by precision; the simulation quantifies it;
- **false alarm:** among scenarios whose true ρ_v lies within 0.99–1.01, the proportion classified "changed";
- **relative efficiency (primary efficiency measure):** RE_lin,v = (θ_v / SE_v)² / (θ_ref / SE_ref)², where θ is the true log OR per 10 minutes of the linear working model and SE its empirical SE across replicates. This is the ratio of the expected Wald χ² statistics for the association. Because a Wald statistic does not change when the exposure is shifted or rescaled, RE_lin reflects only information lost by processing: RE_lin = 0.8 means the processed data carry about as much information on the association as 80% of the patients would with full-resolution data. RE_lin evaluates the phase-averaged estimator actually used in Module A; averaging over 3–5 phases itself reduces the SE, so RE_lin can be close to or slightly above 1 even when some information is lost (development runs: D1 1.006 and D2 1.003 with θ ratios of 0.985 and 0.950). Not defined under M0.
- **phase-specific relative efficiency** (secondary): RE_lin computed for each phase separately, then averaged over phases. It isolates the information lost by processing from the gain due to phase averaging;
- **spline-contrast efficiency** (secondary): the same ratio for each version's own spline contrast (c = 60 and 30 vs r). It can exceed 1, because processing shifts the exposure scale and a fixed-minute contrast then covers a different part of the curve (§0.4). It is reported as descriptive only;
- **ratio of empirical SEs** (SE_v / SE_ref; secondary, descriptive), reported only to explain the two measures above;
- the absolute error of the λc prediction.

Monte Carlo SEs are reported for every measure.

**Number of replicates:** n_sim = 1,000 per scenario. The MCSE of a coverage near 95% is then ≤ 0.7 percentage points, and the MCSE of any proportion is ≤ 1.6 percentage points.

### 3.6 Development and test runs

- **Development** uses only P1 with M0 and M1, at most 50 replicates per scenario, plus unit tests. For example, under M0 all versions must give log ρ ≈ 0 in truth, and the calibration must reproduce OR 1.10.
- **Test runs** cover all scenarios. They start only after:
  - the code is frozen with a git tag;
  - v2.0 is registered.
- **Seeds:** the base seed for each scenario is 20261012 + scenario index (Appendix below). Each replicate draws from its own L'Ecuyer-CMRG stream, obtained by advancing the base seed's stream by the replicate number, so results do not depend on how replicates are grouped into runs (verified: replicates 1–10 run as one chunk or as two chunks in separate processes gave identical results). The stacked truth (§3.3) uses seed = base seed + 1,000,000. The β calibration uses seed 20261012.

**Appendix to §3.6: scenario index**

| Index | Scenarios |
| --- | --- |
| 1–48 | Populations P1, P2, P3, P3s, P4, P4s (population number 1–6) × mechanisms M0–M7 (mechanism number 0–7), OR 1.10, covariate effects of §3.2. Index = (population number − 1) × 8 + mechanism number + 1; e.g. P1–M0 = 1, P1–M1 = 2, P2–M0 = 9 |
| 49–60 | OR 1.25: P1, P2, P3, P3s, P4, P4s × M1, M5, in that order (P1–M1 = 49, P1–M5 = 50, …, P4s–M5 = 60) |
| 61–64 | γ = 0: P1–M1, P1–M5, P2–M1, P2–M5 |
- Data-generating mechanisms, estimands, methods and performance measures are not changed after test runs begin. All scenarios are reported.

### 3.7 Computation

- A 20-replicate pilot per scenario is timed after the code freeze and before the test runs. The pilot results are not looked at beyond timing and failure counts.
- **Fallback, fixed now:** if the projected total time exceeds 48 hours, n_sim is reduced to 500 for P3 and P4 at full size only, and the MCSEs are reported.
- **Chunked execution:** on the analysis computer, R processes crash intermittently for reasons unrelated to the code (§0.4), sometimes within the first minute. Replicates are therefore run in short chunks in separate R processes, each saving its results, and a completed chunk is never re-run. The β calibration and the stacked truth are also computed in resumable steps, one model fit per step. Before the test runs, a chunk already completed in one run is re-run in a separate process and must reproduce the saved results exactly.
- **Model failures:** non-convergence or separation is counted per scenario and version. Replicates with failures are excluded from the performance measures for that method and reported, and the failure proportion is itself a reported outcome. Each replicate's fits use the v1.1 failure rule plus the stability check of §2.5; failures due to the stability check alone are counted separately.
- **Fits on stacked data (β calibration and truth).** These fits use 100–200 stacked copies of a population (up to about 1.7 million rows for P3). At large β, a few long-exposure patients have simulated probabilities numerically 0 or 1, and glm issues the warning "fitted probabilities numerically 0 or 1 occurred" although the fit has converged with finite coefficients. For these stacked fits only, this specific warning is accepted provided that the fit converged, all exposure coefficients are finite and the stability check of §2.5 is passed; any other warning, or failure of the stability check, stops the calibration for that scenario, which is then reported as not calibrated. This rule was fixed after the smoke tests (§0.4) and before any test run.

### 3.8 Expectations recorded in advance

These are not decision rules. They are written down so that readers can see which results were anticipated:
- **M0:** true ρ_v = 1 for all versions; coverage near 95%; "changed" declared in about 5% of replicates or fewer.
- **M1:** true κ_D3 close to the λc in §0.3, that is, about 0.97 in P3 and about 1.0 in P1 (0.992 in the P1 development run, §0.4).
- **False alarm:** the P1 development run (§0.4) already showed that the v1.1 rule labels D1 and D2 "changed" in most replicates although the true change in the log OR is only 1–5%. The test runs quantify this across populations and mechanisms.
- **Relative efficiency:** earlier drafts expected the D3 and D4 contrasts to be less precise than the reference. The design computations showed that both the SE ratio and the spline-contrast efficiency are below or above 1 for reasons of exposure scale (§0.4). For RE_lin, D1 is expected to be close to 1; D3 and D4 are expected to be below 1 under M1, and lowest under M5. No numerical expectation is set.
- **M5 (short episodes):** κ_D3 well below 1, because D3 loses most of these minutes (84% in MOVER, 57% in VitalDB); expected to be the scenario in which processing matters most.
  - Because the paired design is precise, large attenuation is expected to be declared "changed" (CI excluding 1) in most replicates.
  - False reassurance on the κ scale is expected mainly for moderate attenuation (κ about 0.7–0.9) in the small populations (P1, P3s, P4s). That is where the leniency of the v1.1 margin (§0.3) could matter.
- **M6 (long episodes):** κ_D3 close to 1, unless the β cap binds.
- **M2–M4:** no firm expectation.

### 3.9 How Module F results will be used

- Results are presented as a heat map: true κ_v (and false reassurance) by mechanism × version × population, with all numerical results in the supplement.
- The simulation shows **under which mechanisms** the processing conclusion holds. It is not used to infer which mechanism operates in MOVER or VitalDB, and the real Module A results are not compared with scenarios to "select" a mechanism. The empirical fit of each metric comes from Module H, which is pre-specified separately (§2b.5).

---

## 4. Full-database real-outcome analysis — not performed

A real-outcome replication of the Module A estimand across all surgical specialties (the T8b idea) is not part of this plan. The clinical author judged the case mix too heterogeneous: prolonged-stay definitions differ across specialties and day cases are common outside gastrointestinal cancer surgery. Module F uses the full-database exposure structures with simulated outcomes instead. A specialty-specific follow-up could be proposed separately.

---

## 5. Not planned in this paper

- T3 beyond the registered v1.1 ratio.
- T6: time-to-event analysis of length of stay.
- T7: D5, cuff-type error.
- T8c: beat-to-beat reference from VitalDB waveforms.
- Any INSPIRE analysis.

These may be proposed in later work with their own plans.

---

## 6. Reporting and integrity

**Real-outcome protection**
- Module E, H and I code, and the §2.6 sensitivity models, run with real outcomes only when `U_REAL_OUTCOME=YES_AFTER_OSF_V2` is set. This value is set only after v2.0 is registered.
- Before registration, the code runs only with outcomes permuted across patients, with numerical output masked.
- Module F never reads real outcomes. Its code is checked by an automated test that fails if any outcome file is opened.
- **Duplicate execution of real-outcome analyses.** Because the analysis computer showed intermittent crashes and random read errors in its package library (§0.4), each real-outcome script (Modules E, H, I and the §2.6 sensitivity models) is run twice, in two separate R processes, through the logging wrapper. The two sets of outputs must be identical (numerical differences ≤ 1e-12); run-diagnostic lines (timestamps, run times, within-process retry counts) are logged side by side but excluded from the comparison. Only identical results are used. Any discrepancy is investigated and reported; a run that crashes produces no results and is repeated with the same seeds. All attempts are kept in the run log.

**Code and records**
- **Code freeze:** git tag `u2-prereal-freeze-r1` before any real-outcome or test-simulation run. Any later change is recorded in `deviations.md` with its timing relative to the results.
- **Unchanged files:** R0 and v1.1 outputs are not modified; `99_verify.R` checks R0 outputs against the MD5 manifest after every run.
- **Reporting:** all Module E, H and I estimands, the §2.6 sensitivity models and all Module F scenarios are reported, whatever the results. There is no adjustment for multiple comparisons.
- **Small cells:** MOVER counts < 11 are suppressed in all analysis outputs produced by the code, with complementary suppression. This is a privacy safeguard adopted for this project; the MOVER data use agreement, as recorded in `deviations.md` (9 October 2026), does not itself contain a small-cell clause. Whether exact small counts appear in the manuscript (for example in the participant flow) is decided by the authors before submission and does not affect any analysis.
- **Data use:** no row-level data leave the analysis environment. VitalDB is used under its licence, and MOVER under its data use agreement.

**Software and seeds**
- R 4.6.1, renv lockfile.
- Seed 20261009 for the Module E bootstrap; seeds for Module F as in §3.6.

---

## 7. Decisions needed before registration

| # | Decision | Status |
| --- | --- | --- |
| 1 | Mechanisms in Module F | M0–M7 all included; the clinical author preferred an empirical comparison (Module H) to choosing in advance |
| 2 | E2 margin for the absolute risk difference | ±1 percentage point: the E1 margin translated to the risk scale at a baseline risk of 0.25 (§2.4); descriptive only |
| 3 | Additional effect size (OR 1.25) for M1 and M5 | Yes |
| 4 | Full-database real-outcome analysis | Not performed (clinical author, 12 October 2026) |
| 5 | Module F primary, Module E secondary and descriptive | Yes |
| 6 | Covariate effects in the simulations fixed in advance, with γ = 0 as sensitivity | Yes (§3.2) |
| 7 | Reference point r for Module E | r = 15, confirmed with 200 simulations in each cohort |
| 7f | Module F scenario index, truth and calibration seeds; OR 1.25 in all six populations | Appendix to §3.6 |
| 7g | Loading of P3, P3s, P4, P4s and resumable calibration and truth | Done (U14); P3 n = 8,279, P4 n = 3,247 |
| 7i | Stability check and the stacked-data fitting rule | Added (§2.5, §3.7) |
| 7j | Module E real-outcome branch (E1–E5, figure, knot sensitivity) and the Module I heterogeneity classification in code | Done (U15); permuted-outcome duplicate runs identical |
| 7k | E4 figures corrected to full precision; knot rule reworded; E5 CI source stated; Module I condition (ii) restricted to reportable groups | Done (version 2.0) |
| 7h | Review of v2.0 by the clinical author | The clinical author's requests of 12 October 2026 (covariate diagnostics, metric comparison, tumour-type subgroups, no full-database outcome analysis) are incorporated. The full text is sent to him at registration; registration does not wait for his reply, because its purpose is to time-stamp the plan before any real-outcome analysis. A change he requests before a real-outcome run is registered as an amendment (v2.1) before that run; a change requested after a run is reported as post hoc |
| 7b | Efficiency measure in Module F | RE_lin, the ratio of Wald χ² statistics of the linear association (primary); spline-contrast efficiency and SE ratio secondary |
| 7d | Module I: hepatobiliary interaction; secondary-population groups < 50 | Hepatobiliary main effect only; groups < 50 excluded from the secondary model |
| 7e | H7 when its IQR is 0 | Per 10 minutes, marked |
| 7c | D3 and D4 expected to be "inconclusive" in Module E | Accepted: Module E is descriptive, rules unchanged (§2.4) |
| 8 | Covariate diagnostics | Done (§0.4); rule not triggered. Sensitivity models without duration and without ASA are pre-specified regardless (§2.6) |

---

## References (to be verified before submission)

- Morris TP, White IR, Crowther MJ. Using simulation studies to evaluate statistical methods. Stat Med. 2019;38(11):2074–2102.
- Franklin JM, Schneeweiss S, Polinski JM, Rassen JA. Plasmode simulation for the evaluation of pharmacoepidemiologic methods in complex healthcare databases. Comput Stat Data Anal. 2014;72:219–226.
- Lakens D. Equivalence tests: a practical primer for t tests, correlations, and meta-analyses. Soc Psychol Personal Sci. 2017;8(4):355–362.
- Carroll RJ, Ruppert D, Stefanski LA, Crainiceanu CM. Measurement Error in Nonlinear Models: A Modern Perspective. 2nd ed. Chapman & Hall/CRC; 2006 (regression calibration).
