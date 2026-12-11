# U28 implementation choices (English translation)

This is an English translation of `protocol/U28_implementation_choices.md`, which is in Chinese and is part of the frozen commit (tag `v3-prereal-freeze`; SHA-256 640909a107456abced187a9444abff9354da0fd8d0d0d67b8e1031610d548763, listed in Appendix E). If the two differ, the Chinese file governs.

**Basis.** `protocol/OSF_protocol_v3.0_registration.md` (after the revision of §5 step 3; MD5 893fa6ddcf3932190a55c39aef724060) and the U28 instruction.

**What is listed.** Each item is one of three things:
- an implementation detail that the protocol does not specify word for word, chosen by Claude (the analysis agent);
- a conflict between the instruction and the protocol;
- a problem found in the checks before freezing.

Code locations are given in parentheses.

**Confirmation.** On 22 October 2026 the author confirmed the list before freezing. Items 2.4, 3.4, 3.6 and 3.12 were revised as the author requested (2.4 was then corrected once more by the author); all other items stand as written.

## 1. Conflicts between the instruction and the protocol, and problems found before freezing

1. **Order of steps in Module M.** The instruction listed the window before the readings; protocol §5 has readings (step 1) before the window (step 2). Implemented as in the protocol. Section 3, item 3 of the instruction itself also states that readings are screened first and the window start is then located on valid readings.
2. **MOVER timestamps.**
   - A check before freezing (test M18) found 961 records in population C that do not fall on whole minutes. They are in 104 cases, and all are manually entered cuff records ("BP", "MAP (mmHg)").
   - Claude, with the author's authorisation, revised protocol §5 step 3 and changed "MOVER timestamps" to "most MOVER timestamps" in §3. On the specification side, timestamps are assigned to their minute after the window has been located on exact timestamps; the engine side keeps exact timestamps.
   - Implemented in `R/U28_lib_m.R::m_points` (floor_min); covered by test M19.
3. **Appendix C.**
   - The instruction asked for the page to be saved as HTML with curl; the protocol asks for the full page to be archived as a PDF.
   - The MPOG page requires login for automated access and in the author's browser, so it could not be archived.
   - By the author's decision, `protocol/appendix_C_fallback.md` (MD5 44a9a6641dd5e5e95cdf145e1c464e9b) is placed in the registration copy verbatim, with no change to its text.
   - Translator's note: after the freeze, the title of that file was corrected (new MD5 96e6bbfae2e9af6ce628e654afb1daec). This is recorded in deviations.md; the frozen Chinese list was not changed.
4. **Scheduling of the masked runs.**
   - The first scheduler, written in R (`R/U28_drill.R`, since deleted), did not complete when launching child processes.
   - The nine tasks were then each launched separately from bash in masked mode. All completed; only completion flags were viewed.
   - Scheduling was moved to bash (`R/U28_drill.sh`, up to 8 attempts per task).
5. **A code error found with synthetic data before the masked runs.** VitalDB labels its cuff source `nibp`, while the engine recognised only `cuff`, so cuff-only VitalDB cases had zero coverage. The error was found by end-to-end check P5, which compares the engine side only: the VitalDB engine combination must reproduce the v1.1 exposure case by case. The check passes after the fix.

## 2. Module M (protocol §5; `R/U28_lib_m.R`)

1. **VitalDB readings.** The per-minute median series derived from the native signal, with minute cells `floor(sec / 60) * 60` relative to casestart, as in the v1.1 VitalDB exposure. The specification window start is located on this series (protocol §5: "In VitalDB, "recorded readings" means the per-minute series"). Step 3 does not change VitalDB values.
2. **Specification window.**
   - MOVER start: the later of anaesthesia start and patient in room; if one is missing, the other is used. If both are missing, the window is undefined and the case is left out of the specification-side comparisons, and counted.
   - MOVER end: patient out of room, otherwise anaesthesia end. The window is undefined if the end is not after the start.
   - VitalDB: start at the later of anestart and casestart; end at caseend.
3. **Five-minute (D3) grid.**
   - The grid is anchored at the start of the window in use. On the MOVER specification side this is the whole minute containing the start, so that median windows and minute-assigned readings share the same minute grid.
   - v1.1 Module A anchored the grid at the first valid invasive reading; here the window start is itself the time of a reading.
   - Observed time and the validity rule are those of Module A, unchanged: `readings_to_iv`, in which an arterial value covers at most 120 seconds, and `window_medians`, which requires at least 240 seconds observed and at least one reading in the window.
4. **Combining D3 medians with cuff values** (confirmed and then corrected on 22 October 2026).
   - **Value in each minute.** The candidates are the valid five-minute median covering that minute and a cuff value recorded in that minute. Under the specification rule, the higher is used.
   - **Carry-forward** (protocol §5 step 6). A value is carried from its timestamp until the earliest of three points: the next minute with a recorded value, the carry-forward limit, or the window end.
     - A minute covered by a median counts as a recorded value. Carry-forward stops there and does not jump over it to fill later time.
     - Medians themselves are not carried forward.
   - **Consequences.**
     - A cuff value inside a median window affects only its own minute.
     - An invalid window after a median window is covered only if a cuff value is recorded within it; otherwise it counts in U.
   - **Code and tests.**
     - Implemented in `m_segments_d3`.
     - Test M20: a cuff value in the middle of a median window gives H = 4 and U = 5.
     - Test M21: a cuff value recorded in an invalid window is carried for up to 5 minutes and stops at the next valid median window.
5. **Engine source rule applied within the specification window** (the "engine source" arm of the eight combinations). The invasive condition (at least 10 valid invasive records, counted before records with the same timestamp are combined) is counted within the specification window in use.
6. **Item 1, specification minutes against the engine.** Report the median, IQR and mean of specification minutes minus engine minutes, in all cases with a defined specification window.
7. **Exclusion sensitivity analysis.** "First valid MAP in the specification window" is the higher of the two sources at the start time (on MOVER, the same minute after assignment to minutes). Item 1 is repeated after excluding cases where this value is below 65 mmHg.
8. **Item 3, "every path through the factorial".**
   - Each of the eight combinations is compared with the specification combination (higher value, 5 minutes, full resolution).
   - The 12 paths that change one rule at a time are also reported, each with reclassification, net difference with CI, and kappa.
9. **Item 4.** Covers the following:
   - the engine and specification combinations (all cases, arterial-line cases, other cases);
   - D3 at five window starts (arterial-line cases);
   - the eight combinations (arterial-line cases).

   For each, and for both boundaries (>15 and ≥15), report the number and proportion of cases flagged regardless of the gaps, not flagged regardless of the gaps, and indeterminate, and the range of the flagged proportion.
10. **Arterial-line cases.** Cases meeting the engine condition within the engine window: R0 320, population C 534, VitalDB 745 (asserted in the code). Items 2 and 3 are computed only in these cases.
11. **Bootstrap and kappa.**
    - Bootstrap: 2,000 patient-level resamples, percentile intervals. The seed of each comparison is 20261101 plus the comparison's index (fixed).
    - Kappa: Cohen's kappa, set to missing when the expected agreement of the two classifications is 1.
12. **Checks of the engine combination.** Each run first asserts that the engine combination reproduces, case by case, the frozen engine minutes and the arterial-line counts; otherwise it stops. The frozen engine minutes are:
    - R0: exposure_ioh;
    - population C: H1 of c0b-exposure-r3;
    - VitalDB: the v1.1 method.

## 3. Module C1 (protocol §4; `R/U28_lib_c1.R`, `R/U28_c1.R`)

1. **Firth failure.** Any of the following counts as a failure:
   - an error;
   - logistf's convergence measures (the three `conv` values) exceeding their default tolerances (lconv, gconv, xconv);
   - the full model reaching its iteration limit;
   - the constrained model used for the P value (the Null model column of `pl.iter`) reaching its iteration limit;
   - a non-finite coefficient or P value.

   Warnings from logistf, such as a non-converging profile CI, do not count as failures, because the test uses only the point estimate and the P value.
2. **Logistic stability check.** It is applied to every exposure term in the model; in CH2 model b these are the indicator and the minutes. Wald SEs use the expected information matrix at convergence.
3. **Firth fallback for CH2.**
   - If logistic model a or b fails, only model b is refitted with Firth regression; model a is not refitted.
   - The P value is the profile penalised likelihood ratio for the minutes coefficient in model b. This equals the test of b against b with the minutes coefficient fixed at 0, with the same penalty.
   - The CI is the profile-likelihood CI.
4. **When CH1 is not confirmed.**
   - The other three hypotheses are recorded as "not tested", even if their event counts would have led to skipping.
   - An additional column records whether each would have been skipped by event count (`skip_by_event_count`; added after confirmation on 22 October 2026; test C11).
   - Their estimates are still reported; for fewer than 45 events, the estimate is the exploratory Firth estimate with the core set.
5. **Skipped hypotheses and O4.** O4 also chooses its adjustment set by the event thresholds. With fewer than 45 events, only the exploratory Firth estimate with the core set is reported.
6. **Compatibility ratio** (revised after confirmation on 22 October 2026).
   - The R0 log OR and SE are the full-precision values of the same models, all taken from the U26 result files (`derived_local/U14_double/U26_real2/run1` and `run2`, `U26_results.rds`; the two runs are asserted to be identical). For the primary outcome, the model in these files is the linear full model of the R0 primary analysis itself.
   - The two-decimal constant table in the protocol is used only for display, and the full-precision values are asserted to round to it (`r0_ref_load`; test C9; 99_verify V28a).
   - If population C uses Firth while the corresponding R0 reference is not a Firth estimate (CH1, CH2, CH3a, O4), the ratio is recorded as "pending U29: the corresponding R0 model refitted with Firth (post hoc)".
7. **AIC comparison for O1.**
   - The ≥15-minute and >15-minute indicators are each compared, with logistic models.
   - Bootstrap: 2,000 patient resamples. Report the 2.5th percentile, median and 97.5th percentile, and the proportion with ΔAIC ≥ 2. The number of failed resamples is reported.
   - "Distinguishable" means |ΔAIC| ≥ 2.
8. **Secondary analysis 2 (splines).**
   - `Hmisc::rcspline.eval(inclx = TRUE)` with knots at 1, 15 and 73.9 minutes.
   - Report the overall Wald P for the two spline terms (2 df) and the ORs at 15, 30 and 60 minutes against 0 minutes.
   - Not fitted for a skipped outcome.
9. **Secondary analysis 3 (≥30 minutes vs linear).** O2 and O4, with the adjustment sets of the main analysis, by ΔAIC. Not done for a skipped outcome.
10. **Secondary analysis 4 (subgroups, O1 only).**
    - Subgroups: gastrointestinal procedures (the gastrointestinal broad group, 577); malignant indication (any malignancy, r3 definition, 830); arterial-line cases (534).
    - Columns of the full set that are constant within the subgroup are dropped.
11. **Secondary analysis 5.**
    - Minutes under the specification combination (specification window, higher value, 5-minute carry-forward, full resolution), per 10 minutes, replace engine minutes.
    - Cases without a defined specification window are excluded.
    - Module M runs first within the same run.
12. **Secondary analysis 6 (E-values;** revised after confirmation on 22 October 2026**).**
    - If an outcome's observed event proportion is 15% or more, the OR is first converted to an approximate risk ratio by the square-root transformation; O1 is always converted. Below 15%, the OR is used as for a rare outcome.
    - The observed proportion and the rule used are written to the output for each outcome (test C10).
    - The E-value is 1 when the confidence interval crosses 1.
13. **Secondary analysis 7.**
    - The 33 patients with in_n4 = 1 are excluded, and the adjustment sets of the main analysis are kept.
    - A hypothesis skipped in the main analysis still receives the exploratory Firth estimate with the core set.
14. **Outcome quantities.**
    - In-hospital death: DISCH_DISP equal to Expired, as in the R0 code. When disposition is missing, death is coded 0.
    - Postoperative stay: computed in hours. The 75th percentile is equivalent to one computed in days.
    - O2: missing when disposition is missing.
    - O3: the U24 pairing of further procedures in the same admission, plus the U24b H2c rules. O3 is missing when stay cannot be computed.
15. **Permutation in the masked runs.**
    - The four outcome quantities (stay in hours, in-hospital death, disposition class, return to the operating room) are permuted together as one row across patients, with seed 20261022.
    - Procedure group, exposure and covariates are not permuted.
16. **Event-count log.**
    - Content: events, denominators and exclusions for O1–O4, with counts by reason for exclusion. The reasons are deaths and survivors with an uncomputable stay, missing disposition, missing O3 and missing O4.
    - The file name carries the date (eventcount_YYYY-MM-DD.log).
17. **Real-mode key.**
    - `U_REAL_OUTCOME = YES_AFTER_OSF_V3` is set only in U29, after registration.
    - Masked mode must be set by the drill script, and its output can be written only under u28_masked/.

## 4. Module L (protocol §6; `R/U28_lib_l.R`, `R/U28_l.R`)

1. **Cases and case duration.** The primary contrast uses cases with a defined specification window. "Case duration" in the descriptive items is the length of the engine window.
2. **Lowest MAP and episodes.**
   - "Lowest one-minute MAP" is the minimum of the reference-rule series, one value per time point.
   - "Episodes" are runs below 65 mmHg after joining touching segments. The number of episodes and the longest episode in minutes are reported.
3. **Secondary contrast.**
   - Reference: the specification at full resolution, used for lowest MAP, episodes and minutes below 55.
   - Comparison: five-minute medians at window start 0, used for U.
4. **Adjusted model.**
   - Logistic regression.
   - Firth regression (logistf, without profile CI) is used instead when a group has zero events, or when the logistic model fails the v1.1 rule or the stability check (applied to each group indicator). A Firth model that does not meet its convergence criteria is a model failure.
   - A group with zero events is described only.
   - Standardised risks are also reported for the two concordant groups, except groups with zero events.
5. **g-computation.**
   - Every patient in the cohort is set to each group in turn, and the predicted risks are averaged.
   - CIs: 2,000 patient bootstrap resamples with refitting, percentile intervals. Failed resamples are reported.
6. **ORs for the flags.**
   - One model per rule: the flag plus the core covariate set, with no minutes term. Logistic, with Firth if it fails.
   - The CIs of the ORs are bootstrap percentile intervals. The ratio of the two ORs uses the same resamples (paired bootstrap).
7. **Reconstruction checks.** Each check is made before permutation, and any mismatch stops the run.
   - R0: O1 is rebuilt from the outcome quantities with the R0 code (procedure types with fewer than 30 cases combined as "other"). It is checked case by case against `primary` in analysis_data.
   - VitalDB: O1 is rebuilt with the v1.1 method in the 1,363 primary-population cases. It is checked case by case against `primary` in v2.0 pop_VDB (1,326 complete cases).
8. **R0 O2–O4.**
   - O2: non-home discharge, R0 classification.
   - O3: U24b H2c.
   - O4: U26 H4c (death, O3 or O2).
9. **VitalDB.**
   - Descriptive items: all 1,363 primary-population cases.
   - Adjusted models: the 1,326 complete cases, with age, ASA class, procedure group, approach and log case duration.

## 5. Masked runs and appendices

1. **What the masked runs compare.** The SHA-256 hashes of the result files only, not the logs or completion flags. Warnings unrelated to the data occur at random on this machine, so logs differ between runs.
2. **The 40 malignancy names in Appendix A.**
   - The list is the one reviewed at the time: the r2 population (1,691 cases) under the r2 definition, built as in `R/UC0b2_exposure.R` lines 95–102.
   - Exact counts are recomputed.
   - Names matched by the exclusion terms added in r3 ("hypertens", "increased cancer syndrome") are marked.
3. **Analysis files listed in Appendix E.** All U28 scripts, the library files they source, the U28 tests, the protocol and this list. SHA-256 hashes are computed from the file contents in the frozen commit, independent of line endings in the working copy.
