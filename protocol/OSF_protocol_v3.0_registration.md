# Supplementary protocol v3.0 (registration copy)

**Title.** Measurement robustness of the 15-minute intraoperative hypotension indicator and its association with postoperative outcomes: recomputation under the published specification, reclassification, and confirmation in independent patients (supplementary protocol v3.0 to osf.io/4dp58 and osf.io/dujma).

## 1. Background

**The measure.** Current quality measures for intraoperative hypotension count the cumulative time with mean arterial pressure (MAP) below 65 mmHg and flag cases at about 15 minutes. MPOG BP-03 flags cases with more than 15 minutes; the ePreop31 measure, which is eligible for the US Merit-based Incentive Payment System (MIPS), counts 15 minutes or more in its 2026 specification. BP-03 applies to adult anaesthetics without an exclusion for emergency cases. Its public page lists no exclusions, but its revision history records exclusions concerning obstetric anaesthesia, valid measure duration and a preoperative baseline mean blood pressure (with the first in-room value as backup); these are not publicly defined. A risk-adjusted measure for comparing clinicians has been developed and evaluated separately (Christensen et al., Anesth Analg 2021). This protocol concerns the case-level indicator: whether it depends on how blood pressure is recorded and computed, and how it relates to outcomes. With minute-level data the two boundaries differ: 13 of the 730 R0 patients had exactly 15 minutes.

**Related work.**
- In 419 open abdominal operations, downsampling continuous arterial pressure to one value every 15 seconds overestimated the number of hypotensive events, cumulative hypotension time and area under the threshold (relative bias 27.0%, 30.0% and 10.8%; Jacobsson et al., IEEE J Transl Eng Health Med 2026). That study did not examine a quality-measure classification or outcomes.
- Recording frequency differs between public anaesthesia databases (Huber et al., Anesth Analg 2025), and cuff inaccuracy can misclassify intraoperative blood pressure (Kim et al., Hypertension 2025).
- We found no study that recomputed the case-level 15-minute indicator under its published specification, traced which rules change the classification, or linked reclassification to outcomes.
- Full references are listed after §9.

**What is already known.** The investigators know the results of the following analyses, all in the MOVER gastrointestinal cancer cohort (R0, n = 730) unless stated otherwise:
- the primary analysis (R0), specified in a protocol committed to a local git repository before the exposure–outcome association was examined; it was not publicly registered;
- two registered supplementary plans, v1.1 (osf.io/4dp58) and v2.0 (osf.io/dujma), which also used VitalDB (Seoul National University Hospital);
- post hoc analyses U23, U24, U24b, U24c and U26 (git tags u23-real-r1 to u26-real-r1);
- a power simulation for this protocol with simulated outcomes only (U27, tags u27-power-r1 and u27-power-r2);
- feasibility checks and an exploratory screening of time of day against postoperative outcomes in other adult MOVER operations (N1–N5, kept in a separate repository). None computed any hypotension or vasopressor measure.
  - N1 and N2 (20 October 2026, before population C was defined) tabulated overall outcome totals, missing-data proportions and monitoring coverage (cuff and arterial MAP coverage and reading intervals) in all adult operations, in emergency abdominal cohorts and in all non-elective operations. Nothing was broken down by time of day.
  - N3 classified urgency and tabulated case numbers by time of day; it read no outcomes.
  - In N4 and N5, outcomes were read by time of day in a random half of patients; one signal was then tested in the other, sealed half and was not confirmed. This screening excluded R0, C0 and the r1 definition of population C.

**Findings that motivate this protocol** (each labelled with its status)
1. **Primary analysis.** Cumulative minutes with MAP < 65 mmHg were associated with prolonged postoperative stay or in-hospital death (spline overall P = 0.004; linear OR per 10 minutes 1.10, 95% CI 1.04–1.17).
2. **Harder outcomes.**
   - Non-home discharge was a pre-specified secondary outcome of the local R0 protocol: OR 1.11 (1.05–1.18) in the pre-specified reduced model, and 1.12 (1.05–1.20) post hoc in the full model including case duration (R0 classification).
   - Return to the operating room for a surgical procedure was examined post hoc (U24b): Firth OR 1.14 (1.04–1.23); 29 events.
3. **Post hoc, exploratory.** No clear threshold was identified: a three-segment model fitted worse than a straight line.
4. **Post hoc.** An indicator of ≥15 minutes fitted the primary outcome worse than linear minutes (ΔAIC +10.6) and added no information beyond them. Conversely, linear minutes added information beyond the indicator (OR per 10 minutes 1.12, 1.04–1.20; likelihood-ratio χ² 11.2). Better fit of a continuous summary shows that it retains more information about outcome risk. It does not by itself show that a threshold indicator is unsuitable as a quality measure; that also depends on feasibility, discrimination between providers and case-mix adjustment.
5. **Processing, engine-based.**
   - In the registered Module A (MOVER arterial-line population, n = 320; VitalDB arterial population, n = 745), five-minute median processing left the per-10-minute OR essentially unchanged (ratio 0.995 and 0.997), whereas about 7–8% of patients changed side of a 15-minute cut-off.
   - Post hoc, in the MOVER arterial-line population, the proportion with ≥15 minutes fell from 55.6% to 49.7% (−5.9 percentage points; −9.4 to −5.9 across window starts).

**Why a new protocol.**
1. Findings 2 (return to the operating room), 3 and 4 were generated after the data were examined, and finding 1 comes from a protocol that was not publicly registered. All require confirmation in independent patients (Module C1).
   - Population C is drawn from the same database and institution as R0, without shared patients. This is a confirmation in independent patients, not an external validation.
   - It extends the question from gastrointestinal cancer surgery to major abdominopelvic surgery.
2. All earlier analyses used our own exposure engine rather than the published measure specification (Module M).
3. No analysis has asked whether the patients whose classification depends on the rules differ in outcome risk (Module L).
4. Whether the measurement findings reproduce in a second database with a different recording system is examined in VitalDB (Modules M and L).

## 2. Data and populations

MOVER EPIC (UC Irvine): dates are shifted per patient. VitalDB: PhysioNet version 1.0.0, as in v1.1 and v2.0.

### Population C (MOVER; Modules C1, M and L)

- **Who.** Adults undergoing inpatient major abdominopelvic resection, first eligible operation per patient. Patients in R0 are excluded by MRN, so the two cohorts share no patients.
- **Procedures** (Appendix A):
  - gastrointestinal: R0 procedure rules without the cancer criterion;
  - urological: cystectomy, nephrectomy (excluding donor nephrectomy), nephroureterectomy, radical or robot-assisted prostatectomy (excluding transurethral, simple and suprapubic or retropubic subtotal prostatectomy);
  - gynaecological: abdominal or radical hysterectomy, exenteration, cytoreductive surgery;
  - HIPEC.
- **Exclusions:**
  - bariatric, transplant and donor operations;
  - outpatient surgery;
  - inadequate intraoperative blood-pressure data (R0 rule);
  - dialysis or end-stage kidney disease.
- **Size.** n = 1,690 (revision r3; 1,691 in r2 before removal of one subtotal prostatectomy).
  - Exposure and covariates were computed blind to outcomes (tags c0b-exposure-r1, c0b-exposure-r2 and c0b-exposure-r3).
  - Any malignancy was recorded in 830 patients (49.1%).
- **Earlier outcome information involving these patients.**
  - **U24b totals.** 1,408 of the 1,690 index operations were among the 1,966 operations whose aggregate outcome totals were tabulated, without any exposure, in the U24b feasibility check (§9). Counting patients whose other operation was in that set, 1,421 of the 1,690 patients were included. None of the 79 prostatectomies was included, because that check did not search for prostatectomy.
  - **N1 and N2 totals.** Overall outcome totals were tabulated without any exposure or time-of-day breakdown in the N1 emergency abdominal cohorts and the N2 non-elective population (§1).
    - No index operation of population C was in an N1 cohort. 44 patients had another operation in the name-based bowel-obstruction cohort; the other N1 cohorts each contained fewer than 11 patients.
    - 119 patients had an operation in the N2 non-elective population, and for 48 of them this was the index operation.
  - **Time-of-day screening.** Revision r2 added 34 patients, of whom 33 remain in r3 (15 in the N4 exploration half and 18 in the sealed half). They had been included in the N4/N5 screening, because that screening excluded only the r1 population.
    - Their outcomes contributed only to aggregated comparisons by time of day across more than 45,000 operations.
    - They were never linked to any hypotension measure.
    - They are retained. A sensitivity analysis excluding them is pre-specified (secondary analysis 7).
  - Apart from these aggregate uses, no outcome of any patient in population C has been examined. Before registration, outcomes are also read into memory in the masked runs of §7, in which they are permuted across patients, nothing is displayed, and the output is deleted unopened.

### R0 (MOVER; Modules M and L, post hoc for L)

The R0 cohort (n = 730) as analysed. Its outcomes are known; Module L analyses in R0 are therefore post hoc and exploratory.

### VitalDB (Modules M and L, post hoc for L)

- **Who.** The v1.1 primary population (colorectal, gastric and pancreatic resections; n = 1,363; 1,326 with complete covariates) and its arterial population used in Module A (n = 745; 738 with complete covariates). Module M uses all cases; the adjusted models of Module L use complete cases.
- **Reference rule.** The engine counterpart in VitalDB is the v1.1 VitalDB exposure. It applies the same code and rules as in MOVER over the anaesthesia window (anaesthesia start to end), to a per-minute series in which each minute takes the median of the valid values in that minute.
- **Data used.** Module M uses exposure data only. In Module L, only the v1.1 primary outcome is available (prolonged stay above VitalDB's own procedure-specific 75th percentile, or in-hospital death); it is already known, so Module L in VitalDB is post hoc and exploratory.
- **Window and source fields** (feasibility check U27b, exposure data only):
  - VitalDB has no patient-in-room or patient-out-of-room field. Recording start and end (casestart, caseend), anaesthesia start and end, and operation start and end are recorded for all 1,363 cases. Anaesthesia start preceded recording start in 95.5% of cases (median 11.9 minutes earlier).
  - Arterial MAP was present in 749 cases (55.0%) and cuff MAP in 1,263 (92.7%). Among the 745 arterial cases, 645 (86.6%) also had cuff MAP, and 582 had at least one minute with both (median 5 such minutes, IQR 4–8).
  - The median interval between cuff readings was 2.5 minutes. VitalDB holds the last cuff value between measurements, and our extraction kept a cuff value only when it changed. Identical consecutive measurements therefore merge (about 6% of measurements in an earlier check), so under a 5-minute carry-forward both uncovered time and counted cuff minutes are biased in VitalDB. Cuff-based VitalDB results are read with this caveat, and the main VitalDB comparisons are in arterial-line cases.

### Arterial-line cases (one definition throughout)

An arterial-line case meets the engine's condition for using the invasive source: at least 10 arterial flowsheet records within the window that yield a MAP of 20–200 mmHg, counted before records with the same timestamp are combined, so that a mean-pressure record and a systolic/diastolic record at the same time count as two. Counting distinct timestamps instead gives the same 320 R0 cases.
- R0: 320 patients, the Module A population.
- Population C: 534 patients (31.6%; C0b r3 report and U27b).
- VitalDB: the Module A arterial population (n = 745): cases of the primary population with at least 10 arterial per-minute values within the anaesthesia window. The primary population itself required at least 10 per-minute values of the selected source and monitoring for at least 50% of the anaesthesia time.

At least one invasive reading was present in 321 of the 730 R0 patients (44.0%). In R0 the two counts differ by one patient; in population C they coincide.

## 3. Exposure and measures

### Exposure engine (C1 and the reference rule in M and L)

Cumulative minutes with MAP < 65 mmHg within the operating-room window (falling back to anaesthesia start and end when operating-room times are missing), computed with the R0 engine, frozen at tag c0b-exposure-r3. The engine applies artefact rules and chooses one source for the whole case: the invasive source when the condition in §2 is met, otherwise the cuff. Readings with the same timestamp are combined into one value: the directly recorded MAP is used when present, and the median is taken. Each value is carried forward from its timestamp until the earliest of the next reading, 15 minutes later, or the window end. Time in a gap beyond 15 minutes is not counted in any category, and readings before the window start are not carried into it. From this the analyses derive:
- the indicator of 15 minutes or more (ePreop31 boundary), used in CH2;
- the indicator of more than 15 minutes (BP-03 boundary), used in the descriptive comparison and as the reference rule in Module L.

### Published BP-03 specification (M, L)

The measure is re-implemented from the public MPOG specification, accessed 2026-10-21:
- **Window.** It starts at the first valid reading of either source (after artefact removal) at or after the latest of anaesthesia start and patient in room; data-capture start is not available in MOVER. It ends at patient out of room, falling back to anaesthesia end if that time is missing. The specification states "first BP reading after"; ties at the boundary are common because most MOVER timestamps fall on whole minutes, and "at or after" is used.
- **Values.** Artefact values are removed using the R0 artefact rules; MPOG's own artefact phenotype is not public in full.
- **Overlap.** When invasive and non-invasive MAP are both present, the higher value is used.
- **Gaps.** The last MAP is carried forward for at most 5 minutes across a gap.
- **Classification.** A case fails if cumulative minutes below 65 mmHg exceed 15. A boundary of 15 minutes or more is a sensitivity analysis.

The specification does not state the order in which the overlap and gap rules are applied. The order used here is fixed in the processing algorithm in §5.

The re-implementation is labelled "approximation of the published specification".

In VitalDB, which has no patient-in-room or out-of-room field, the window follows the specification's fallback order with the fields available:
- it starts at the first valid reading of either source at or after the later of anaesthesia start and recording start (data-capture start);
- it ends at recording end (data-capture end).

This is a further approximation and is stated as such. The VitalDB engine counterpart keeps the v1.1 anaesthesia window.

**Feasibility in MOVER (exposure data only, 2026-10-21).**
- Anaesthesia start, patient in room and patient out of room are recorded for more than 98.5% of R0 and more than 99.3% of the r2 population (n = 1,691).
- Among cases with any invasive MAP, both sources were recorded in the same minute at least once in 96.6% of R0 and more than 97.9% of r2 cases, with a median of 18 (R0) and 17 (r2) such minutes per case.
- These figures count recorded minutes only. With carry-forward, a cuff value is available in most minutes, so the effect of the higher-value rule depends on the order of operations (§5).

## 4. Module C1 — confirmation of outcome validity (population C)

### Outcomes

- **O1. Prolonged postoperative stay or in-hospital death.**
  - Prolonged stay means postoperative stay above the 75th percentile of its procedure group, computed within population C. This is analogous to R0, which used procedure-type-specific 75th percentiles.
  - Postoperative stay runs from leaving the operating room to discharge.
  - In-hospital death counts as an event.
  - As in the R0 code:
    - the stay is missing if the discharge time is missing or earlier than leaving the operating room;
    - the 75th percentile uses R's default quantile algorithm (type 7) among patients with a computable stay, including those who died.
  - R0 had no patient with an uncomputable stay. In population C, a patient with an uncomputable stay who died in hospital counts as an event; other such patients are excluded from O1. Both groups are counted and reported.
  - The eight procedure groups are fixed before outcomes are read (r3 counts, total 1,690):

    | Group | n |
    |---|---|
    | colorectal | 413 |
    | upper gastrointestinal | 45 |
    | hepatopancreatobiliary | 119 |
    | cystectomy | 57 |
    | nephrectomy or nephroureterectomy | 341 |
    | prostatectomy | 79 |
    | hysterectomy | 413 |
    | exenteration, cytoreduction or HIPEC | 223 |

  - Hepatobiliary resections are combined with pancreatic resections because they are too few to stand alone (24 cases in r2).
- **O2. Non-home discharge among survivors.** Disposition not beginning with "Home". This is the R0 pre-specified classification, under which discharge to hospice at home is non-home. As in the R0 code, patients with a missing disposition and patients who died are excluded from the denominator. Missing dispositions are counted and reported.
- **O3. Return to the operating room for a surgical procedure during the index admission.**
  - A further procedure record for the same patient after leaving the operating room and before discharge.
  - Excluded: minor procedures (as in the U24 sensitivity definition), and interventional radiology, endoscopic, drain-insertion and other non-operative procedures.
  - This is the U24b H2c definition; the excluded names are listed in Appendix B.
  - The name rules were derived in gastrointestinal surgery and are applied mechanically to all procedure names, including urological and gynaecological ones. No outcome-based review of names is made before registration. Any later clinical review of the name rules is reported as a sensitivity analysis and does not change this definition. MOVER is de-identified and provides no medical records, so O3 cannot be validated by chart review; any such review is described as a plausibility review of procedure names.
  - If the discharge time is missing or earlier than leaving the operating room, O3 is missing and the patient is excluded from O3; such patients are counted and reported. (R0 had none.)
- **O4. Composite.** In-hospital death, O3 or O2.
  - O4 is an event if any component is an event, and a non-event only if every component is a known non-event. Otherwise it is missing, and the patient is excluded from O4 and counted.
  - Acute kidney injury is not included, because creatinine is measured in a minority of patients and unmeasured cases cannot be treated as event-free.
  - O4 differs from the R0 composite (U24 H4), which used any further procedure and an AKI component. Its R0 counterpart is U26 H4c (post hoc).

### Covariates

Covariate sets contain covariates only; each model adds its exposure term(s).

- **Full covariate set** (19 df):
  - age (linear); sex; ASA class (1–2, 3, 4–5; 2 df);
  - procedure group (eight groups; 7 df); approach (open vs minimally invasive); log case duration;
  - hypertension; diabetes; chronic kidney disease; anaemia; any malignancy;
  - non-elective status (C0b definition; Appendix A).
- **Core covariate set** (8 df):
  - age (linear); ASA class (2 df); log case duration; approach;
  - procedure in four broad groups (3 df): gastrointestinal (colorectal, upper gastrointestinal, hepatopancreatobiliary; 577); urological (cystectomy, nephrectomy or nephroureterectomy, prostatectomy; 477); hysterectomy (413); exenteration, cytoreduction or HIPEC (223).
- A model with linear exposure therefore has 20 df with the full set and 9 df with the core set. "Full set" and "core set" below refer to these covariate sets.
- Case duration is kept in every set. It reflects both the opportunity for hypotension to accumulate and surgical complexity, and dropping it would make the estimates not comparable with R0.

**Any malignancy.** This is defined from diagnoses of the index visit or any diagnosis record of the patient:
- ICD-9 140–208, ICD-10 C00–C96, or a diagnosis name containing malignant, carcinoma, cancer, sarcoma, lymphoma, leukemia, myeloma, melanoma or neoplasm debulking;
- names containing history of, family history, benign, in situ, uncertain, screening, hypertens or increased cancer syndrome are excluded.
- The 40 most frequent names were reviewed (Appendix A). The definition is broader than R0's gastrointestinal-cancer criterion, which fewer than 4% of population C meet.

Under these coding rules the analysis matrix of population C has no missing values: comorbidities and malignancy are coded as absent when no qualifying diagnosis is recorded. Unrecorded conditions are therefore classified as absent, which may misclassify some patients.

### Confirmatory hypotheses

| | Outcome | Null hypothesis | Model and test |
|---|---|---|---|
| **CH1** | O1 | OR per 10 minutes = 1 | Logistic regression: linear minutes + full set; Wald test and Wald CI |
| **CH2** | O1 | Given the ≥15-minute indicator, linear minutes add nothing (coefficient = 0) | Likelihood-ratio test (1 df) of model b (indicator + linear minutes + full set) against model a (indicator + full set, no minutes term); Wald CI for the minutes coefficient |
| **CH3a** | O2 | OR per 10 minutes = 1 | Logistic regression, adjustment set chosen by the event rule; Wald test and Wald CI |
| **CH3b** | O3 | OR per 10 minutes = 1 | Firth logistic regression, adjustment set chosen by the event rule; penalised likelihood-ratio test and profile-likelihood CI |

- **After a Firth fallback** (below), the test is the penalised likelihood-ratio test and the CI is the profile-likelihood CI.
- **Two-sided tests, directional confirmation.** All tests are two-sided. A hypothesis is confirmed only if the procedure below rejects it and the estimate lies in the direction seen in R0 (OR > 1; for CH2, a positive coefficient for minutes). Each confirmation is therefore at most a one-sided 0.025-level decision.
- **Scope of CH2.** CH2 asks only whether, once it is known whether a patient reached 15 minutes, the number of minutes still adds information about the outcome. It does not show that risk rises monotonically, that no biological threshold exists, or that a 15-minute quality indicator is invalid.

**Multiplicity: CH1 as gatekeeper, then Holm.**
1. CH1 is tested at α = 0.05. If CH1 is not confirmed, CH2, CH3a and CH3b are not tested; their estimates are reported as descriptive.
2. If CH1 is confirmed, the hypotheses among CH2, CH3a and CH3b that are not skipped (below) are tested with Holm's procedure at a total α of 0.05:
   - Order the k P values from smallest to largest.
   - Reject the j-th while P(j) < 0.05 / (k − j + 1).
   - Stop at the first non-rejection; the remaining hypotheses are not rejected.
   - A rejected hypothesis whose estimate is in the wrong direction is not confirmed, but the procedure continues.
   - A hypothesis whose model fails (below) enters with P = 1.
3. **Familywise error.** CH1 is tested at full α, and the second family is entered only if it is rejected; Holm controls the familywise error within that family under any dependence. Together the two steps control the familywise error rate for the point null hypotheses at 0.05. A false confirmation of a positive association when the true association is negative would also require a directional error; for Holm this is guaranteed to be controlled only under independence (Shaffer 1980). U27 included no scenario with a negative association, and one is added to the pre-freeze tests (§7).
4. **Choice of this procedure.** It was chosen before registration in a simulation with simulated outcomes only (U27), and the choice was confirmed when the simulation was re-run with the registered procedure grouping (U27 r2; §9). The figures below are from U27 r2.
   - The selection rule was committed before any simulation result was seen (commit a2f7b19). A later commit before the formal run changed only result saving and the run driver (264665e). U27 r2 changed only the grouping and was committed before it was run (tag u27-power-r2-plan).
   - Seven procedures were compared: the six fixed sequences with CH1 first, and this one.
   - A procedure was eligible if its probability of falsely confirming at least one true-null hypothesis was at most 0.05 + 2 Monte Carlo standard errors (0.0638) in each of five null, partial-null and step-only scenarios. All seven were eligible (largest value per procedure 0.030–0.041).
   - The eligible procedure with the largest expected number of confirmed hypotheses in the primary planning scenario was chosen: 2.51, against 2.21–2.30 for the fixed sequences.
   - The procedure is fixed here and cannot change once real outcomes are analysed.

**Pre-specified model comparison (descriptive, outside the testing procedure).**
- AIC(indicator) − AIC(linear) for O1, with a difference ≥ 2 read as distinguishable.
- Its bootstrap distribution (2,000 resamples).
- The same comparison with the >15-minute (BP-03) indicator.

### Adjustment sets, sparse outcomes and the event count

- **Frozen in advance.** The adjustment sets, the four-group mapping, the event thresholds and the skip rule are frozen with the code before any outcome of population C is counted, apart from the masked runs of §7, whose counts are computed on permuted outcomes and not displayed.
- **Event count.**
  - This step reads real outcomes and is recorded separately.
  - The first step of the frozen pipeline outputs only the marginal totals of O1–O4 in population C, with no exposure or covariate, to a dated log. The log is committed (tag c1-eventcount-r1) before any model is fitted.
  - The adjustment sets are then selected automatically.
- **O1** uses the full set.
- **O2, O3 and O4** (O4 is secondary):
  - at least 200 events (10 per df of the 20-df full model): full set;
  - 45 to 199 events: core set;
  - fewer than 45 events (fewer than 5 per df of the 9-df core model): the hypothesis is **skipped**. It is removed from the Holm family before testing, and its estimate is reported as exploratory, from Firth regression with the core set.
- **Skipping and the choice of adjustment set.** Both depend only on outcome totals, read before any exposure–outcome model is fitted. Under the null hypothesis the total carries approximately no information about the exposure coefficient, so each test is expected to remain approximately level α conditional on it. This is an approximate argument, not a guarantee. Holm's procedure controls the familywise error rate for the tests it is given; it does not by itself cover the data-dependent choice of models. The whole procedure (choice of adjustment set, skipping, Firth fallback and Holm) was checked empirically in U27, under the simulated scenarios only (§4, Power).
- **Planning note.**
  - During an earlier feasibility check, marginal totals were seen for an earlier, overlapping definition of population C (1,966 operations; §9): 104 non-home discharges among survivors (5.3%) and 68 returns to the operating room (3.5%).
  - That definition also included bariatric and donor operations and cases without intraoperative MAP, so the non-home proportion in population C may be higher.
  - At these proportions, about 90 and 58 events are expected. Both O2 and O3 would use the core set. In U27, O3 was skipped in 3.0% of replicates, and in 18.5% at 0.75 times the R0 rate.
- **Model failure.**
  - **Logistic models** (O1, O2, O4). A model fails if it does not converge, or does not pass the v2.0 stability check: after a fit that converges, the model is refitted from the converged estimates with a stricter tolerance, and the fit fails if the exposure coefficient changes by more than 1e-6 in relative terms. A failed model is refitted with Firth regression on the same adjustment set.
  - **CH2.** If model a or model b fails, model b is refitted with Firth regression. The P value is the penalised likelihood-ratio test of model b against model b with the minutes coefficient fixed at 0, so both use the same penalty. Separately fitted Firth models a and b are not compared, because their penalties differ.
  - **Firth models.** A Firth model fails if logistf's own convergence criteria are not met, if the constrained model used for the P value reaches its iteration limit, or if the fit returns an error. The hypothesis then enters the testing procedure with P = 1, and it is reported as tested and not confirmed.
  - All failures are reported.
- Firth regression handles separation but does not add information, so it does not relax these rules.
- Model degrees of freedom and events are reported for every model.

### Interpretation of each hypothesis (fixed in advance)

Three items are recorded separately for each hypothesis.

1. **Directional confirmation.** One of four states:
   - confirmed;
   - not confirmed;
   - skipped (too few events);
   - not tested (CH1 not confirmed).
2. **Compatibility of the effect size with R0.**
   - Measure: the ratio OR_C / OR_R0, with a 95% CI from the two standard errors of the log ORs combined, SE = √(SE_C² + SE_R0²); the cohorts are independent.
   - Compatible if the CI includes 1; otherwise smaller or larger than R0.
   - The R0 value is taken from the R0 model that corresponds to the adjustment set used in population C (table below).
   - For Firth models, the SE is the Wald-type SE from the penalised information matrix, in both cohorts. If a model in population C falls back to Firth and the R0 reference in the table is not a Firth estimate, the corresponding R0 model is refitted with Firth (post hoc) for this ratio.
   - Two limits apply. This comparison has low power, so "compatible" does not mean equivalent. And the R0 estimates for CH2, O2 and O3 were selected after the data were examined and may be inflated.
3. **Estimate.** Reported with its CI whether or not it was tested, labelled descriptive when not tested.

**R0 reference values** (fixed here; R0 outcomes are already known; U26):

| Hypothesis | Set used in population C | R0 OR per 10 minutes (95% CI) | SE of log OR | R0 source |
|---|---|---|---|---|
| CH1 (O1) | full | 1.10 (1.04–1.17) | 0.0289 | primary analysis, linear full model |
| CH2 (O1) | full | 1.12 (1.04–1.20) | 0.0344 | U26 item 5 (= Supplementary Table S21a model 4; post hoc) |
| CH3a (O2) | full | 1.12 (1.05–1.20) | 0.0344 | U24 H3, R0 classification, full model (post hoc) |
| CH3a (O2) | core | 1.08 (1.02–1.15) | 0.0315 | U26 item 6, core-set analogue (post hoc) |
| CH3b (O3) | full | 1.14 (1.04–1.23) | 0.0401 | U24b H2c, Firth (exploratory) |
| CH3b (O3) | core | 1.11 (1.03–1.20) | 0.0386 | U26 item 6, Firth core-set analogue (post hoc) |
| O4 (secondary) | full | 1.12 (1.05–1.19) | 0.0316 | U26 H4c (post hoc) |
| O4 (secondary) | core | 1.08 (1.03–1.15) | 0.0288 | U26 H4c core-set analogue (post hoc) |

- The R0 full model has 15 df with five procedure groups. In the R0 core-set analogue the four broad groups are constant (all gastrointestinal) and are omitted.
- The pre-specified R0 reduced model for non-home discharge (1.11, 1.05–1.18) has no case duration and is quoted as context only.

### Secondary analyses (not confirmatory)

1. O4, with the adjustment set chosen by the event rule.
2. Spline models for O1, O2 and O4, with the R0 knots at 1, 15 and 73.9 minutes (absolute values) and the adjustment sets of the main analysis.
3. ≥30-minute indicator vs linear minutes for O2 and O4, by AIC. This examines the post hoc hint from U24c and is descriptive.
4. Subgroups, for O1 only, with the full set minus covariates that are constant within the subgroup: gastrointestinal procedures; malignant indications; arterial-line cases (§2).
5. The Module M exposure (specification minutes) in place of the engine exposure, for the models of CH1, CH3a, CH3b and O4.
6. E-values for the per-10-minute ORs of O1–O4 and their confidence limits. Because O1 is common, the OR is first converted to an approximate risk ratio by the square-root transformation.
7. CH1–CH3b repeated after excluding the 33 patients who were part of the N4/N5 screening (§2), with the same adjustment sets as the main analysis.

### Power (U27; simulated outcomes only)

Power and error rates were estimated before registration with simulated outcomes, using the exposures and covariates of population C (U27 r2, tag u27-power-r2, with the registered procedure grouping; the first run, tag u27-power-r1, is retained; summary in Appendix D). No real outcome of population C was read.

- **Primary planning scenario** (fixed before the simulation was run):
  - continuous dose-response, OR 1.08 per 10 minutes for O1, O2 and O3, with no additional step at 15 minutes;
  - O1 proportion 25% within each procedure group;
  - O2 and O3 at the proportions of the earlier marginal totals (5.3% and 3.5%); deaths were not simulated, so all 1,690 patients counted for O2;
  - covariate effects from R0 for the covariates shared with R0, and no effect for covariates and procedure groups absent from R0 (stated as an assumption);
  - outcome correlation 0.2 on the latent normal scale.
- **Sensitivity scenarios.** Each changes one feature of the primary scenario:
  - OR 1.05 or 1.10;
  - O2 and O3 at 0.75, 1 or 1.25 times the R0 rates (for O2, 6.6%–11.0%, all above the primary 5.3%; for O3, 3.0%–5.0%);
  - outcome correlation 0 or 0.4;
  - a pure step at 15 minutes (OR 1.3 or 1.5) with no continuous effect;
  - three null or partial-null scenarios.
- **Results, primary scenario** (1,000 replicates; Monte Carlo SE ≤ 1.6 percentage points):
  - stand-alone power: CH1 85.0%, CH2 67.4%, CH3a 71.4%, CH3b 69.5%;
  - probability of confirmation under the registered procedure: CH1 85.0%, CH2 59.0%, CH3a 55.2%, CH3b 51.8%; expected number confirmed 2.51;
  - O2 used the core set in all replicates; O3 used the core set in 97.0% and was skipped in 3.0%;
  - no model failed in any of the 13,000 replicates.
- **Results, error rates.**
  - The type I error of CH2 under the pure-step mechanism was 3.1% and 2.8% (directional; 6.0% two-sided).
  - Under the registered procedure, the probability of falsely confirming at least one true-null hypothesis was 0.021–0.033 across the null, partial-null and step-only scenarios (Monte Carlo SE about 0.006). These figures describe the simulated scenarios only.
- **Range across sensitivity scenarios** (registered procedure, scenarios in which all three associations are present): expected number confirmed 0.96 (OR 1.05) to 3.39 (OR 1.10); 2.41–2.76 when only the event rates or the outcome correlation change.

The power of CH2, CH3a and CH3b is modest, so a result that is not confirmed is read as inconclusive, not as evidence of no association.

## 5. Module M — the published specification (MOVER and VitalDB; exposure data only)

Module M keeps two things apart:
- recomputation of BP-03 under a stated version of the published specification (population, timing window, blood-pressure source, artefact handling, carry-forward, threshold);
- data-processing experiments that no specification prescribes, such as five-minute medians.

A 5-minute carry-forward limit (each reading counts for at most 5 minutes) and five-minute median processing (one value per 5-minute window) are different operations.

**Rule table** (specification as accessed on 21 October 2026: BP-03 published 2019, revised 2021–2022, last reviewed 26 September 2022; text record in Appendix C):

| Element | R0 engine | BP-03 specification | Processing experiment | Implementable in MOVER | Implementable in VitalDB |
|---|---|---|---|---|---|
| Population | Study cohort | All adults requiring anaesthesia; valid-case phenotype; exclusions recorded only in the revision history (obstetric anaesthesia, valid measure duration, preoperative baseline mean BP) and not publicly defined | — | Approximate (valid-case phenotype not public in full) | Approximate |
| Window start | Operating-room entry | First reading after the latest of anaesthesia start, patient in room and data-capture start | — | Approximate (data-capture start not available) | Approximate (no patient-in-room field; later of anaesthesia start and recording start) |
| Window end | Operating-room exit | Patient out of room (else data-capture end, else anaesthesia end) | — | Yes | Approximate (no out-of-room field; recording end) |
| Source | Invasive source for the whole case when the arterial-line condition (§2) is met | Higher MAP when two methods are present | — | Yes | Yes |
| Artefacts | R0 artefact rules | Specification artefact phenotype | — | Approximate (phenotype thresholds not fully public) | Approximate |
| Carry-forward | Up to 15 minutes | Up to 5 minutes; at the end, up to 5 minutes or the window end | — | Yes | Yes |
| Threshold | >15 minutes (engine indicator) | Success if MAP <65 "does not exceed cumulative time of 15 minutes" (description: "<15 minutes cumulatively"); failure taken as >15, with ≥15 as sensitivity | — | Yes | Yes |
| Resolution | Recorded readings | Recorded readings | Five-minute medians (version D3 of Module A in v1.1: the median of each 5-minute window, valid when at least 80% of the window is observed; five window starts) | Yes, in arterial-line cases | Yes, in arterial-line cases |

- In VitalDB, "recorded readings" means the per-minute series built from the native signal, as in Module A.
- Elements marked approximate are reported as an approximate recomputation, not as the official measure.

**Processing algorithm** (applied in this order for every rule combination; each step is unit-tested, §7):
1. **Readings.** MAP from direct records or computed from systolic and diastolic pressure; values outside 20–200 mmHg and artefacts are removed with the R0 rules, separately for each source.
2. **Window.** As defined by the rule in use: the engine window (operating-room entry to exit, with the anaesthesia fallback), or the specification window (§3), whose start is located on the valid readings from step 1.
3. **One value per source per time point.**
   - MOVER: each timestamp is assigned to the minute in which it falls (rounded down), after the window has been located on the exact timestamps. Readings of one source in the same minute are then combined as in the engine (the directly recorded MAP when present, then the median).
   - In R0 all timestamps fall on whole minutes. In population C, 961 manually entered cuff records in 104 cases do not; each is moved back by less than 60 seconds.
   - The engine exposure keeps exact timestamps, as frozen at tag c0b-exposure-r3. In item 1, the engine–specification comparison for these 104 cases therefore also includes this assignment to minutes; the number of these cases is reported with item 1.
   - VitalDB: each minute takes the median of the valid values of that source.
4. **Resolution** (processing experiment only).
   - Five-minute medians (version D3) replace the arterial per-minute series only; cuff readings are left unchanged.
   - A window is valid if the arterial series is observed for at least 240 seconds of it and has at least one reading, with observed time computed by the Module A interval engine of v1.1, unchanged. Each valid median covers its own 5-minute window. An invalid window is not covered by the arterial series; under the specification source rule a cuff value may still cover it (steps 5–6).
   - As in Module A, medians are not carried forward; the carry-forward limit in step 6 applies to the other values.
5. **Source.**
   - Engine rule: as in the engine (§2, §3).
   - Specification rule: in each minute in which both sources have a value from step 3 or 4, the higher value is used; in other minutes, the value of the one source present. Sources are combined before carry-forward.
6. **Carry-forward.** Each value of the combined series is carried forward, as in the engine, from its timestamp until the earliest of the next value, the limit in use (5 or 15 minutes) or the window end. Time beyond the limit is uncovered, and values before the window start are not carried into it.
7. **Counting.** H and U (item 4) and the classification (>15 minutes; ≥15 as sensitivity).

**Sensitivity analysis for the order of steps 5 and 6** (item 1 only, specification combination). Each source is carried forward separately and the higher value is then taken in each minute. Because a carried-forward cuff value is available in most minutes, this order can raise MAP in arterial-line cases, and the two orders are reported side by side.

**Populations.** Each item is reported separately for MOVER R0, MOVER population C and VitalDB, each overall and for its arterial-line cases (§2).

1. **Agreement.** Compare the following with the engine-based classification:
   - BP-03 status under the published specification;
   - the specification's cumulative minutes.

   For every comparison in this module, report:
   - the number flagged → not flagged and not flagged → flagged;
   - the total proportion reclassified;
   - the net difference in the flagged proportion, with a 95% CI from a patient-level bootstrap (2,000 resamples, percentile);
   - kappa;
   - the same counts separately for cases with 10–20 engine minutes, near the threshold.

   **Exclusion sensitivity** (item 1, specification combination). The baseline-BP exclusion recorded in the BP-03 revision history is not publicly defined. Item 1 is repeated after excluding cases whose first valid MAP in the specification window is below 65 mmHg, as an approximation of that exclusion based on its stated backup value. The obstetric exclusion does not apply, because the study populations contain no obstetric anaesthesia. The valid-measure-duration exclusion is not defined publicly and is not applied.
2. **Processing.** In arterial-line cases, compute BP-03 failure under the published specification:
   - with full-resolution data;
   - with five-minute median data, at each of the five window starts.

   Report the net change at the first window start and its range across the five.
3. **Which rule causes the change.** In arterial-line cases, compute all 2 × 2 × 2 = 8 combinations for the same patients:
   - source rule: invasive preferred (engine) or higher of two values (specification);
   - carry-forward: 15 or 5 minutes;
   - resolution: recorded readings or five-minute medians.

   The window and artefact rules are held at the specification version, and five-minute medians use the first window start. Each combination is compared with the specification combination (higher value, 5 minutes, recorded readings) using the reclassification measures above. Because the effect of changing one rule can depend on the others, effects are reported for every path through the factorial, not for a single order.
4. **Monitoring gaps.** For each case, under the rule in use:
   - H = minutes counted below 65 mmHg;
   - U = minutes within the measure window not covered by any valid reading after the carry-forward rule has been applied, counted once (the union of uncovered intervals);
   - with five-minute medians, minutes in a window without a valid median count in U unless a value of the other source covers them under the rule in use.

   | Boundary | Flagged regardless of the gaps | Not flagged regardless of the gaps |
   |---|---|---|
   | >15 minutes | H > 15 | H + U ≤ 15 |
   | ≥15 minutes | H ≥ 15 | H + U < 15 |

   - All other cases are indeterminate.
   - The bounds hold only for the carry-forward and artefact rules in use; they are not assumption-free bounds on physiological hypotension.
   - Report the indeterminate proportion, by population, monitoring modality, rule combination and resolution.
   - Report the possible range of the flagged proportion: lower = flagged-regardless / N; upper = (flagged-regardless + indeterminate) / N.
5. **Monitoring modality.** Report the failure rate for arterial-line cases and for the other cases. Invasive monitoring records MAP every minute, whereas cuff readings are typically several minutes apart, so the measure may depend on monitoring modality. In VitalDB, results for cuff readings carry the storage caveat in §2.
6. **Reproduction across databases.** For items 1–5, report the MOVER and VitalDB results side by side, with their CIs. The description says whether each rule change moves the flagged proportion in the same direction in both databases and whether the CIs overlap. This reading is qualitative. No formal test is made: the databases differ in population, recording system and window fields.

Module M is descriptive and has no hypothesis tests beyond the CIs stated. It uses no outcome data; outcome analyses that use its measures are in secondary analysis 5 of C1 and in Module L.

## 6. Module L — reclassification and outcomes (bridge between M and C1)

Module L asks whether the patients whose classification depends on the rules are only borderline cases with little risk, or patients with substantial hypotension and outcome risk. It is descriptive and is not part of the confirmatory family.

**Contrasts (fixed).**
- **Primary contrast.** The reference rule (engine, >15 minutes) against the comparison rule (published specification, >15 minutes), in all patients.
- **Secondary contrast.** Specification at full resolution against specification with five-minute medians (first window start only), in arterial-line cases.
- The reference rule is a computational baseline. Disagreement is not called a missed or false diagnosis.

**Populations.**
- Population C, pre-specified here before any outcome is linked.
- R0 and VitalDB, with the same code, labelled post hoc and exploratory because their outcomes are already known. In VitalDB only the primary outcome is available.

**Groups.** Concordant not flagged; concordant flagged; flagged only under the reference rule; flagged only under the comparison rule.

**Report for each group:**
- the number of patients;
- minutes below 65 mmHg under each rule (median, IQR);
- minutes below 55 mmHg, under the reference rule;
- the lowest one-minute MAP after artefact removal, under the reference rule;
- the number of hypotension episodes (runs of consecutive minutes below 65 mmHg under the reference rule) and the longest episode;
- case duration;
- the proportion of arterial-line cases;
- uncovered minutes U;
- the O1 risk (events / n);
- O2–O4 event counts (MOVER only).

**Adjusted risk.**
- Model: O1 on the four concordance groups (reference: concordant not flagged) and the core covariate set, with no minutes term.
  - Outside population C, the core covariate set is replaced by its analogue: in R0 the U26 core-set analogue; in VitalDB the Module A covariates (age, ASA class, procedure group, approach and log case duration).
- Standardised risks for each group by g-computation, standardised to the covariate distribution of the whole cohort, with 2,000-resample bootstrap CIs.
- The standardised risk of a discordant group is reported only if that group has at least 40 patients and at least 10 O1 events. The rule is applied to each group separately; otherwise the group is described only.
- The R0 secondary contrast (about 7–8% of 320 patients) is expected to fall below this rule.
- If a group has zero events or the model shows separation, the model is fitted with Firth regression; a group with zero events is described only.
- In VitalDB the adjusted models are complete-case (1,326 of the 1,363 primary-population cases; 738 of the 745 arterial cases for the secondary contrast).

**Association of each rule's flag with the outcome.**
- The OR of O1 for flagged vs not flagged under each rule, with the core covariate set and no minutes term.
- The ratio of the two ORs, with a paired bootstrap 95% CI (2,000 resamples).
- A ratio of ORs for two binary flags also depends on how common each flag is. It is therefore read together with the continuous estimate in secondary analysis 5 of C1.

**No P values.** Differences are reported as estimates with 95% CIs, and their size and precision are described. A CI that includes no difference is not read as evidence of no difference or of limited consequence, and a wide CI is described as uncertain. No equivalence margin is pre-specified, so no difference is described as negligible, and overlapping CIs are not read as equal risks. "Close to the threshold" means 10–20 engine minutes. The description answers these questions, recorded in advance; where the data do not answer one clearly, this is stated:
- Do the discordant patients lie mainly close to the threshold, and where do their estimated risks lie relative to the two concordant groups?
- Is the estimated risk of each discordant group nearer to that of the concordant flagged group or of the concordant not-flagged group, and how precise is that estimate?
- How large is the ratio of the two flags' ORs, how precise is it, and how does it compare with the change in the continuous association (secondary analysis 5 of C1)?

## 7. Integrity procedures

The v2.0 procedures apply, with the following additions.

1. **Checks before freezing.** The code is checked in three ways, and no real outcome of population C is displayed:
   - **Unit tests** on constructed blood-pressure series with hand-calculable answers, covering every BP-03 rule and the gap bounds.
   - **Simulated outcomes.** The C1 decision process is run on outcomes simulated with the U27 generator, including scenarios that force a skip, CH1 not confirmed, a Firth fallback, a Firth failure, and a negative association for one hypothesis in the Holm family.
   - **Masked runs on real data.**
     - For C1 and L, patient-level outcome quantities (postoperative stay in hours, in-hospital death, disposition class, return to the operating room) are derived in memory and then permuted jointly across patients, before O1–O4 are formed. The code is run twice.
     - Modules M and L are run twice on the real exposure data, with the permuted outcomes for L.
     - Permutation preserves the outcome totals, so the masked output, including the event-count log and the choice of adjustment set, contains the real totals of population C. This is why nothing from it is displayed.
     - Both runs use the same permutation seed, fixed in the code.
     - All output, including the event-count step, warnings and error messages, goes to a masked directory excluded from git. Only completion and whether the SHA-256 hashes of the two outputs agree are displayed. Run times are not inspected.
     - The masked outputs are deleted unopened after freezing.
     - A failure is shown only as a failure flag, and it or a hash mismatch is investigated only with simulated outcomes, never by opening masked output.
2. **Freezing.** The code is frozen (tag v3-prereal-freeze-r2). The commit hash and the SHA-256 hashes of the analysis files are listed in Appendix E. An earlier freeze (tag v3-prereal-freeze) differs only in the text of this protocol; the analysis code is identical (§9).
3. **Registration copy.** The registration copy of this protocol, with its appendices, is committed separately (tag v3-registration-copy-r3; earlier registration copies, before the text revision in §9, are kept under their own tags).
4. **Registration.** The protocol is registered on OSF.
5. **Event count.** The event count is run and committed (tag c1-eventcount-r1).
6. **Real analysis.** The real analysis (C1, M and L) is run twice in independent processes, and the runs must agree to within 1e-12.
   - If they do not, the analysis stops, the cause is investigated with simulated data, and the deviation is recorded before the analysis is re-run.
   - The results are tagged v3-real-r1.
7. **Reporting.** All results are reported, whatever their direction.

**Commitment on other populations.** In MOVER operations outside R0 and population C, no intraoperative hypotension or monitoring measure has been compared between times of day or care contexts, and none will be unless a separate protocol is registered first. Feasibility checks N1 and N2 reported overall cuff and arterial coverage and reading intervals, in all adult operations, in emergency abdominal cohorts and in all non-elective operations, without any time-of-day breakdown.

## 8. Deviations

Any departure is recorded in deviations.md with its date and reason, and is reported in the manuscript.

## 9. Disclosures and changes before registration

1. **Rule on computing exposure.** The U24b §1.5 rule was revised on 2026-10-20: exposure may be computed before registration, but outcomes may not be linked to exposure.
2. **Earlier outcome information for population C.**
   - U24b feasibility check (20 October 2026). For an earlier, overlapping definition of population C (1,966 operations), outcome totals were tabulated without any exposure, overall and by broad procedure group: in-hospital deaths 17, non-home discharges among survivors 104, reoperations 130 and returns to the operating room 68.
     - 1,408 of the 1,690 index operations (1,421 patients) were among these operations; none of the prostatectomies.
     - The by-group totals used six groups: colorectal, upper gastrointestinal, hepatopancreatobiliary, urological, gynaecological and other.
     - These totals were used to set the planning event rates for O2 and O3.
     - The event thresholds (10 and 5 events per df) and the expectation that O2 and O3 would use the core set were written after these totals were known.
   - Feasibility checks N1 and N2 (20 October 2026), without any exposure or time-of-day breakdown:
     - N1 tabulated overall totals of missing stay and disposition, in-hospital deaths, ICU flags, anaesthesia events and reoperations in three emergency abdominal cohorts.
     - N2 tabulated in-hospital deaths, non-home discharges and missing data in all non-elective operations.
     - No index operation of population C was in an N1 cohort. In N2, 119 patients of population C had an operation, 48 of them the index operation (§2).
   - 33 patients contributed outcomes to the aggregate N4/N5 time-of-day screening (§2).
   - No outcome of population C has been linked to any hypotension or vasopressor measure, apart from the masked runs of §7 (outcomes permuted across patients, nothing displayed, output deleted unopened). This statement concerns population C only: R0 was analysed with outcomes in the primary analysis, the two registered plans and the post hoc analyses, including U26, which estimated the R0 reference values used here.
3. **Module M results.** No result under the published specification, and no five-minute processing result in population C, has been viewed, apart from the feasibility counts in §2 and §3. Before registration these are computed only in the masked runs of §7, whose output is not displayed and is deleted unopened.
   - The engine side has been viewed. In population C, the C0b reports showed the distribution of engine minutes (including the proportions above 15, 30 and 60 minutes) and the number of arterial-line cases.
   - In R0 and VitalDB, engine-based results on five-minute processing are known (finding 5). They overlap with Module M item 2 only in using five-minute medians; Module M applies the specification rules.
4. **Confirmation population.** The confirmation population was broadened from gastrointestinal surgery only (C0, n = 590) to abdominopelvic surgery (population C), because the C0 simulation showed inadequate power: at OR 1.08–1.10 per 10 minutes, 56%–72% for O1, 39%–54% for O2 and 25%–35% for O3.
5. **Revisions of population C.** Population C was revised twice before any outcome was linked to exposure:
   - r2 added robot-assisted prostatectomies whose names lacked "radical";
   - r3 removed subtotal prostatectomies, refined the malignancy definition and fixed the eight procedure groups.
   - Patients added in r2 overlap with the N4/N5 screening (§2). They are retained, with a pre-specified sensitivity analysis.
6. **Changes to the confirmatory design, all before any outcome of population C was linked to exposure:**
   - An earlier draft tested CH2 by an AIC rule. This was replaced by the likelihood-ratio test because an AIC rule is not a level-α test.
   - An earlier power simulation (C0b-2, in the r1 population, n = 1,657) assumed that covariates had no effect and took event rates from R0: power at OR 1.10 per 10 minutes 99%, 94% and 77% for O1–O3, and at OR 1.08 94%, 76% and 52%. It is superseded by U27.
   - An earlier draft fixed the order CH1 → CH2 → CH3a → CH3b, with a rule to move CH2 last if its power was below 80%. Before U27 was run, this was replaced by the selection among seven procedures described in §4, because moving CH2 last would place it behind the least powerful test.
   - The earlier candidate hypothesis that risk is concentrated beyond 30 minutes was dropped after U24b X7.
   - U27 was first run with a different procedure grouping in the core set (gastrointestinal, urological, gynaecological, other). After an external review noted the difference, it was re-run before registration with the registered grouping, using the same scenarios, seeds and selection rule (U27 r2). The figures in §4 are from U27 r2; r1 is retained.
   - After the first freeze (tag v3-prereal-freeze), an external review of the registration copy led to text revisions before registration: the interpretation of Module L, the argument for the skip rule, the record of the BP-03 page, the coding of missing comorbidities, VitalDB complete-case numbers, full references, and the U27 r2 figures. The analysis code was not changed; it was frozen again with the revised text (tag v3-prereal-freeze-r2).
7. **Additions before registration.** Module L and the VitalDB part of Module M were added after an external methodological review. Neither has been computed, apart from the masked runs of §7.
8. **Module K removed.** An earlier draft included a descriptive module on case-mix fairness of the measure across care contexts (after-hours vs daytime, non-elective vs elective). It was removed before registration, for three reasons:
   - urgency in MOVER is derived rather than recorded;
   - the populations differ from the question of this protocol;
   - a single-institution comparison of care contexts does not address the comparison of clinicians or hospitals for which quality measures are used.

   No intraoperative measure has been computed for it (§7).

## References

- Christensen AL, Jacobs E, Maheshwari K, Xing F, Zhao X, Simon SE, et al. Development and evaluation of a risk-adjusted measure of intraoperative hypotension in patients having nonemergent, noncardiac surgery. Anesth Analg. 2021;133(2):445–454. doi:10.1213/ANE.0000000000005287
- Huber M, Cannesson M, Lee HC, Wuethrich PY. Intraoperative blood pressure and hypotension in two public anesthesiology datasets. Anesth Analg. 2025;141(4):911–914. doi:10.1213/ANE.0000000000007505
- Jacobsson M, Valadkhani A, Winski G, Bell M. Accuracy of quantifying hypotension during surgery using physiological sensor data. IEEE J Transl Eng Health Med. 2026;14:265–273. doi:10.1109/JTEHM.2026.3698197
- Kim DS, Kwon S, Bovik AC, Markey MK, Giovannucci EL, Cannesson M. Intraoperative blood pressure misclassification due to inaccuracy of noninvasive oscillometric cuff-measured blood pressure. Hypertension. 2025;82(2):e1–e3. doi:10.1161/HYPERTENSIONAHA.123.22570
- Shaffer JP. Control of directional errors with stagewise multiple test procedures. Ann Stat. 1980;8(6):1342–1347.
- American Society of Anesthesiologists, Anesthesia Quality Institute. Quality measures: ePreop31, intraoperative hypotension (IOH) among non-emergent noncardiac surgical cases. 2026 QCDR measures. https://www.asahq.org/aqi/quality/measures (accessed 21 October 2026).
- Multicenter Perioperative Outcomes Group. Measure specification BP-03. https://measures.mpog.org/Spec/Public/34 (text record in Appendix C).

## Appendices

Appendices A–E follow the protocol text. They were generated from the frozen code and existing outputs; counts are exact, as in the manuscript.

- **A. Population C.**
  - procedure-name rules, and the matched names with counts;
  - the eight-group and four-group mappings, with counts;
  - the definition of non-elective status;
  - the 40 reviewed malignancy names.
  - Source: tag c0b-exposure-r3.
- **B. O3 exclusions.** The name patterns, quoted verbatim from the code (the U24 minor-procedure rules and the U24b H2c rules, including how prefixes such as IR and GI are matched). The appendix is built from the code, not from procedures recorded in population C, which are outcome data.
- **C. BP-03 specification.** A text record of the page as displayed on 21 and 22 October 2026: URL, access dates, version history and key definitions. The page requires login and could not be archived.
- **D. U27 simulation summary.** An English summary of U27 r2 (output_safe/U27_power_v2_r2.md), which uses the registered procedure grouping, with the r1–r2 comparison and the grouping used in r1.
- **E. Code freeze.** Tag, commit hash, and the SHA-256 hashes of the analysis files.
