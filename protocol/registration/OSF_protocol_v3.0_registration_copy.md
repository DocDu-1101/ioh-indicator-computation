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

# Appendix A. Population C

Generated by `R/U28_appendix.R` from the code and data of tag `c0b-exposure-r3` (the population-definition scripts `R/UC0_lib.R`, `R/UC0b_lib.R`, `R/UC0b2_lib.R`, `R/UC0b3_lib.R` and `R/UC0b3_exposure.R` are unchanged since that tag). Exposure-side information only; no outcome was read. Counts are exact. Group labels in the code are in Chinese; English labels are given in the tables.

## A.1 Procedure-name rules

Gastrointestinal procedures follow the R0 name rules without the cancer criterion; urological, gynaecological and other procedures follow the C0b rules. Matching is case-insensitive (names are upper-cased, or lower-cased for the R0 patterns); `UC0B_W()` matches whole words.

`R/UC0_lib.R`, lines 14–23 (verbatim):

```r
  14 | UC0_PROC_GROUPS <- list(
  15 |   "食管" = "esophagectomy|esophagogastrectomy|ivor lewis|mckeown",
  16 |   "胃"   = "gastrectomy",
  17 |   "胰腺" = "pancreaticoduodenectomy|whipple|pancreatectomy",
  18 |   "肝胆" = "hepatectomy|hepatic lobectomy|liver resection|radical cholecystectomy|bile duct excision",
  19 |   "结直肠" = "colectomy|sigmoidectomy|low anterior|abdominoperineal|proctectomy|proctocolectomy|rectal resection|resection, (colon|rectum|rectosigmoid)"
  20 | )
  21 | UC0_PROC_EXCL <- "sleeve|bariatric|gastric bypass|roux-en-y gastric|closure, (ileostomy|colostomy)|takedown"
  22 | UC0_BARIATRIC <- "\\b(SLEEVE|BYPASS|BARIATRIC|ROUX-EN-Y GASTRIC)\\b"
  23 | UC0_TRANSPLANT <- "\\b(TRANSPLANT[A-Z]*|DONOR|PROCUREMENT)\\b"
```

`R/UC0b_lib.R`, lines 13–13 (verbatim):

```r
  13 | UC0B_W <- function(...) paste0("\\b(", paste(c(...), collapse = "|"), ")\\b")
```

`R/UC0b2_lib.R`, lines 7–7 (verbatim):

```r
   7 | uc0b2_prostatectomy <- function(P) grepl(UC0B_W("PROSTATECTOMY"), P, perl = TRUE) & !grepl(UC0B_W("TRANSURETHRAL", "SIMPLE"), P, perl = TRUE)
```

`R/UC0b3_lib.R`, lines 10–38 (verbatim):

```r
  10 | uc0b3_prostatectomy <- function(P) uc0b2_prostatectomy(P) & !(grepl(UC0B_W("SUPRAPUBIC"), P, perl = TRUE) & !grepl(UC0B_W("RADICAL"), P, perl = TRUE))
  11 | uc0b3_category <- function(P, pn) {
  12 |   gi <- rep(NA_character_, length(P))
  13 |   for (g in names(UC0_PROC_GROUPS)) gi[is.na(gi) & grepl(UC0_PROC_GROUPS[[g]], pn) & !grepl(UC0_PROC_EXCL, pn)] <- g
  14 |   uro <- grepl(UC0B_W("CYSTECTOMY", "NEPHRECTOMY", "NEPHROURETERECTOMY"), P, perl = TRUE) | uc0b3_prostatectomy(P)          # r3：前列腺切除的规则
  15 |   gyn <- (grepl(UC0B_W("HYSTERECTOMY"), P, perl = TRUE) & grepl(UC0B_W("ABDOMINAL", "RADICAL"), P, perl = TRUE)) |
  16 |          (grepl(UC0B_W("EXENTERATION"), P, perl = TRUE) & grepl(UC0B_W("PELVIS", "PELVIC"), P, perl = TRUE)) | grepl(UC0B_W("CYTOREDUCTIVE", "DEBULKING"), P, perl = TRUE)
  17 |   oth <- (grepl(UC0B_W("RETROPERITONEAL"), P, perl = TRUE) & grepl(UC0B_W("RESECTION", "EXCISION"), P, perl = TRUE)) | grepl(UC0B_W("HIPEC"), P, perl = TRUE)
  18 |   big <- fifelse(!is.na(gi), "胃肠", fifelse(uro, "泌尿", fifelse(gyn, "妇科", fifelse(oth, "其他", NA_character_))))
  19 |   list(big = big, sub = fifelse(!is.na(gi), gi, big))
  20 | }
  21 | uc0b3_candidates <- function(r0_mrns) {                                           # 与 uc0b2_candidates 相同，只换归类函数
  22 |   info <- unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  23 |   P <- toupper(info$PRIMARY_PROCEDURE_NM); pn <- tolower(info$PRIMARY_PROCEDURE_NM)
  24 |   cg <- uc0b3_category(P, pn); info[, `:=`(big = cg$big, proc_group = cg$sub)]
  25 |   info[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), bariatric = grepl(UC0_BARIATRIC, P, perl = TRUE),
  26 |               transplant = grepl("\\bTRANSPLANT[A-Z]*\\b|\\bPROCUREMENT\\b", P, perl = TRUE), donor = grepl("\\bDONOR\\b", P, perl = TRUE))]
  27 |   g <- info[!is.na(big)]
  28 |   flow <- data.table(步骤 = "腹盆腔大手术（胃肠：R0 的名称规则；泌尿、妇科、其他：C0b 的名称规则；前列腺切除用 r3 规则）", 手术数 = nrow(g), 患者数 = uniqueN(g$MRN))
  29 |   st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
  30 |   g <- st(g[!MRN %in% r0_mrns], "排除 R0 队列的病人（按 MRN）")
  31 |   g <- st(g[bariatric == FALSE], "排除减重手术")
  32 |   g <- st(g[transplant == FALSE], "排除移植手术（TRANSPLANT…、PROCUREMENT）")
  33 |   g <- st(g[donor == FALSE], "排除活体供体手术（DONOR）")
  34 |   g <- st(g[!PATIENT_CLASS_NM %in% "Hospital Outpatient Surgery"], "排除门诊手术（Hospital Outpatient Surgery）")
  35 |   g <- st(g[(age >= 18) %in% TRUE], "年龄 ≥18 岁")
  36 |   list(d = g, flow = flow)
  37 | }
  38 | # 术式 8 组（固定；不再按台数合并）。泌尿按膀胱 → 肾 → 前列腺；妇科中廓清、减灭先于子宫切除；「其他」（腹膜后切除、HIPEC）归廓清/减灭/HIPEC
```

The remaining steps of `R/UC0b3_exposure.R` keep operations with adequate intraoperative blood-pressure data (at least 10 readings and coverage of at least 50% of the case; R0 rule), exclude patients with a dialysis or end-stage kidney disease diagnosis, and keep the first eligible operation per patient (1,776 → 1,733 → 1,690 operations).

## A.2 Eight groups and four broad groups

`R/UC0b3_lib.R`, lines 39–46 (verbatim):

```r
  39 | G8 <- c("结直肠", "上消化道", "肝胆胰", "膀胱切除", "肾或肾输尿管切除", "前列腺切除", "子宫切除", "廓清/减灭/HIPEC")
  40 | uc0b3_group8 <- function(P, proc_group, big) {
  41 |   fcase(proc_group == "结直肠", G8[1], proc_group %in% c("胃", "食管"), G8[2], proc_group %in% c("胰腺", "肝胆"), G8[3],
  42 |         big == "泌尿" & grepl(UC0B_W("CYSTECTOMY"), P, perl = TRUE), G8[4], big == "泌尿" & grepl(UC0B_W("NEPHRECTOMY", "NEPHROURETERECTOMY"), P, perl = TRUE), G8[5],
  43 |         big == "泌尿" & uc0b3_prostatectomy(P), G8[6], big == "妇科" & grepl(UC0B_W("EXENTERATION", "CYTOREDUCTIVE", "DEBULKING"), P, perl = TRUE), G8[8],
  44 |         big == "妇科" & grepl(UC0B_W("HYSTERECTOMY"), P, perl = TRUE), G8[7], big == "其他", G8[8], default = "未归入")
  45 | }
  46 | # 「任何恶性肿瘤」r3：命中规则同 R/UC0b_lib.R，排除词加 hypertens、increased cancer syndrome
```

| group (code label) | eight groups | four broad groups | operations |
|---|---|---|---|
| 结直肠 | colorectal | gastrointestinal | 413 |
| 上消化道 | upper gastrointestinal | gastrointestinal | 45 |
| 肝胆胰 | hepatopancreatobiliary | gastrointestinal | 119 |
| 膀胱切除 | cystectomy | urological | 57 |
| 肾或肾输尿管切除 | nephrectomy or nephroureterectomy | urological | 341 |
| 前列腺切除 | prostatectomy | urological | 79 |
| 子宫切除 | hysterectomy | hysterectomy | 413 |
| 廓清/减灭/HIPEC | exenteration, cytoreduction or HIPEC | exenteration, cytoreduction or HIPEC | 223 |

Four broad groups: gastrointestinal 577; urological 477; hysterectomy 413; exenteration, cytoreduction or HIPEC 223.

## A.3 Matched procedure names (index operations of population C)

63 distinct names, 1,690 operations.

| group | procedure name | operations |
|---|---|---|
| colorectal | COLECTOMY, SIGMOID, LAPAROSCOPY-ASSISTED | 107 |
| colorectal | ILEOCOLECTOMY, LAPAROSCOPIC ASSISTED | 45 |
| colorectal | PROCTOCOLECTOMY, TOTAL, LAPAROSCOPIC, ROBOT-ASSISTED | 39 |
| colorectal | COLECTOMY, PARTIAL, LAPAROSCOPIC, WITH END COLOSTOMY CREATION | 36 |
| colorectal | COLECTOMY, RIGHT, PARTIAL, LAPAROSCOPIC, WITH TERMINAL ILEUM REMOVAL AND ILEOCOLOSTOMY | 27 |
| colorectal | COLECTOMY, TOTAL, ABDOMINAL, WITH ILEOSTOMY OR ILEOPROCTOSTOMY CREATION, WITHOUT PROCTECTOMY | 23 |
| colorectal | COLECTOMY | 21 |
| colorectal | COLECTOMY, LEFT, LAPAROSCOPY-ASSISTED | 21 |
| colorectal | COLECTOMY, ABDOMINAL, TOTAL, WITH ILEOSTOMY OR ILEOPROCTOSTOMY | 16 |
| colorectal | HEMICOLECTOMY, RIGHT, LAPAROSCOPIC | 16 |
| colorectal | RESECTION, RECTUM, LOW ANTERIOR, ROBOT-ASSISTED | 16 |
| colorectal | RESECTION, RECTUM, LOW ANTERIOR, LAPAROSCOPIC | 8 |
| colorectal | COLECTOMY, RIGHT, LAPAROSCOPIC | 6 |
| colorectal | PROCTOCOLECTOMY, TOTAL, LAPAROSCOPY-ASSISTED | 6 |
| colorectal | COLECTOMY, SUBTOTAL, LAPAROSCOPIC-ASSISTED | 5 |
| colorectal | HEMICOLECTOMY, LEFT | 5 |
| colorectal | PROCTOCOLECTOMY | 5 |
| colorectal | RESECTION, ABDOMINOPERINEAL, ROBOT-ASSISTED | 5 |
| colorectal | RESECTION, RECTUM, LOW ANTERIOR | 4 |
| colorectal | HEMICOLECTOMY, RIGHT | 2 |
| upper gastrointestinal | GASTRECTOMY, PARTIAL, LAPAROSCOPIC | 28 |
| upper gastrointestinal | GASTRECTOMY, SUBTOTAL, LAPAROSCOPIC | 6 |
| upper gastrointestinal | GASTRECTOMY, LAPAROSCOPIC | 5 |
| upper gastrointestinal | ESOPHAGECTOMY, PARTIAL, LAPAROSCOPIC | 4 |
| upper gastrointestinal | ESOPHAGECTOMY | 1 |
| upper gastrointestinal | GASTRECTOMY, TOTAL | 1 |
| hepatopancreatobiliary | PANCREATECTOMY, DISTAL, SUBTOTAL, WITH SPLENECTOMY | 39 |
| hepatopancreatobiliary | WHIPPLE PROCEDURE, LAPAROSCOPIC | 33 |
| hepatopancreatobiliary | WHIPPLE PROCEDURE | 19 |
| hepatopancreatobiliary | LAPAROSCOPY, DIAGNOSTIC, WITH EXPLORATORY LAPAROTOMY AND LIVER RESECTION | 14 |
| hepatopancreatobiliary | LAPAROSCOPY, EXPLORATORY, WITH LIVER RESECTION | 10 |
| hepatopancreatobiliary | PANCREATECTOMY, LAPAROSCOPIC | 3 |
| hepatopancreatobiliary | PANCREATECTOMY, OPEN | 1 |
| cystectomy | CYSTECTOMY | 37 |
| cystectomy | CYSTECTOMY, TOTAL, WITH ILEAL CONDUIT CONSTRUCTION | 13 |
| cystectomy | CYSTECTOMY, LAPAROSCOPIC | 7 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY, RADICAL, LAPAROSCOPIC | 71 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY, PARTIAL, ROBOT-ASSISTED, LAPAROSCOPIC | 61 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY, LAPAROSCOPIC | 52 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY, RADICAL | 37 |
| nephrectomy or nephroureterectomy | NEPHROURETERECTOMY, LAPAROSCOPIC | 31 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY, PARTIAL, LAPAROSCOPIC | 30 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY | 26 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY, PARTIAL, OPEN | 15 |
| nephrectomy or nephroureterectomy | NEPHROURETERECTOMY, LAPAROSCOPIC, ROBOT-ASSISTED | 9 |
| nephrectomy or nephroureterectomy | DA VINCI XI- NEPHRECTOMY, RADICAL, ROBOT-ASSISTED | 6 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY, LAPAROSCOPIC, WITH TOTAL URETERECTOMY | 2 |
| nephrectomy or nephroureterectomy | NEPHRECTOMY, LAPAROSCOPIC, WITH RETROPERITONEAL LYMPHADENECTOMY | 1 |
| prostatectomy | DA VINCI XI- PROSTATECTOMY, RADICAL, ROBOT-ASSISTED | 36 |
| prostatectomy | PROSTATECTOMY, ROBOT-ASSISTED | 33 |
| prostatectomy | DA VINCI SI- PROSTATECTOMY, RADICAL, ROBOT-ASSISTED | 8 |
| prostatectomy | PROSTATECTOMY, RADICAL | 2 |
| hysterectomy | HYSTERECTOMY, TOTAL, ABDOMINAL, ROBOT-ASSISTED, LAPAROSCOPIC, WITH BSO | 148 |
| hysterectomy | HYSTERECTOMY, TOTAL, ABDOMINAL | 130 |
| hysterectomy | HYSTERECTOMY, TOTAL ABDOMINAL, WITH BILATERAL SALPINGO-OOPHORECTOMY, WITH LYMPHADENECTOMY | 77 |
| hysterectomy | HYSTERECTOMY, TOTAL, ABDOMINAL, WITH BILATERAL SALPINGO-OOPHORECTOMY | 22 |
| hysterectomy | HYSTERECTOMY, RADICAL, WITH LYMPHADENECTOMY | 15 |
| hysterectomy | HYSTERECTOMY, ABDOMINAL, LAPAROSCOPIC | 12 |
| hysterectomy | HYSTERECTOMY, TOTAL, ABDOMINAL, RADICAL | 7 |
| hysterectomy | HYSTERECTOMY, TOTAL, ABDOMINAL, WITH BILATERAL SALPINGO-OOPHORECTOMY, WITH OMENTECTOMY AND LYMPHADENECTOMY | 2 |
| exenteration, cytoreduction or HIPEC | HYSTERECTOMY, TOTAL, ABDOMINAL, WITH BSO AND NEOPLASM DEBULKING | 161 |
| exenteration, cytoreduction or HIPEC | HIPEC - CHEMOTHERAPY, INTRAPERITONEAL, HYPERTHERMIC | 43 |
| exenteration, cytoreduction or HIPEC | EXENTERATION, PELVIS | 19 |

## A.4 Non-elective status

Non-elective = D1 or D3. D1: an emergency-department vital-signs flowsheet record (FLO_NAME or FLO_DISPLAY_NAME matching `ED Vitals` or `ED Tech Vitals` as whole words) in the 24 hours before operating-room entry. D3: patient class Inpatient Admission with admission 0–24 hours before operating-room entry.

`R/UC0b_extract.R`, lines 41–41 (verbatim):

```r
  41 |       x[, ed := LOG_ID %in% ids_c0 & (grepl("\\bED (TECH )?VITALS\\b", toupper(FLO_NAME), perl = TRUE) | grepl("\\bED (TECH )?VITALS\\b", toupper(FLO_DISPLAY_NAME), perl = TRUE))]
```

`R/UC0b3_exposure.R`, lines 71–75 (verbatim):

```r
  71 | ed <- rbind(rd_parts("uc0b_ed_parts"), rd_parts("uc0b2_ed_parts"), fill = TRUE)[LOG_ID %in% d$LOG_ID]; ed[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
  72 | ed <- merge(unique(ed), d[, .(LOG_ID, in_or)], by = "LOG_ID")[!is.na(t) & !is.na(in_or) & t >= in_or - 86400 & t < in_or]
  73 | d[, `:=`(D1 = as.integer(LOG_ID %in% ed$LOG_ID), adm2or = as.numeric(difftime(in_or, adm, units = "hours")))]
  74 | d[, D3 := as.integer(PATIENT_CLASS_NM %in% "Inpatient Admission" & !is.na(adm2or) & adm2or >= 0 & adm2or <= 24)]
  75 | d[, nonelective := as.integer(D1 == 1 | D3 == 1)]
```

In population C: D1 36, D3 30, non-elective 48 of 1,690.

## A.5 Any malignancy

`R/UC0b_lib.R`, lines 42–44 (verbatim):

```r
  42 | UC0B_ANY_ICD <- "^1[4-9][0-9]|^20[0-8]|^C[0-8][0-9]|^C9[0-6]"
  43 | UC0B_ANY_NAME <- "malignant|carcinoma|cancer|sarcoma|lymphoma|leukemia|leukaemia|myeloma|melanoma|neoplasm debulking"
  44 | UC0B_ANY_EXCL <- "history of|family history|benign|in situ|uncertain|screening|carcinoma in situ"
```

`R/UC0b3_lib.R`, lines 47–47 (verbatim):

```r
  47 | UC0B3_ANY_EXCL <- paste0(UC0B_ANY_EXCL, "|hypertens|increased cancer syndrome")
```

Any malignancy (r3 definition) is recorded for 830 of the 1,690 patients (from diagnoses of the index visit or any diagnosis record of the patient).

**The 40 most frequent matched diagnosis names, as reviewed** (revision r2 population, n = 1,691, r2 definition; the same code as `R/UC0b2_exposure.R`, lines 95–102; operations = index operations with the name in the index visit or any diagnosis record of the patient). After this review, r3 added the exclusion terms `hypertens` and `increased cancer syndrome`; names affected are marked.

| rank | diagnosis name | operations | excluded in r3 |
|---|---|---|---|
| 1 | endometrial cancer (cms-hcc) | 123 | no |
| 2 | prostate cancer (cms-hcc) | 96 | no |
| 3 | malignant neoplasm of ovary, unspecified laterality (cms-hcc) | 57 | no |
| 4 | renal cell carcinoma of right kidney (cms-hcc) | 57 | no |
| 5 | ovarian cancer (cms-hcc) | 53 | no |
| 6 | malignant neoplasm of trigone of urinary bladder (cms-hcc) | 43 | no |
| 7 | renal cell carcinoma of left kidney (cms-hcc) | 43 | no |
| 8 | bladder cancer (cms-hcc) | 28 | no |
| 9 | peritoneal carcinomatosis (cms-hcc) | 27 | no |
| 10 | malignant neoplasm of urinary bladder, unspecified site (cms-hcc) | 24 | no |
| 11 | endometrial adenocarcinoma (cms-hcc) | 23 | no |
| 12 | renal cell carcinoma, unspecified laterality (cms-hcc) | 21 | no |
| 13 | uterine cancer (cms-hcc) | 21 | no |
| 14 | cancer related pain | 20 | no |
| 15 | renal cell carcinoma (cms-hcc) | 20 | no |
| 16 | urothelial carcinoma (cms-hcc) | 18 | no |
| 17 | cervical cancer (cms-hcc) | 17 | no |
| 18 | malignant neoplasm of cervix, unspecified site (cms-hcc) | 16 | no |
| 19 | urothelial cancer (cms-hcc) | 16 | no |
| 20 | gynecologic malignancy (cms-hcc) | 10 | no |
| 21 | malignant neoplasm of both ovaries (cms-hcc) | 10 | no |
| 22 | renal pelvis transitional cell malignant neoplasm, left (cms-hcc) | 10 | no |
| 23 | carcinomatosis (cms-hcc) | 9 | no |
| 24 | malignant neoplasm of endocervix (cms-hcc) | 9 | no |
| 25 | endometrial carcinoma (cms-hcc) | 8 | no |
| 26 | endometrioid adenocarcinoma of uterus (cms-hcc) | 8 | no |
| 27 | malignant neoplasm of endometrium (cms-hcc) | 8 | no |
| 28 | malignant neoplasm of left ovary (cms-hcc) | 8 | no |
| 29 | neoplastic malignant related fatigue | 8 | no |
| 30 | adenocarcinoma (cms-hcc) | 7 | no |
| 31 | malignant gastrointestinal stromal tumor (gist) of stomach (cms-hcc) | 7 | no |
| 32 | malignant neoplasm of prostate (cms-hcc) | 7 | no |
| 33 | malignant neoplasm of uterus, unspecified site (cms-hcc) | 7 | no |
| 34 | renal cancer (cms-hcc) | 7 | no |
| 35 | renal pelvis transitional cell malignant neoplasm, right (cms-hcc) | 7 | no |
| 36 | cancer (cms-hcc) | 6 | no |
| 37 | cancer of kidney (cms-hcc) | 6 | no |
| 38 | leiomyosarcoma (cms-hcc) | 6 | no |
| 39 | malignant neoplasm of overlapping sites of cervix (cms-hcc) | 6 | no |
| 40 | malignant neoplasm of right ovary (cms-hcc) | 6 | no |


# Appendix B. O3: name rules for returns to the operating room

Generated by `R/U28_appendix.R` from the code only. The appendix is not built from procedures recorded in population C, which are outcome data.

**Further procedure records.** A further procedure record is another operation (LOG_ID) of the same patient (MRN) whose operating-room entry is after the index operation's operating-room exit and before the index discharge:

`R/U24_lib.R`, lines 89–100 (verbatim):

```r
  89 | # ---------- 同次住院再次手术 ----------
  90 | # 同一 MRN 的另一个 LOG_ID，其 IN_OR_DTTM 在本台 OUT_OR_DTTM 之后、本次 HOSP_DISCH_TIME 之前（与 N1 的「同次住院再次手术」规则相同）
  91 | REOP_EXCL <- paste0("\\b(", paste(c("TRACHEOSTOMY", "GASTROSTOMY", "CENTRAL LINE", "PORT", "CATHETER", "BRONCHOSCOPY", "ENDOSCOPY", "EGD", "COLONOSCOPY", "WOUND VAC", "DRESSING"), collapse = "|"), ")\\b")
  92 | reop_pairs <- function(ids) {
  93 |   info <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "MRN", "IN_OR_DTTM", "OUT_OR_DTTM", "HOSP_DISCH_TIME", "PRIMARY_PROCEDURE_NM"),
  94 |                        colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  95 |   info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), disch = parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME"))]
  96 |   me <- info[LOG_ID %in% ids, .(LOG_ID, MRN, out_or, disch)]
  97 |   oth <- info[MRN %in% me$MRN, .(MRN, LOG_ID2 = LOG_ID, in_or2 = in_or, name2 = PRIMARY_PROCEDURE_NM)]
  98 |   x <- merge(me, oth, by = "MRN", allow.cartesian = TRUE)[LOG_ID2 != LOG_ID & !is.na(in_or2) & !is.na(out_or) & !is.na(disch) & in_or2 > out_or & in_or2 < disch]
  99 |   x[, minor := grepl(REOP_EXCL, toupper(name2), perl = TRUE)]
 100 |   x[, .(LOG_ID, LOG_ID2, name2, minor)]
```

**U24 minor-procedure rule** (`REOP_EXCL`, line 91): the upper-cased procedure name contains any of the listed terms as a whole word or phrase (`\b(...)\b`), for example TRACHEOSTOMY, PORT or DRESSING anywhere in the name.

**U24b H2c rule** (used for O3):

`R/U24b_lib.R`, lines 68–70 (verbatim):

```r
  68 | # ---------- 回手术室的手术（H2c）：在 U24 敏感性定义之外再排除介入、置管、诊断性操作 ----------
  69 | REOP_EXCL2 <- "^(IR|GI)\\b|\\b(INSERTION, DRAIN|THORACENTESIS|PERICARDIOCENTESIS|ECHOCARDIOGRAM|ERCP|SIGMOIDOSCOPY|POUCHOSCOPY|FILTER, INFERIOR VENA CAVA|ASPIRATION BONE MARROW|TUBE CHECK|CYSTOSCOPY)\\b"
  70 | h2c_keep <- function(rp) !rp$minor & !grepl(REOP_EXCL2, toupper(rp$name2), perl = TRUE)
```

- A further procedure counts for O3 only if it is not minor under the U24 rule and does not match `REOP_EXCL2`.
- `^(IR|GI)\b`: the upper-cased name starts with the prefix IR or GI followed by a word boundary (for example a name beginning "IR " or "GI "); IR or GI elsewhere in the name does not match this part.
- The other terms match as whole words or phrases anywhere in the upper-cased name: INSERTION, DRAIN; THORACENTESIS; PERICARDIOCENTESIS; ECHOCARDIOGRAM; ERCP; SIGMOIDOSCOPY; POUCHOSCOPY; FILTER, INFERIOR VENA CAVA; ASPIRATION BONE MARROW; TUBE CHECK; CYSTOSCOPY.
- The rules were derived in gastrointestinal surgery (R0) and are applied mechanically to all procedure names in population C.
- O3 is missing (and the patient excluded from O3) when the discharge time is missing or earlier than leaving the operating room (protocol §4).


# Appendix C. MPOG BP-03 specification (text record)

**Source.** MPOG measure specification BP-03, https://measures.mpog.org/Spec/Public/34.

**Access.** The page was read on 21 and 22 October 2026 with a web reader. On 22 October 2026, automated retrieval returned only a login form, so no copy of the page could be archived. The text below records what was displayed. Quotation marks mark wording reported verbatim by the reader; the other items are paraphrases.

**Version history.**
- Published 2019.
- Revisions concerning exclusions:
  - 6/21/2021: obstetric anaesthesia type phenotype considered; valid measure duration added.
  - 6/09/2022: new phenotype "Preop Blood Pressure Mean" used.
  - 7/12/2022: first in-room blood pressure added as a backup to the preoperative mean blood pressure.
- Last reviewed 9/26/2022; quality committee vote "Continue as is"; next review listed as 2025.

**Key definitions.**
- **Description:** intraoperative hypotension avoided, i.e. cumulative time with MAP below 65 mmHg "<15 minutes cumulatively".
- **Success criteria:**
  - "MAP <65mmHG that does not exceed cumulative time of 15 minutes", or
  - "MAP ≥65mmHG throughout case length".
- **Threshold:** 90%.
- **Inclusions:** all adult patients requiring anaesthesia. **Exclusions:** field blank.
- **Measure time period:** anaesthesia start to patient out of room.
  - The start is the first blood-pressure reading after the latest of anaesthesia start, patient in room and data-capture start.
  - The end is patient out of room, then data-capture end, then anaesthesia end.
  - Only valid MPOG cases are included.
- **Artefacts:** values come from the Blood Pressure Observations phenotype, which removes artefacts. If a minute has several values and one is an artefact, the valid value is used.
- **Two methods:** when two blood-pressure monitoring methods are present, "the higher MAP will be used to determine measure compliance".
- **Gaps:** "the last MAP prior to the gap will be applied for up to 5 minutes". At the end of the period, the carry-forward is limited to 5 minutes or the measure end time, whichever is shorter.
- **Provider attribution:** all providers on a case whose individual cumulative time below 65 mmHg exceeds 15 minutes.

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

# Appendix E. Code freeze

Generated by `R/U28_appendixE.R` from the frozen commit (protocol §7, step 2).

- **Tag:** `v3-prereal-freeze-r2`
- **Commit:** `597159d81cb3b2ab70c9f1be2d33f5408a09fafb`
- **Commit date:** 2026-10-22 19:06:54 +0800
- **Masked runs (§7, step 1):** this code was run twice on the real data with the outcomes permuted; both runs completed and the SHA-256 hashes of all result files were identical. No masked output was opened; the masked outputs were deleted after the freeze without being opened.

**Analysis files.** All U28 scripts, every library file they source (followed recursively), the U28 unit tests, this protocol and the list of implementation choices (`protocol/U28_implementation_choices.md`, in Chinese).
Hashes are of the file contents stored in the frozen commit and do not depend on the line-ending setting of a checkout.
They can be checked with `git cat-file blob v3-prereal-freeze-r2:<path> | sha256sum`.

| File | SHA-256 |
|---|---|
| `config.R` | `0ea1f9faa3fab3d51e9016e57c839c2e65e4d4338c47c7bf6daa0a97156bb574` |
| `protocol/OSF_protocol_v3.0_registration.md` | `599b09ba15600575696b96acb569afa3134403a740e811cde64564af5b987beb` |
| `protocol/U28_implementation_choices.md` | `640909a107456abced187a9444abff9354da0fd8d0d0d67b8e1031610d548763` |
| `R/U24_lib.R` | `d36c8087d8c1df5211b84b3b1c0e138871a990fa3169266d9a879574e5dcdb32` |
| `R/U24b_lib.R` | `bef2c69b25c5bb29d351718c2b9a34f82dfa1e78428e986911ef5ac791279f64` |
| `R/U27_lib.R` | `40b5d1b3541b5463cc2b1251ab124e4217c05ffbd86cc7a1fb08d7d44c64d593` |
| `R/U28_appendix.R` | `3b77bf9ad46557c4bcadb5f74317975b7979f7d002a98bc8d0e22e3ace13e123` |
| `R/U28_appendixE.R` | `923d3e43e8102e64b7b7dc612fe0c41dcc60b29aa945b4a9d8f94ed543666e06` |
| `R/U28_c1.R` | `9d88d072cee1b411e1a3c6d1a3b600685a2ba3c2697e9850f91652f3d3b858f8` |
| `R/U28_data.R` | `06c1683e2e82a18153e49e9a0f2d03f0f6e0167ed6075d735d0601f720b25f46` |
| `R/U28_drill.sh` | `a7a9a99a27054d890ff6c9b81c4633eccd3704a5fb131ec596b53b0f6e787417` |
| `R/U28_eventcount.R` | `84c5fcf986e050ccae8c837fda5664bbca69a4f929c65ced19765d80076bbbc9` |
| `R/U28_l.R` | `ac112e5768a42aa45a684907d3c35d10a1b7b7a3d605c374bc5150ffb46ac252` |
| `R/U28_lib_c1.R` | `d25fb2bc6ee5040e52a4c2bbdfd0d23d66875d8dfc21c26f758a4f8c96d275ba` |
| `R/U28_lib_l.R` | `be1b14db64da7bd9abf92051cdbdfb9b2f4198d5851ea5c7e989e2eb30177ab7` |
| `R/U28_lib_m.R` | `001c15a92bfbf0bbde30703dd20b871dd4616f1ce77e9ae38f1b851cf29b3538` |
| `R/U28_m.R` | `410f310339248af6dca1c619ef442f9b4a2e58aa552c65cfc04f61f193b847c7` |
| `R/U28_m6.R` | `81d2bfa9245c2489aa2bed06e5fc187ca5b9383d32034de5911109a85e011cae` |
| `R/U28_regcopy.R` | `96673c46171e129c18b1a3a54a903949adeb57258fb3c7909a47d9e99c3c5a36` |
| `R/U28_regcopy2.R` | `566893a7d54df6f295a54ed5b015e8bb253fa88a936a7241b9dd799ab38a323a` |
| `R/UC0_lib.R` | `e23b00864ba6131cd3119a8f357eca50dcdfe90e11ea5a222880f1aeaa165cfa` |
| `R/UC0b_lib.R` | `9e5d0beffe214afff0abb3e7a5ecf37d4dbf47d9f15e5a19a8b73be80db9401b` |
| `R/UC0b2_lib.R` | `f338b51ffd5420da02e48e9076b71d15b50399517973aa42bde1654ff555a2b4` |
| `R/UC0b3_lib.R` | `a857835b52c79b5bc37a4835dfb603bc8d643f9bcb5f546fb82230503a8fb86a` |
| `R_exposure_engine.R` | `8207828b7e3a8d0c1030bc64189fdfa2eaef6f2d44867dff435ac7f331411c8a` |
| `tests/test_U28_c1.R` | `0df7c9cb592cf68816b8baa9b27b24c5a1c2a0bf97016c0142edfcd509c48bf9` |
| `tests/test_U28_l.R` | `a7211f25c1d9bc5aa48a87d455f4a8ac083b2185925424ceca2a493a25275905` |
| `tests/test_U28_m.R` | `25a9727560bf94e88444f8920408f6ac4735e5ead88040929099f718a3552d71` |
| `tests/test_U28_pipeline.R` | `a34b520128f734e4e185da3969ce581e3cf13b6be45dd8a1181b977ea4279c92` |
| `U_moduleA_engine.R` | `e3e424b9ebc7a70897456705ff6153da43a11455759810ab45067e3397d74030` |
| `U_retry.R` | `ec520b76272847371f8ba62b9ba71fd629c0c96a7118492b78a2bfe2b0772ff8` |
| `U_vitaldb_prep.R` | `aab39d8ecab639ec39cf16178f8fa2cc0a530ecb51c277e8e9343486641cfdc5` |
| `U10_outcome_guard.R` | `f3aa38aee6f41bf33027a1d317619f4a51600acb86f640003f244f86658592bd` |
| `U10_T5_lib.R` | `747e0dd7df9d0e662e1798fd5dfd2c88b839363b60bc6bac9e1c42a9e6e48fb9` |
| `U11_gamma.R` | `b16136be94b164368ae8b01e321a0e95ec990dd3658725b06c918f2d4eee6e55` |
| `U12_lib.R` | `e660ad6cf0bb87e8f8f6b28dd441fac75096f5c87b358f7a1b9fe0b0eafcb256` |
| `U15_stability.R` | `bf96e0b82a17e68e9316703502a15ba8240fb5fa191a095253946148393d7eca` |
| `U9_tools.R` | `c21dde1a5cc6b2cf71bb2a68ac26896013adb2ca0e1ba986656997d44662b4a5` |
| `U9b_lib.R` | `cf786a0ad0f54ceff0b0ff37c3c5493294e8f9828ee8950794a88d6037294152` |


