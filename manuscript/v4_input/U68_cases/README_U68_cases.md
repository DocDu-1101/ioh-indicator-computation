# U68 test inputs (synthetic only; no patient data)

All files are synthetic and were written by Claude (project supervisor) on 7 November 2026. Expected values are in a separate, sealed archive (`U68_expected_sealed.zip`). It must not be opened until the program results have been committed (see the U68 instruction).

## Part A. Exposure (MOVER format)

- **`cases.csv`.** Columns: case_id, in_room, out_room, anes_start, anes_end, tests.
  - Clock times are `YYYY-MM-DD HH:MM:SS`; an empty cell means the time is missing.
  - `tests` says what the case exercises.
- **`readings.csv`.** One row per blood-pressure record. Columns: case_id, time, source, map, sbp, dbp.
  - `source` is `ART` (invasive arterial) or `NIBP` (cuff).
  - `map`: a directly recorded mean pressure, in mmHg. It is empty for a systolic/diastolic record.
  - `sbp` and `dbp`: filled only for systolic/diastolic records (cases H04 and H15).
  - Two records can share a timestamp (cases H03 and H04): keep both.

## Part A. Exposure (VitalDB format)

- **`vitaldb_cases.csv`.** Columns: caseid, casestart, caseend, anestart, aneend. Values are seconds relative to the recording start (casestart = 0). anestart is −60: anaesthesia starts one minute before recording.
- **`vitaldb_readings.csv`.** Columns: caseid, src, sec, val.
  - `src` is `ART` (ART_MBP) or `NIBP` (NIBP_MBP).
  - These are the extracted values, as in `bp_readings_r2.parquet`.

## Part B. Outcome quantities and covariate coding (MOVER fields)

- **`outcome_patients.csv`.** Columns: pid, procedure_group, OUT_OR_DTTM, HOSP_DISCH_TIME, DISCH_DISP, o3_given.
  - `procedure_group` uses two of the eight registered groups: colorectal and hysterectomy.
  - An empty HOSP_DISCH_TIME or DISCH_DISP means missing.
  - `o3_given` (0, 1 or empty) is supplied only to test the O4 rule; O3 itself is not derived here.
- **`covariate_cases.csv`.** Columns: LOG_ID, MRN, ASA_RATING_C, PRIMARY_PROCEDURE_NM, IN_OR_DTTM, OUT_OR_DTTM.
- **`covariate_visit_dx.csv`.** Index-visit diagnoses: log_id, diagnosis_code, dx_name.
- **`covariate_history_dx.csv`.** Undated history diagnoses: mrn, diagnosis_code, dx_name.
- A patient with no diagnosis rows has none recorded.

## Part C. Statistical functions (synthetic analysis data, 1,500 patients)

**`synthetic_stats_input.csv`** columns:

| Column | Content |
|---|---|
| id | 1–1,500 |
| age | years, integer |
| female | 1 = female |
| asa | `1-2`, `3` or `4-5` |
| g8 | colorectal, upper_gi, hpb, cystectomy, nephrectomy, prostatectomy, hysterectomy or exenteration: the eight registered groups (hpb = hepatopancreatobiliary; exenteration = exenteration, cytoreduction or HIPEC) |
| mis | 1 = minimally invasive |
| case_min | case duration in minutes; the models use log(case_min) |
| htn, dm, ckd, anemia, malig, nonelective | 0/1 |
| minutes | engine minutes with MAP < 65 mmHg (30 patients have exactly 15.00) |
| spec_minutes | specification minutes, used for the flag of the comparison rule in Module L and for secondary analysis 5 |
| stay_h | postoperative stay in hours; empty = uncomputable |
| disch_disp | `Home Routine`, `Skilled Nursing Facility` or `Expired`; empty = missing |
| o3 | return to the operating room, 0/1; empty = missing |
| in_n4 | 1 = one of 33 patients treated as "screened", for secondary analysis 7 |

Four broad groups:
- gastrointestinal: colorectal, upper_gi and hpb;
- urological: cystectomy, nephrectomy and prostatectomy;
- hysterectomy;
- exenteration.

The O1–O4 values are not given. The program should derive them from stay_h, disch_disp, o3 and g8, as for population C.
