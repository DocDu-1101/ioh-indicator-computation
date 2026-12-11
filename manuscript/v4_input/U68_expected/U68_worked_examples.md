# U68 worked examples: hand calculation of the test cases (synthetic; no patient data)

Prepared by Claude (project supervisor), 7 November 2026. Every expected value below was worked out step by step from the written rules, without running the study code, and then cross-checked with a separate script written from the same rules (`rules_check.py`, which has never seen the study code). Each case is small enough to check by hand in a few minutes.

## Rules used (from the registered documents, not from the code)

Sources: protocol v3.0 §2, §3 and §5; implementation choices 2.2–2.4 and 3.14; Supplementary Material S7 and S11.4 (Table S11.4a).

- **Valid values.** MAP 20–200 mmHg inclusive; outside that range removed. When MAP is computed from systolic and diastolic pressure, systolic must exceed diastolic. A directly recorded MAP is preferred to a computed one at the same time; several values at the same time point are combined by their median.
- **MAP formula.** The written rules do not give it. These cases assume MAP = (systolic + 2 × diastolic) / 3. Rows that depend on it are marked *assumption*.
- **Engine.**
  - Window: in room to out of room. If either is missing, anaesthesia start to end. Undefined if those are also missing, or if the end is not after the start.
  - Source: arterial for the whole case if at least 10 valid arterial records lie in the window, counted before records with the same time are combined; otherwise cuff.
  - Exact timestamps. Each value covers time until the earliest of the next value, 15 minutes later, or the window end. Values before the window start are not carried in.
- **Specification.**
  - Window start: the first valid reading of either source at or after the later of anaesthesia start and in room (the other time is used if one is missing; undefined if both are missing).
  - Window end: out of room, otherwise anaesthesia end.
  - MOVER timestamps are assigned to the minute in which they fall, after the window has been located on the exact timestamps.
  - In each minute with both sources, the higher value is used. Sources are combined first, then carried forward for at most 5 minutes (`SPEC`).
  - `SPEC_ORD2`: each source is carried forward separately, then the higher value is taken.
  - `SPEC_CF15`: as `SPEC` with a 15-minute limit.
  - `F_inv_*`: the engine source rule, counted within the specification window.
- **Five-minute medians (`F_hi_5_med0`; arterial-line cases only).**
  - The arterial series is replaced by medians on a 5-minute grid starting at the specification window start.
  - A grid window is valid if arterial readings, each covering until the next arterial reading but at most 120 seconds, cover at least 240 seconds of it, and it contains at least one reading.
  - A valid median covers its own 5 minutes and is not carried forward.
  - In each minute, the higher of the median and a cuff value recorded in that minute is used.
  - A cuff value recorded inside a median window affects only its own minute.
  - A cuff value recorded outside median windows is carried until the earliest of the next minute with a recorded value (a median-covered minute counts), 5 minutes, or the window end.
- **Counting.**
  - W: window length. H: minutes below 65 mmHg (strictly). NH: covered minutes at 65 mmHg or more. U = W − H − NH.
  - Boundary >15: flagged if H > 15; not flagged if H + U ≤ 15; otherwise indeterminate.
  - Boundary ≥15: flagged if H ≥ 15; not flagged if H + U < 15; otherwise indeterminate.
- **Eligibility (engine).** At least 10 readings, and monitored time (W − U) at least 50% of the engine window.
- **VitalDB.**
  - Each minute takes the median of that source's valid values; minute cells are counted from the recording start.
  - Engine window: anaesthesia start to end. Specification window: from the first valid minute at or after the later of anaesthesia start and recording start, to the recording end.

Notation: times are clock times on 1 January 2026. "cuff" = NIBP, "art" = invasive arterial. Minutes are written as from–to; an interval includes its start, not its end.

---

### H01. Cuff only: the engine's 15-minute limit, an uncovered end, and H exactly 15

**Case.**
- Times: in room 08:00, out 08:40; anaesthesia 08:02–08:38.
- Cuff readings: 08:00 70, 08:05 60, 08:10 62, 08:15 64, 08:20 80.

**ENG** (window 08:00–08:40, W 40):

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:00–08:05 | 70 | NH | 5 |
| 08:05–08:10 | 60 | H | 5 |
| 08:10–08:15 | 62 | H | 5 |
| 08:15–08:20 | 64 | H | 5 |
| 08:20–08:35 | 80 | NH | 15 (limit) |
| 08:35–08:40 | — | U | 5 |

- Totals: H 15, NH 20, U 5.
- >15: H is not above 15, and H + U = 20 > 15 → **indeterminate**. ≥15: H ≥ 15 → **flagged**.
- Eligibility: 5 readings (fewer than 10) → **not eligible**. Coverage 35/40 = 87.5%.

**SPEC.** The later of anaesthesia start (08:02) and in room (08:00) is 08:02, so the first valid reading at or after it is 08:05. The 08:00 reading is outside the window. Window 08:05–08:40, W 35:

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:05–08:20 | 60, 62, 64 | H | 15 |
| 08:20–08:25 | 80 | NH | 5 (limit) |
| 08:25–08:40 | — | U | 15 |

- Totals: H 15, NH 5, U 15 → **indeterminate** / **flagged**.
- `SPEC_ORD2` = `SPEC` (cuff only).
- `SPEC_CF15`: 80 covers 08:20–08:35, and 08:35–08:40 is U. H 15, NH 15, U 5 → **indeterminate** / **flagged**.

### H02a. Engine coverage exactly 50% (inclusion boundary)

**Case.**
- Times: in room 08:00, out 09:00; anaesthesia 08:00–09:00.
- Cuff: 70 at every minute 08:00–08:09 (10 readings); 60 at 08:54. Eleven readings in all.

**ENG** (W 60):

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:00–08:24 | 70 | NH | 24 (9 + 15 from the 08:09 reading) |
| 08:24–08:54 | — | U | 30 |
| 08:54–09:00 | 60 | H | 6 (window end) |

- Totals: H 6, NH 24, U 30 → **indeterminate** / **indeterminate**.
- Eligibility: 11 readings; monitored 30 of 60 = 50% → **eligible** (the boundary is inclusive).

**SPEC** (start 08:00, W 60):

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:00–08:14 | 70 | NH | 14 (9 + 5) |
| 08:14–08:54 | — | U | 40 |
| 08:54–08:59 | 60 | H | 5 |
| 08:59–09:00 | — | U | 1 |

- Totals: H 5, NH 14, U 41 → **indeterminate** / **indeterminate**.
- `SPEC_ORD2` = `SPEC`.
- `SPEC_CF15` = ENG here: H 6, NH 24, U 30.

### H02b. Engine coverage below 50% with 10 readings

**Case.** As H02a, but 70 at every minute 08:00–08:08 (9 readings), plus 60 at 08:54: ten readings.

**ENG.**
- 70 covers 08:00–08:23 (8 + 15): NH 23. U 08:23–08:54 (31). 60 covers 08:54–09:00: H 6.
- Totals: H 6, NH 23, U 31 → **indeterminate** / **indeterminate**.
- Eligibility: 10 readings, but monitored 29 of 60 = 48.3% → **not eligible**.

**SPEC.**
- 70 covers 08:00–08:13: NH 13. U 08:13–08:54 (41). 60 covers 08:54–08:59: H 5. U 08:59–09:00 (1).
- Totals: H 5, NH 13, U 42 → **indeterminate** / **indeterminate**.
- `SPEC_ORD2` = `SPEC`.
- `SPEC_CF15`: H 6, NH 23, U 31.

### H03. Ten arterial records at nine times: the arterial-line condition is counted before combining

**Case.**
- Times: in room 08:00, out 08:30; anaesthesia 08:00–08:30.
- Arterial: 60 at every minute 08:10–08:18, plus a second record of 62 at 08:18: ten records at nine times. At 08:18 the two direct values combine to their median, 61.
- Cuff: 75 at 08:00, 08:05, 08:20 and 08:25.
- Arterial-line condition: 10 valid arterial records → **met** (`art_line` TRUE). If the code counted combined time points (9), the case would be cuff-only and ENG would give H 0.

**ENG** (arterial for the whole case; W 30):

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:00–08:10 | — (cuff not used) | U | 10 |
| 08:10–08:18 | 60 | H | 8 |
| 08:18–08:30 | 61 | H | 12 (window end, within 15) |

- Totals: H 20, NH 0, U 10 → **flagged** / **flagged**.

**SPEC** (start 08:00 at the cuff reading; W 30). No minute has both sources:

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:00–08:10 | 75 | NH | 10 |
| 08:10–08:18 | 60 | H | 8 |
| 08:18–08:20 | 61 | H | 2 |
| 08:20–08:30 | 75 | NH | 10 |

- Totals: H 10, NH 20, U 0 → **not flagged** / **not flagged**.

**Other implementations.**
- `SPEC_ORD2`: the cuff covers 08:00–08:10 and 08:20–08:30; arterial 61 covers 08:18–08:23. Higher of the two in each minute: H 10, NH 20, U 0.
- `SPEC_CF15`: no gap longer than 5 minutes, so equal to `SPEC`.
- `F_inv_5_full`: arterial only. 08:10–08:18 H 8; 61 covers 08:18–08:23, H 5; U 08:00–08:10 and 08:23–08:30 (17). H 13, NH 0, U 17 → **indeterminate** / **indeterminate**.
- `F_inv_15_full`: as ENG. H 20, U 10 → **flagged**.
- `F_hi_5_med0`:
  - Grid windows from 08:00. Valid: 08:10–08:15 (300 s observed, median 60) and 08:15–08:20 (300 s; the 08:18 reading covers to 08:20; median 60). The others have no arterial reading.
  - Cuff 75 at 08:00 covers 08:00–08:05; 75 at 08:05 covers 08:05–08:10, stopping at the median-covered minute 08:10; cuff 08:20–08:30.
  - H 10, NH 20, U 0 → **not flagged**.
- Eligibility: depends on whether readings are counted as records (10) or time points (9) → *assumption*; record what the program does.

### H04. MAP from systolic/diastolic; a direct MAP and a systolic/diastolic record at the same time; a pair with systolic not above diastolic

**Case.**
- Times: in room 08:00, out 08:30; anaesthesia 08:00–08:30. Cuff only.

| Time | Record | MAP used |
|---|---|---|
| 08:00 | 120/70 | (120 + 140) / 3 = 86.67 |
| 08:05 | 90/51 | (90 + 102) / 3 = 64.00 |
| 08:10 | direct 66, and 84/48 (computed 60.00) | direct preferred → 66 |
| 08:12 | 60/60 | removed (systolic not above diastolic) |
| 08:15 | 96/51 | (96 + 102) / 3 = 66.00 |
| 08:20 | direct 62 | 62 |
| 08:25 | direct 70 | 70 |

**ENG = SPEC** (W 30, each value 5 minutes):
- 86.67 NH; 64.00 H; 66 NH; 66.00 NH; 62 H; 70 NH.
- Totals: H 10, NH 20, U 0 → **not flagged** / **not flagged**.
- `SPEC_ORD2` and `SPEC_CF15` give the same.

**What other behaviours would give.**
- The 08:12 pair kept → 08:12–08:15 counts as H, giving H 13.
- The median of the two 08:10 values (63) used → H 15, which is flagged under ≥15.
- (Systolic + diastolic)/2 used → the 08:05 value would be 70.5, giving H 5.

Rows of this case are *assumption* (MAP formula), except the direct-MAP preference and the systolic > diastolic rule, which are written rules.

### H05. A reading before in room is not carried in; anaesthesia start missing; H + U exactly 15

**Case.**
- Times: in room 08:00, out 08:40; anaesthesia start **missing**, end 08:38.
- Cuff: 07:55 50, 08:03 70, 08:08 60, 08:13 60, 08:18 60, then 75 at 08:23, 08:28, 08:33 and 08:38.

**ENG** (in and out present, so 08:00–08:40, W 40):
- 08:00–08:03 U (3): the 07:55 reading is not carried in.
- 70 covers 08:03–08:08 (NH 5); 60 covers 08:08–08:23 (H 15); 75 covers 08:23–08:40 (NH 17).
- Totals: H 15, NH 22, U 3 → **indeterminate** / **flagged**.
- Eligibility: 8 readings in the window → **not eligible**.

**SPEC.**
- With anaesthesia start missing, in room (08:00) is used. The first valid reading at or after it is 08:03. Window 08:03–08:40, W 37.
- NH 5 + H 15 + NH 17, U 0.
- Totals: H 15, NH 22, U 0.
- >15: H + U = 15 ≤ 15 → **not flagged**. ≥15: H ≥ 15 → **flagged**.
- `SPEC_ORD2` and `SPEC_CF15` give the same.

### H06. In room missing: the engine falls back to the anaesthesia window

**Case.**
- Times: in room **missing**, out 08:45; anaesthesia 08:05–08:40.
- Cuff: 08:00 80; 60 at 08:05, 08:10, 08:15, 08:20; 80 at 08:25, 08:30, 08:35; 60 at 08:40 and 08:44.

**ENG** (anaesthesia window 08:05–08:40, W 35):
- 60 covers 08:05–08:25 (H 20); 80 covers 08:25–08:40 (NH 15).
- The 08:00 reading is outside the window; the 08:40 reading lies at the window end and covers nothing.
- Totals: H 20, NH 15, U 0 → **flagged** / **flagged**.

**SPEC.**
- Start: anaesthesia start 08:05 (in room missing), so the first reading is 08:05. End: out of room 08:45. W 40.
- H 20 (08:05–08:25), NH 15 (08:25–08:40), H 4 (08:40–08:44), H 1 (08:44–08:45).
- Totals: H 25, NH 15, U 0 → **flagged** / **flagged**.
- `SPEC_ORD2` and `SPEC_CF15` give the same.

### H07. Timestamps with seconds; two cuff values in the same minute; a reading exactly at anaesthesia start

**Case.**
- Times: in room 08:00, out 08:30; anaesthesia 08:02–08:28.
- Cuff: 08:02:00 70, 08:06:40 60, 08:06:50 64, 08:11:30 58, 08:16:20 70, 08:21:10 59, 08:26:00 75.

**ENG** (exact times; W 30):

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:00:00–08:02:00 | — | U | 2.0000 |
| 08:02:00–08:06:40 | 70 | NH | 4.6667 |
| 08:06:40–08:06:50 | 60 | H | 0.1667 |
| 08:06:50–08:11:30 | 64 | H | 4.6667 |
| 08:11:30–08:16:20 | 58 | H | 4.8333 |
| 08:16:20–08:21:10 | 70 | NH | 4.8333 |
| 08:21:10–08:26:00 | 59 | H | 4.8333 |
| 08:26:00–08:30:00 | 75 | NH | 4.0000 |

- Totals: H 14.50, NH 13.50, U 2.00 → **indeterminate** / **indeterminate**.

**SPEC.**
- The window starts at the reading at 08:02:00, which is exactly at anaesthesia start ("at or after"). W 28.
- After assignment to minutes:
  - 08:02 → 70;
  - 08:06 → median(60, 64) = 62;
  - 08:11 → 58; 08:16 → 70; 08:21 → 59; 08:26 → 75.
- Coverage: 70 NH 4 (08:02–08:06); 62 H 5; 58 H 5; 70 NH 5; 59 H 5; 75 NH 4.
- Totals: H 15, NH 13, U 0 → **not flagged** (H + U = 15) / **flagged**.
- `SPEC_ORD2` and `SPEC_CF15` give the same.

### H08. Values 19, 20, 200 and 201 mmHg

**Case.**
- Times: in room 08:00, out 08:30; anaesthesia 08:00–08:30.
- Cuff: 08:00 19 (removed), 08:02 70, 08:07 201 (removed), 08:10 60, 08:15 20 (kept), 08:20 200 (kept), 08:25 62.

**ENG** (W 30):
- U 08:00–08:02 (2).
- 70 covers 08:02–08:10 (NH 8): the removed 201 does not interrupt it.
- 60 H 5; 20 H 5; 200 NH 5; 62 H 5.
- Totals: H 15, NH 13, U 2 → **indeterminate** / **flagged**.

**SPEC.**
- The window starts at 08:02, because the 19 is removed. W 28.
- 70 covers 08:02–08:07 (NH 5), then U 08:07–08:10 (3).
- 60 H 5; 20 H 5; 200 NH 5; 62 H 5.
- Totals: H 15, NH 10, U 3 → **indeterminate** / **flagged**.
- `SPEC_ORD2` = `SPEC`.
- `SPEC_CF15`: 70 covers 08:02–08:10. H 15, NH 13, U 0 → **not flagged** / **flagged**.

### H09. Arterial line removed at 08:19: order of source combination and carry-forward

**Case.**
- Times: in room 08:00, out 08:30; anaesthesia 08:00–08:30.
- Arterial: 60 at every minute 08:00–08:19 (20 records).
- Cuff: 08:00 70, 08:10 72, 08:20 80, 08:25 62.

**ENG** (arterial whole case): 60 covers 08:00–08:30 (the 08:19 value runs to the window end, within 15 minutes). H 30, NH 0, U 0 → **flagged**.

**SPEC** (combine, then carry 5):
- Minutes with both sources: 08:00 → max(60, 70) = 70; 08:10 → max(60, 72) = 72.
- Coverage: 70 NH 1; 60 H 9 (08:01–08:10); 72 NH 1; 60 H 9 (08:11–08:20); 80 NH 5; 62 H 5.
- Totals: H 23, NH 7, U 0 → **flagged** / **flagged**.

**SPEC_ORD2** (carry each source 5 minutes, then the higher):
- Cuff covers 08:00–08:05 (70), 08:10–08:15 (72), 08:20–08:25 (80) and 08:25–08:30 (62). Arterial 60 covers 08:00–08:24.
- Higher in each minute: NH 5 (08:00–08:05), H 5 (08:05–08:10), NH 5 (08:10–08:15), H 5 (08:15–08:20), NH 5 (08:20–08:25), H 5 (08:25–08:30).
- Totals: H 15, NH 15, U 0 → **not flagged** (H + U = 15) / **flagged**.

**Other implementations.**
- `SPEC_CF15` = `SPEC` (H 23).
- `F_inv_5_full`: 60 covers 08:00–08:24 (H 24); U 6 → **flagged**.
- `F_inv_15_full`: H 30 → **flagged**.
- `F_hi_5_med0`:
  - Grid windows 08:00, 08:05, 08:10 and 08:15 are valid (300 s observed each), with median 60. 08:20 and 08:25 are invalid: no arterial reading inside them.
  - Cuff 70 (08:00) and 72 (08:10) are inside median windows, so each affects only its own minute.
  - Cuff 80 (08:20) covers 08:20–08:25; 62 covers 08:25–08:30.
  - H 23, NH 7, U 0 → **flagged**.

### H10. Five-minute medians: a low cuff value in the last minute of a valid median window (the corrected branch)

**Case.**
- Times: in room 08:00, out 08:20; anaesthesia 08:00–08:20.
- Arterial: 70 at every minute 08:00–08:09 (10 records).
- Cuff: 08:09 50, 08:16 75.

**ENG** (arterial): 70 covers 08:00–08:20. H 0, NH 20, U 0 → **not flagged**.

**SPEC.**
- 08:09 → max(70, 50) = 70. The value 70 is carried 08:09–08:14. U 08:14–08:16 (2). 75 covers 08:16–08:20.
- Totals: H 0, NH 18, U 2 → **not flagged**.
- `SPEC_ORD2`: the same, H 0, NH 18, U 2; the cuff value 50 is always below the arterial 70.
- `SPEC_CF15`: 70 is carried until 08:16. H 0, NH 20, U 0.

**Other implementations.**
- `F_inv_5_full`: arterial only. 70 covers 08:00–08:14; U 08:14–08:20 (6). H 0, NH 14, U 6 → **not flagged**.
- `F_inv_15_full`: H 0, NH 20, U 0.
- `F_hi_5_med0`:
  - Valid windows: 08:00 and 08:05 (300 s each; the 08:09 reading covers to 08:10), each with median 70. 08:10 and 08:15 are invalid.
  - Minute 08:09: max(median 70, cuff 50) = 70.
  - The cuff 50 lies inside a median window, so it is **not** carried into 08:10–08:15.
  - U 08:10–08:16 (6); 75 covers 08:16–08:20.
  - Totals: H 0, NH 14, U 6 → **not flagged**.
  - The defect corrected in U42 would instead carry the 50 over 08:10–08:14, giving H 4 and U 2.

### H11. Five-minute medians: a window with exactly 240 s observed, a window with 180 s, and cuff values inside and outside median windows

**Case.**
- Times: in room 08:00, out 08:25; anaesthesia 08:00–08:25.
- Arterial (15 records): 08:00 60, 08:01 60; 08:05 58, 08:06 62, 08:07 61; 70 at 08:10–08:14; 63 at 08:15–08:19.
- Cuff: 08:00 72, 08:12 66, 08:17 68, 08:21 64.

**ENG** (arterial; exact times; 15-minute limit):

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:00–08:05 | 60 | H | 5 |
| 08:05–08:10 | 58, 62, 61 | H | 5 |
| 08:10–08:15 | 70 | NH | 5 |
| 08:15–08:25 | 63 | H | 10 (the 08:19 value runs to the window end) |

- Totals: H 20, NH 5, U 0 → **flagged** / **flagged**.

**SPEC** (combine, then carry 5):
- Minutes with both sources: 08:00 → 72; 08:12 → max(70, 66) = 70; 08:17 → max(63, 68) = 68.
- Coverage: 72 NH 1; 60 H 4 (08:01–08:05); 58, 62, 61 H 5; 70 NH 5; 63 H 2 (08:15–08:17); 68 NH 1; 63 H 3 (08:18–08:21); 64 H 4 (08:21–08:25).
- Totals: H 18, NH 7, U 0 → **flagged** / **flagged**.

**SPEC_ORD2.**
- Cuff carried separately covers:
  - 08:00–08:05 (72);
  - 08:12–08:17 (66);
  - 08:17–08:21 (68);
  - 08:21–08:25 (64).
- The arterial series covers 08:00–08:24 (the 08:19 value for 5 minutes).
- Higher in each minute:
  - 08:00–08:05: 72 → NH 5;
  - 08:05–08:10: 58, 62, 61 → H 5;
  - 08:10–08:15: 70 → NH 5;
  - 08:15–08:17: 66 → NH 2;
  - 08:17–08:21: 68 → NH 4;
  - 08:21–08:25: 64 → H 4.
- Totals: H 9, NH 16, U 0 → **not flagged** / **not flagged**.

**Other implementations.**
- `SPEC_CF15` = `SPEC` (H 18).
- `F_inv_5_full`: as ENG, but the 08:19 value covers only to 08:24. H 19, NH 5, U 1 → **flagged**.
- `F_inv_15_full` = ENG (H 20).

**`F_hi_5_med0`** (grid from 08:00):

| Grid window | Arterial observed | Valid? | Median |
|---|---|---|---|
| 08:00–08:05 | 08:00–08:01, then 08:01–08:03 (at most 120 s) = 180 s | no (< 240 s) | — |
| 08:05–08:10 | 08:05–08:06, 08:06–08:07, then 08:07–08:09 (120 s) = 240 s | yes (boundary) | median(58, 62, 61) = 61 |
| 08:10–08:15 | 300 s | yes | 70 |
| 08:15–08:20 | 300 s | yes | 63 |
| 08:20–08:25 | 60 s (from the 08:19 reading); no reading inside | no | — |

Values in each minute:

| From–to | Value | State | Minutes |
|---|---|---|---|
| 08:00–08:05 | cuff 72, carried to the median-covered minute 08:05 | NH | 5 |
| 08:05–08:10 | median 61 | H | 5 |
| 08:10–08:15 | median 70 (the cuff 66 is lower) | NH | 5 |
| 08:15–08:17 | median 63 | H | 2 |
| 08:17–08:18 | cuff 68 (inside a median window: own minute only) | NH | 1 |
| 08:18–08:20 | median 63 | H | 2 |
| 08:20–08:21 | — | U | 1 |
| 08:21–08:25 | cuff 64 | H | 4 |

- Totals: H 13, NH 11, U 1. >15: H + U = 14 ≤ 15 → **not flagged**. ≥15: H + U = 14 < 15 → **not flagged**.
- If the 240 s window were treated as invalid, 08:05–08:10 would be U, giving H 8 and U 6.

### H12. All cuff values are artefacts

**Case.**
- Times: in room 08:00, out 08:30; anaesthesia 08:00–08:30.
- Cuff: 08:05 10, 08:10 250, 08:15 15. All removed.

**Expected.**
- No valid reading: the engine gives no result, and the specification window is undefined (no valid reading to start it).
- All implementations: **NA** ("cannot be computed").
- Eligibility: 0 readings → **not eligible**.

### H13. In room and anaesthesia start both missing

**Case.**
- Times: in room missing, out 08:30; anaesthesia start missing, end 08:30.
- Cuff: 60 at 08:05, 08:10, 08:15, 08:20.

**Expected.**
- Engine: in room missing → anaesthesia window → anaesthesia start missing → undefined.
- Specification: both start times missing → undefined.
- All implementations: **NA**.

### H14. Out of room missing: the engine uses the whole anaesthesia window; the specification ends at anaesthesia end

**Case.**
- Times: in room 08:00, out **missing**; anaesthesia 08:05–08:35.
- Cuff: 60 at 08:00, 08:05, 08:10 and 08:15; 80 at 08:20, 08:25 and 08:30.

**ENG** (anaesthesia window 08:05–08:35, W 30; the 08:00 reading is outside):
- 60 covers 08:05–08:20 (H 15); 80 covers 08:20–08:35 (NH 15).
- Totals: H 15, NH 15, U 0 → **not flagged** (H + U = 15) / **flagged**.
- If in room (08:00) were combined with anaesthesia end, the 08:00 reading would add 5 minutes of H.

**SPEC.**
- Start: later of anaesthesia start 08:05 and in room 08:00 → first reading 08:05. End: anaesthesia end 08:35. W 30.
- Same totals: H 15, NH 15, U 0 → **not flagged** / **flagged**.

### H15. Registered artefact rules against the 2020 public version

**Case.**
- Times: in room 08:00, out 08:30; anaesthesia 08:00–08:30.
- Cuff: 08:00 direct 70; 08:05 direct 15; 08:10 direct 250; 08:15 100/97 (MAP 98); 08:20 direct 62; 08:25 direct 70.

**Registered rules** (20–200; systolic > diastolic). The 15 and 250 are removed; 100/97 is kept.
- ENG: 70 covers 08:00–08:15 (NH 15, at the 15-minute limit); 98 NH 5; 62 H 5; 70 NH 5. H 5, NH 25, U 0 → **not flagged**.
- SPEC:
  - 70 covers 08:00–08:05 (NH 5); U 08:05–08:15 (10); 98 NH 5; 62 H 5; 70 NH 5.
  - H 5, NH 15, U 10. >15: H + U = 15 → **not flagged**. ≥15: H + U = 15 is not < 15, and H < 15 → **indeterminate**.
  - `SPEC_ORD2` = `SPEC`.
  - `SPEC_CF15`: 70 covers 08:00–08:15. H 5, NH 25, U 0.

**2020 public version** (`SPEC_G2`, U33: MAP ≥ 10, no upper limit, systolic and diastolic at least 5 apart). The 15 and 250 are kept; 100/97 is removed.
- 70 NH 5 (08:00–08:05); 15 H 5; 250 NH 5; U 08:15–08:20 (5); 62 H 5; 70 NH 5.
- H 10, NH 15, U 5 → **not flagged** / **indeterminate**.

### V01. VitalDB: per-minute medians; anaesthesia starts one minute before recording

**Case.**
- Times (seconds from recording start): recording 0–1,800; anaesthesia −60 to 1,680.
- Cuff (NIBP) values: 30 s 70, 330 s 60, 630 s 62, 930 s 64, 1,230 s 80, 1,530 s 75. Each falls in minute 0, 5, 10, 15, 20 and 25.
- Arterial values: 610 s 50, 620 s 66, 630 s 67, all in minute 10. Median 66; the mean would be 61.
- Arterial minutes: 1 (fewer than 10), so the engine uses the cuff.

**ENG** (anaesthesia window, minute −1 to 28, W 29):
- Minute −1 to 0: U 1 (no value before recording start).
- 70 NH 5 (0–5); 60 H 5; 62 H 5; 64 H 5; 80 NH 5 (20–25); 75 NH 3 (25–28, window end).
- Totals: H 15, NH 13, U 1 → **indeterminate** (H + U = 16) / **flagged**.

**SPEC.**
- Start: the later of anaesthesia start and recording start is 0, so the first valid minute is 0. End: recording end, minute 30. W 30.
- Minute 10 → max(arterial 66, cuff 62) = 66.
- Coverage: 70 NH 5; 60 H 5; 66 NH 5; 64 H 5; 80 NH 5; 75 NH 5.
- Totals: H 10, NH 20, U 0 → **not flagged** / **not flagged**.
- `SPEC_ORD2`: the same.
- If the per-minute value were the mean (61), minute 10 would take max(61, 62) = 62 (H), giving H 15.
- Eligibility: 6 cuff minutes (fewer than 10) → **not eligible**.

---

## Part B. Outcome quantities (synthetic patients)

**Rules** (protocol §4; implementation choice 3.14):
- **Stay.** Discharge minus leaving the operating room, in hours. Missing if the discharge time is missing or earlier than leaving the operating room.
- **75th percentile.** Within the procedure group, R's type 7 algorithm, among patients with a computable stay, deaths included.
- **O1.** Stay strictly above the 75th percentile, or in-hospital death (disposition Expired). A patient with an uncomputable stay is an event if they died and is otherwise missing.
- **Death.** Disposition Expired. A missing disposition counts as no death.
- **O2.** Disposition not beginning with "Home", among survivors with a recorded disposition.
- **O4.** An event if any of death, O2 and O3 is an event; a non-event only if all three are known non-events; otherwise missing. O3 is given as an input here.

**Colorectal group.**
- Computable stays: 48, 72, 96, 120 and 144 hours.
- Type 7: h = (5 − 1) × 0.75 = 3, so the 4th ordered value is used → **120 h**.

**Hysterectomy group.**
- Computable stays: 24, 30, 36 and 60 hours.
- h = 3 × 0.75 = 2.25 → 36 + 0.25 × (60 − 36) → **42 h**.

| Patient | Group | Stay (h) | Disposition | O3 given | Death | O1 | O2 | O4 |
|---|---|---|---|---|---|---|---|---|
| P01 | colorectal | 48 | Home Routine | 0 | 0 | 0 | 0 | 0 |
| P02 | colorectal | 72 | Expired | 0 | 1 | 1 (death) | NA (died) | 1 |
| P03 | colorectal | 96 | Home Healthcare Outside 3 Days | 1 | 0 | 0 | 0 (begins with Home) | 1 (O3) |
| P04 | colorectal | 120 | Skilled Nursing Facility | 0 | 0 | 0 (equal to the percentile, not above) | 1 | 1 |
| P05 | colorectal | 144 | Home Routine | 0 | 0 | 1 | 0 | 0 |
| P06 | colorectal | NA (no discharge time) | Expired | NA | 1 | 1 (died) | NA | 1 (death) |
| P07 | colorectal | NA (discharge before leaving the room) | Home Routine | NA | 0 | NA | 0 | NA |
| P08 | hysterectomy | 24 | Home Routine | 0 | 0 | 0 | 0 | 0 |
| P09 | hysterectomy | 30 | Home Routine | 0 | 0 | 0 | 0 | 0 |
| P10 | hysterectomy | 36 | (missing) | 0 | 0 | 0 | NA (missing) | NA |
| P11 | hysterectomy | 60 | Hospice Home | 0 | 0 | 1 | 1 (does not begin with Home) | 1 |

**Covariate coding.** The rules are from protocol §4 Covariates and Supplementary Material S8.3 and S8.8. Approach and the ASA code 6 rule are written for the discovery cohort, so those rows are *assumption* for the confirmation-cohort code.
- A condition is present if a visit or history diagnosis matches the code or name pattern, and the name matches neither the exclusion pattern nor "family history". No record means the condition is absent.
- Any malignancy:
  - included: ICD-10 C00–C96, or names with malignant, carcinoma, cancer and similar terms;
  - excluded: names with history of, family history, benign, in situ and similar terms.
- ASA groups: 1–2, 3, 4–5; code 6 is missing.
- Approach: "LAPAROTOMY" → open; otherwise "LAPAROSCOP" or "ROBOT" → minimally invasive; otherwise open.
- Case duration: in room to out of room, in minutes, natural log.

| Case | Diagnoses | Expected |
|---|---|---|
| Q01 | none | all conditions 0; ASA 1 → 1–2; laparoscopic → MIS 1; 180 min (log 5.192957) |
| Q02 | visit I10 essential hypertension | hypertension 1; ASA 2 → 1–2; robot-assisted laparoscopic → MIS 1; 270 min |
| Q03 | history Z83.3 family history of diabetes | diabetes 0 (family history excluded); ASA 3; "EXPLORATORY LAPAROTOMY" → open; 240 min |
| Q04 | history 250.00 diabetes without mention of complication | diabetes 1 (code 25000 matches 250); ASA 4 → 4–5; open; 120 min |
| Q05 | visit I27.20 pulmonary hypertension | hypertension 0 (pulmonary hypertension excluded); ASA 5 → 4–5; MIS 1; 200 min |
| Q06 | history N18.3 chronic kidney disease stage 3; history D50.9 iron deficiency anemia | chronic kidney disease 1, anemia 1; ASA 3; open; 360 min |
| Q07 | history D57.3 sickle-cell trait | anemia 0 (trait excluded although the code matches); MIS 1; 150 min |
| Q08 | visit C18.7 malignant neoplasm of sigmoid colon | any malignancy 1; open; 240 min |
| Q09 | history Z85.038 personal history of malignant neoplasm | any malignancy 0 ("history of" excluded); MIS 1 |
| Q10 | visit D06.9 carcinoma in situ of cervix | any malignancy 0 ("in situ" excluded); open |
| Q11 | none | ASA 6 → missing (*assumption*); open; 120 min |
