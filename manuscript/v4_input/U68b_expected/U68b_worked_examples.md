# U68b worked examples (sealed): three new synthetic cases for the author's own hand calculation

Prepared by Claude (project supervisor), 7 November 2026, 22:18. Synthetic only. Written after the U68 comparison, for cases the author has not seen. The rules are those of `U68_worked_examples.md` (U68), which the frozen program matched in all 80 exposure rows. Every value below was worked out by hand and then checked with `rules_check.py` (output in `rules_check_output.txt`; table in `U68b_expected_exposure.csv`).

**Do not open before the author's completed worksheet has been committed and the program results of U68b have been tagged.**

Intervals include their start, not their end. H: MAP below 65; NH: 65 or more; U: uncovered.

## K01 (cuff only)

Times: in room 09:00, out 09:50; anaesthesia 09:04–09:46. Cuff: 08:58 72; 09:03 68; 09:09 62; 09:16 58; 09:21 66; 09:33 63; 09:36 70; 09:44 75.

**ENG** (window 09:00–09:50, W 50; cuff; 15-minute limit):

| From–to | Value | State | Min |
|---|---|---|---|
| 09:00–09:03 | — (08:58 is before the window and not carried in) | U | 3 |
| 09:03–09:09 | 68 | NH | 6 |
| 09:09–09:16 | 62 | H | 7 |
| 09:16–09:21 | 58 | H | 5 |
| 09:21–09:33 | 66 | NH | 12 |
| 09:33–09:36 | 63 | H | 3 |
| 09:36–09:44 | 70 | NH | 8 |
| 09:44–09:50 | 75 | NH | 6 |

H 15, NH 32, U 3 → >15: indeterminate (H not above 15; H + U = 18); ≥15: flagged.

**SPEC** (start: later of 09:04 and 09:00 is 09:04; first reading at or after it is 09:09; end 09:50; W 41; 5-minute limit):

| From–to | Value | State | Min |
|---|---|---|---|
| 09:09–09:14 | 62 | H | 5 |
| 09:14–09:16 | — | U | 2 |
| 09:16–09:21 | 58 | H | 5 |
| 09:21–09:26 | 66 | NH | 5 |
| 09:26–09:33 | — | U | 7 |
| 09:33–09:36 | 63 | H | 3 |
| 09:36–09:41 | 70 | NH | 5 |
| 09:41–09:44 | — | U | 3 |
| 09:44–09:49 | 75 | NH | 5 |
| 09:49–09:50 | — | U | 1 |

H 13, NH 15, U 13 → indeterminate under both thresholds.

## K02 (arterial line with cuff)

Times: 10:00–10:30 for room and anaesthesia. Arterial: 10:02 64; 10:04 62; 10:06 70; 10:08 63; 10:10 210 (removed, above 200); 10:12 61; 10:14 60; 10:16 66; 10:18 59; 10:20 64; 10:22 68; 10:25 66 (11 valid records → arterial line). Cuff: 10:00 72; 10:09 66; 10:15 58; 10:24 70.

**ENG** (arterial for the whole case; cuff not used; W 30):

| From–to | Value | State | Min |
|---|---|---|---|
| 10:00–10:02 | — | U | 2 |
| 10:02–10:04 | 64 | H | 2 |
| 10:04–10:06 | 62 | H | 2 |
| 10:06–10:08 | 70 | NH | 2 |
| 10:08–10:12 | 63 (10:10 removed) | H | 4 |
| 10:12–10:14 | 61 | H | 2 |
| 10:14–10:16 | 60 | H | 2 |
| 10:16–10:18 | 66 | NH | 2 |
| 10:18–10:20 | 59 | H | 2 |
| 10:20–10:22 | 64 | H | 2 |
| 10:22–10:25 | 68 | NH | 3 |
| 10:25–10:30 | 66 | NH | 5 |

H 16, NH 12, U 2 → flagged under both thresholds.

**SPEC** (start 10:00 with the cuff reading; W 30; higher value per minute, combined before carry-forward):

| From–to | Value | State | Min |
|---|---|---|---|
| 10:00–10:02 | 72 (cuff) | NH | 2 |
| 10:02–10:04 | 64 | H | 2 |
| 10:04–10:06 | 62 | H | 2 |
| 10:06–10:08 | 70 | NH | 2 |
| 10:08–10:09 | 63 | H | 1 |
| 10:09–10:12 | 66 (cuff; 10:10 removed) | NH | 3 |
| 10:12–10:14 | 61 | H | 2 |
| 10:14–10:15 | 60 | H | 1 |
| 10:15–10:16 | 58 (cuff) | H | 1 |
| 10:16–10:18 | 66 | NH | 2 |
| 10:18–10:20 | 59 | H | 2 |
| 10:20–10:22 | 64 | H | 2 |
| 10:22–10:24 | 68 | NH | 2 |
| 10:24–10:25 | 70 (cuff) | NH | 1 |
| 10:25–10:30 | 66 | NH | 5 |

H 13, NH 17, U 0 → not flagged under both thresholds.

## K03 (arterial line; five-minute medians)

Times: 11:00–11:30 for room and anaesthesia. Arterial: 11:00 70; 11:01 62; 11:02 61; 11:03 64; 11:04 66; 11:05 60; 11:10 66; 11:11 67; 11:12 63; 11:13 62; 11:14 61; 11:15 66; 11:16 67; 11:17 65; 11:18 66; 11:19 70; 11:22 62; 11:25 63; 11:26 64; 11:27 62; 11:28 66; 11:29 60 (22 records). Cuff: 11:06 70; 11:12 68; 11:19 58.

**SPEC, full resolution** (start 11:00; W 30):

| From–to | Value | State | Min |
|---|---|---|---|
| 11:00–11:01 | 70 | NH | 1 |
| 11:01–11:04 | 62, 61, 64 | H | 3 |
| 11:04–11:05 | 66 | NH | 1 |
| 11:05–11:06 | 60 | H | 1 |
| 11:06–11:10 | 70 (cuff, carried 4 minutes to the next value) | NH | 4 |
| 11:10–11:13 | 66, 67, 68 (cuff higher than 63) | NH | 3 |
| 11:13–11:15 | 62, 61 | H | 2 |
| 11:15–11:19 | 66, 67, 65, 66 | NH | 4 |
| 11:19–11:22 | 70 (higher than cuff 58), carried 3 minutes | NH | 3 |
| 11:22–11:25 | 62, carried 3 minutes | H | 3 |
| 11:25–11:28 | 63, 64, 62 | H | 3 |
| 11:28–11:29 | 66 | NH | 1 |
| 11:29–11:30 | 60 | H | 1 |

H 13, NH 17, U 0 → not flagged under both thresholds.

**F, five-minute medians** (grid from 11:00):

| Window | Arterial readings | Covered seconds (each reading to the next arterial reading, at most 120 s) | Valid | Median |
|---|---|---|---|---|
| 11:00–11:05 | 70, 62, 61, 64, 66 | 300 | yes | 64 |
| 11:05–11:10 | 60 (11:05) | 120 (11:05–11:07) | no | — |
| 11:10–11:15 | 66, 67, 63, 62, 61 | 300 | yes | 63 |
| 11:15–11:20 | 66, 67, 65, 66, 70 | 300 | yes | 66 |
| 11:20–11:25 | 62 (11:22) | 60 from the 11:19 reading (11:20–11:21) + 120 (11:22–11:24) = 180 | no | — |
| 11:25–11:30 | 63, 64, 62, 66, 60 | 300 | yes | 63 |

| From–to | Value | State | Min |
|---|---|---|---|
| 11:00–11:05 | median 64 | H | 5 |
| 11:05–11:06 | — (arterial 60 in an invalid window is not used) | U | 1 |
| 11:06–11:10 | cuff 70, carried to the next minute with a value (11:10, a median minute) | NH | 4 |
| 11:10–11:12 | median 63 | H | 2 |
| 11:12–11:13 | higher of median 63 and cuff 68 = 68 | NH | 1 |
| 11:13–11:15 | median 63 | H | 2 |
| 11:15–11:20 | median 66 (11:19: higher of 66 and cuff 58) | NH | 5 |
| 11:20–11:25 | — (cuff 58 lies inside a valid median window and affects only 11:19; arterial 62 in an invalid window is not used) | U | 5 |
| 11:25–11:30 | median 63 | H | 5 |

H 14, NH 10, U 6 → indeterminate under both thresholds. Under the defect corrected in U42, the cuff value 58 would have been carried into 11:20–11:24, giving H 18 (flagged).
