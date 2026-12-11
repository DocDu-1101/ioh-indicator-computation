# U68b test inputs (synthetic only; no patient data)

Written by Claude (project supervisor) on 7 November 2026 for the first author's own hand calculation. Three exposure cases in the format of U68 Part A (MOVER):

- `cases.csv`: case_id, in_room, out_room, anes_start, anes_end, tests. Clock times `YYYY-MM-DD HH:MM:SS`.
- `readings.csv`: case_id, time, source (`ART` or `NIBP`), map, sbp, dbp. All values are directly recorded MAP; sbp and dbp are empty.

Expected values are in a separate sealed archive (`U68b_expected_sealed.zip`). Do not open it, and do not show any per-case program value to the author, until the author's completed worksheet has been committed and the program results have been tagged (see the U68b instruction).
