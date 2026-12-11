# STROBE flow counts (exact)

Upstream steps (from 02_feasibility.R):

| Step | Surgeries | Patients | Excluded surgeries | Excluded patients |
| --- | --- | --- | --- | --- |
| All surgical records in MOVER (Epic) | 64,354 | 39,683 |     NA |     NA |
| Major gastrointestinal resections (procedure-name rules) |  1,499 |  1,420 | 62,855 | 38,263 |
| With a gastrointestinal cancer diagnosis (candidate surgeries) |    823 |    780 |    676 |    640 |

From candidate surgeries to the analysis cohort:

| Step | Surgeries | Patients | Excluded surgeries | Excluded patients |
| --- | --- | --- | --- | --- |
| Candidate surgeries (major GI resection + GI cancer diagnosis) | 823 | 780 | NA | NA |
| Age >= 18 years | 823 | 780 |  0 |  0 |
| Adequate intraoperative BP data (>=10 readings and >=50% coverage) | 758 | 735 | 65 | 45 |
| No dialysis / end-stage renal disease diagnosis | 753 | 730 |  5 |  5 |
| Earliest eligible surgery per patient (analysis cohort) | 730 | 730 | 23 |  0 |

| Item | N |
| --- | --- |
| Primary outcome events (prolonged postoperative LOS or in-hospital death) | 183 / 730 |
|   of which in-hospital deaths | <11 |
| Non-home discharge (denominator: survivors) | 64 / 720–729 |
| AKI-evaluable subset | 120 |
|   AKI events | 17 |
