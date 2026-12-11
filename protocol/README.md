# Protocol documents for the supplementary (U-series) analyses

The main analysis (R0, git tag `v2-post-review-r1`) was **not** pre-registered. The documents below concern only the supplementary analyses added afterwards (Modules A–D), and they were written after the R0 results were known.

## Versions

| Document | Git commit | Status |
| --- | --- | --- |
| `U4_supplementary_protocol_v1.md` and `.pdf` | e147609 (plan), b1613c3 (PDF) | Superseded by v1.1; kept unchanged |
| `U4_supplementary_protocol_v1.1.md` | e6e62d4 | Registered version (Markdown source) |
| `U4_supplementary_protocol_v1.1.pdf` | c7216b6 | **Registered on OSF** |
| `U4_v1.1_implementation_notes.md` and `.pdf` | 735a500 | **Registered on OSF**; written before any U-module association was computed |

## OSF registration

| Item | Value |
| --- | --- |
| Link | https://osf.io/4dp58 |
| Type | Open-Ended Registration |
| Status | Embargo |
| Date | 11 October 2026 (about 15:10 Taipei time) |
| Associated project | https://osf.io/vy8a6 (not cited in the paper) |

**Registered files and their MD5 checksums:**
- `U4_supplementary_protocol_v1.1.pdf`: `fc46aef708d7569dface0b0a7b4954ef`
- `U4_v1.1_implementation_notes.pdf`: `d17b453e5a28118e41ec9f698993aa24`

## Code freeze for the real-outcome analyses

**Freeze point:** commit 8c3a057, committed 2026-10-11 13:55:45 +0800, before registration.

The code used for the real-outcome analyses is frozen at this commit. It implements the registered implementation notes (735a500). Before this point, all association code had been run only on data with outcomes randomly permuted across patients, with numerical output masked.

**Changes from 735a500 to 8c3a057:** three files.

| File | Lines changed |
| --- | --- |
| `U6_moduleA_assoc.R` | 2 |
| `U6_moduleB_vitaldb.R` | +41 / −15 |
| `deviations.md` | 1 |

Each change corresponds to an item of the implementation notes:

| Item | What the change does |
| --- | --- |
| A1 / A2 | Reports constructed and complete-case sample sizes |
| Decision 3 | Flags covariates with more than 5% missing data instead of stopping |
| Decision 4a | Fits the common minimal model without ASA in both cohorts |
| Decision 4b | Adds the specification-curve family that excludes unbalanced IPW specifications |

No U-prefixed script, `U_*.R`, `tests/` or `protocol/` file changed between 8c3a057 and the freeze tag.

**Git tag:** `u-prereal-freeze`. It points to the commit that records this registration information; the code freeze point is 8c3a057.

**Checks before the real-outcome run:**

| Check | Result |
| --- | --- |
| Outcome-guard unit tests | 9 / 9 |
| Module A engine unit tests | 39 / 39 |
| `99_verify.R`, including the R0 output MD5 manifest | 42 / 42 |

## Code freeze r2 (replaces 8c3a057 as the code for the real-outcome analyses)

**Why:** the first real-outcome attempt of Module A stopped with a transient R runtime error inside `predict()` → `model.matrix.default` → `vapply`. It stopped before any result was written or displayed. A diagnostic run on permuted outcomes reproduced the same class of error ("cannot change value of locked binding for 'FUN'") at a different point. The error-handling change below was made after OSF registration but **before any real U-module result had been seen**, and is recorded in `deviations.md`.

**New freeze point:** commit 5fcf9e0, git tag `u-prereal-freeze-r2`.

**Changes in 5fcf9e0.** None of them changes any estimand, model, covariate, population, knot, seed, number of resamples or failure rule.

| Change | Purpose |
| --- | --- |
| `U_retry.R` (new) | `retry_call()` tries the same input at most 3 times, restores `.Random.seed` after every attempt, and counts retries. It wraps the repeated `glm`, `glm.fit`, `lrm`, `predict`, `anova` and `contrast` calls in Modules A–D. |
| Failures after 3 attempts | Handled by the existing rules: a failed bootstrap resample in Module A (B5), a non-estimable specification in the VitalDB specification curve, and a stop in all other fits, including the MOVER 384-specification subset, as in R9. |
| Local saving of numeric results | Point estimates, bootstrap and null statistics, and retry counts are saved to `derived_local/U6_internal/` (not in git). This is needed to compare hashes between runs and to recheck point estimates. |
| Environment variable `U6_RUN_TAG` | Changes only output file names, so that recheck runs do not overwrite the main outputs. |
| Reporting additions | Module B: the spline non-linearity P, from the same `anova()` table as the overall P. Module C: event counts. Both are required by the results report. |
| `tests/test_U_retry.R` (new) | 13 tests: two failures then success, three failures, `.Random.seed` unchanged, identical `glm`/`predict`/`glm.fit` results. `99_verify.R` V13d now includes these tests. |

**`git diff --stat 8c3a057 5fcf9e0`.** `UPGRADE_RULES.md`, `protocol/README.md` and one line of `deviations.md` come from the registration-record commit 7d661b2, which contains documents only.

```
 99_verify.R                |  4 +--
 U6_moduleA_assoc.R         | 44 ++++++++++++++++++++-------------
 U6_moduleB_mover_spec384.R |  9 ++++---
 U6_moduleB_vitaldb.R       | 27 ++++++++++++++------
 U6_moduleC.R               | 17 ++++++++-----
 U6_moduleD_evalue.R        | 15 ++++++++----
 UPGRADE_RULES.md           | 11 +++++++++
 U_outcome_guard.R          |  4 ++-
 U_retry.R                  | 58 +++++++++++++++++++++++++++++++++++++++++++
 deviations.md              |  2 ++
 protocol/README.md         | 61 ++++++++++++++++++++++++++++++++++++++++++++++
 tests/test_U_retry.R       | 57 +++++++++++++++++++++++++++++++++++++++++++
 12 files changed, 267 insertions(+), 42 deletions(-)
```
