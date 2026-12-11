# Synthetic blood-pressure example

A minimal, runnable example that needs no patient data. Every reading is made up by `U38c_run_example.R`; there are no real readings, identifiers or times.

```bash
Rscript examples/synthetic_bp/U38c_run_example.R
```

Run it from the repository root with R and the data.table package. The script:

1. builds six synthetic cases (readings in minutes from an arbitrary origin);
2. runs the research exposure engine (`R_exposure_engine.R`, 15-minute carry-forward);
3. runs the approximation of the published specification (`R/U28_lib_m.R`: higher of two sources in each minute, combined before a 5-minute carry-forward), at full resolution, with five-minute medians, with the sources carried forward separately, and with a 15-minute carry-forward;
4. counts H (minutes with MAP below 65 mmHg) and U (minutes of the window not covered by any value), and classifies each case at the >15-minute limit as flagged regardless (H > 15), not flagged regardless (H + U <= 15) or indeterminate;
5. compares every H, U and class with the value worked out by hand, writes `out/example_results.md` and stops with an error if any check fails.

| Case | What it shows |
|---|---|
| `short_episode` | A 2-minute dip below 65 mmHg in a per-minute arterial series is removed by five-minute medians |
| `source_order` | Combining the two sources before carry-forward gives a different H from carrying each source forward first |
| `flagged`, `indeterminate`, `not_flagged` | The three classes at the >15-minute limit |
| `carry_limit` | Readings every 10 minutes: indeterminate with a 5-minute carry-forward, flagged with a 15-minute carry-forward |

The same rules are tested in more detail by the unit tests in `tests/` (`test_exposure_engine.R`, `test_U28_m.R`), which require the project configuration.
