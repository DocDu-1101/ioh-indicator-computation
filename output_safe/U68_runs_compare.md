# U68：A、B、C 两次独立运行的比较（R/U68_finalize.R 自动生成）

run1：`derived_local/U68/run1`；run2：`derived_local/U68/run2`（每个部分每次一个新的 R 进程）

结论：两次运行的全部输出文件逐字节相同

- 文件：run1 9 个，run2 9 个；文件名相同且为预期的 9 个：是
- 运行日志中有「输入路径检查通过」与「U_REAL_OUTCOME 为空」两行：U68_run_A_log.md 是；U68_run_B_log.md 是；U68_run_C_log.md 是

| 部分 | 文件 | 字节 | run1 MD5 | run2 MD5 | 相同 |
|---|---|---|---|---|---|
| B | U68_program_covariates.csv |  1,148 | bd3abb0fc7fd6a60265518dfd152fabd | bd3abb0fc7fd6a60265518dfd152fabd | 是 |
| A | U68_program_eligibility.csv |    830 | a88f890925ee3f672a8503ee45e67946 | a88f890925ee3f672a8503ee45e67946 | 是 |
| A | U68_program_exposure.csv |  8,399 | 645d3fe54f9dddd4a84b8869164991f0 | 645d3fe54f9dddd4a84b8869164991f0 | 是 |
| B | U68_program_outcomes.csv |    603 | 8c3a53d6c7bca3a4ba6b3482594e5492 | 8c3a53d6c7bca3a4ba6b3482594e5492 | 是 |
| C | U68_program_stats.json | 19,934 | a698943295e758c8c38e1001f458c1e3 | a698943295e758c8c38e1001f458c1e3 | 是 |
| A | U68_program_traces.csv | 12,881 | 7ef13e75e12a5f043b5eebca1599ab97 | 7ef13e75e12a5f043b5eebca1599ab97 | 是 |
| A | U68_run_A_log.md |  9,985 | da5a033a08e027df94ff997a49b3b53f | da5a033a08e027df94ff997a49b3b53f | 是 |
| B | U68_run_B_log.md |  8,987 | b690d0f8bb2b89000e25cc5ddc87b0c9 | b690d0f8bb2b89000e25cc5ddc87b0c9 | 是 |
| C | U68_run_C_log.md |  7,999 | 8c658f79df6b016202494f8c65a56a69 | 8c658f79df6b016202494f8c65a56a69 | 是 |
