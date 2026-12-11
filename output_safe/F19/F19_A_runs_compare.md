# F19 A 部分：两次独立运行的比较（Claude Code，2026-12-08 01:57:34）

两次运行：A_run1（2026-12-08 01:07–01:22，R0、C、VDB 各一个 R 进程，汇总一个），A_run2（01:33–01:56，第 1 次全部读完之后才开始）。比较 SHA-256；两份结果 md 的第一行只写运行标记，比较第 2 行起。

| 文件 | A_run1 | A_run2 | 结果 |
|---|---|---|---|
| `manuscript/_supp_parts/F19_runs/<运行>/.done_C` | `12e5cb1d6521d6a9…` | `12e5cb1d6521d6a9…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/.done_R0` | `12e5cb1d6521d6a9…` | `12e5cb1d6521d6a9…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/.done_VDB` | `12e5cb1d6521d6a9…` | `12e5cb1d6521d6a9…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A0_C.csv` | `3631124d279b0484…` | `3631124d279b0484…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A0_R0.csv` | `d1ab1f00d5f5fdf2…` | `d1ab1f00d5f5fdf2…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A0_VDB.csv` | `392cd9116f3af4c1…` | `392cd9116f3af4c1…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A1_C.csv` | `effaca747f714b4b…` | `effaca747f714b4b…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A1_R0.csv` | `78d6c95772a1f40d…` | `78d6c95772a1f40d…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A1_VDB.csv` | `a5da900a6c6582e9…` | `a5da900a6c6582e9…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A2_C.csv` | `785d70fcee6119aa…` | `785d70fcee6119aa…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A2_R0.csv` | `1974e883bf6b1bd2…` | `1974e883bf6b1bd2…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A2_VDB.csv` | `530ef40af54af214…` | `530ef40af54af214…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A3_C.csv` | `3063fc9f92bc9fdb…` | `3063fc9f92bc9fdb…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A3_R0.csv` | `6fc45fbe7eeeb9f2…` | `6fc45fbe7eeeb9f2…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A3_VDB.csv` | `284f1f5afd966fd1…` | `284f1f5afd966fd1…` | 逐字节相同 |
| `manuscript/_supp_parts/F19_runs/<运行>/F19_A_results_exact.md` | `648059f3ed762440…` | `648059f3ed762440…` | 第 2 行起相同（第一行为运行标记） |
| `output_safe/F19/<运行>/F19_A_results.md` | `5da460576f274b28…` | `5da460576f274b28…` | 第 2 行起相同（第一行为运行标记） |

正式文件：`output_safe/F19/F19_A_results.md` 与 `manuscript/_supp_parts/F19_A_results_exact.md` 是 A_run1 的副本。
