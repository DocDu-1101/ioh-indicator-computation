运行：—（Claude Code 收尾，不是 R/F19_spline_ci.R 的运行）

# F19 B 部分：两次运行的比较（R/F19_finalize_B.R，2026-12-08 12:45:18）

两次运行由作者在 Git Bash 中经 R/F19_run_real.sh 启动（derived_local/F19/run1、run2）。比较 SHA-256：三个文本文件的第一行只写运行标记，比较第 2 行起；CSV 比较整个文件。

- derived_local/F19 中的项目：rand_errors.txt、run1、run2
- run1 中的文件：F19_B_guard.txt、F19_B_results.csv、F19_B_results_exact.md、F19_B_results_masked.md、log_try1.txt、log_try2.txt、log_try3.txt
- run2 中的文件：F19_B_guard.txt、F19_B_results.csv、F19_B_results_exact.md、F19_B_results_masked.md、log_try1.txt

| 文件 | run1（第 2 行起或整个文件） | run2 | 第一行 run1 / run2 | 结果 |
|---|---|---|---|---|
| `F19_B_guard.txt` | `f592c980c2432718…` | `f592c980c2432718…` | 运行：run1 / 运行：run2 | 第 2 行起相同（第一行为运行标记） |
| `F19_B_results_exact.md` | `2c884382a1653925…` | `2c884382a1653925…` | 运行：run1 / 运行：run2 | 第 2 行起相同（第一行为运行标记） |
| `F19_B_results_masked.md` | `20cd7c1d6d7f5755…` | `20cd7c1d6d7f5755…` | 运行：run1 / 运行：run2 | 第 2 行起相同（第一行为运行标记） |
| `F19_B_results.csv` | `604332ceba2c30f2…` | `604332ceba2c30f2…` | （无运行标记） | 逐字节相同 |

- 重现守卫：run1 全部通过，run2 全部通过
- 结论：两次运行的输出相同（第一行运行标记除外），守卫都通过

## 日志（derived_local/F19/run<k>/log_try<a>.txt；只报元数据与几句固定的程序信息，不录内容）

| 运行 | 文件 | 建立时间（Windows） | 最后修改时间 | 字节 | 含「F19 B run<k> done」 | 含门控拦截信息 | 含守卫不符 | 含等内存记录 |
|---|---|---|---|---|---|---|---|---|
| run1 | log_try1.txt | 2026-12-08 10:57:16 | 2026-12-08 11:28:26 | 157 | 是 | 否 | 否 | 否 |
| run1 | log_try2.txt | 2026-12-08 10:57:20 | 2026-12-08 10:57:24 | 247 | 否 | 是 | 否 | 否 |
| run1 | log_try3.txt | 2026-12-08 10:57:24 | 2026-12-08 10:57:27 | 247 | 否 | 是 | 否 | 否 |
| run2 | log_try1.txt | 2026-12-08 11:28:26 | 2026-12-08 11:48:55 | 157 | 是 | 否 | 否 | 否 |

| 运行 | 输出文件 | 最后修改时间 |
|---|---|---|
| run1 | F19_B_guard.txt | 2026-12-08 11:28:26 |
| run1 | F19_B_results_exact.md | 2026-12-08 11:28:26 |
| run1 | F19_B_results_masked.md | 2026-12-08 11:28:26 |
| run1 | F19_B_results.csv | 2026-12-08 11:28:26 |
| run2 | F19_B_guard.txt | 2026-12-08 11:48:55 |
| run2 | F19_B_results_exact.md | 2026-12-08 11:48:55 |
| run2 | F19_B_results_masked.md | 2026-12-08 11:48:55 |
| run2 | F19_B_results.csv | 2026-12-08 11:48:55 |

## derived_local/F19/rand_errors.txt（照 R/F19_run_real.sh 写入的格式拆开）

- 行数：3；符合格式：3；不符合格式：0（不录内容）

| 时间 | 运行 | 尝试 | 返回码 |
|---|---|---|---|
| 2026-12-08 10:57:20 | run1 | 1 | 1 |
| 2026-12-08 10:57:24 | run1 | 2 | 1 |
| 2026-12-08 10:57:27 | run1 | 3 | 1 |

## 正式文件与副本（逐字节复制，读回相同）

| 文件 | SHA-256 |
|---|---|
| `output_safe/F19/F19_B_results.md` | `98b8abaa926fad96177178c48024d595a32de0e1b862acc347977269b7aa94c8` |
| `manuscript/_supp_parts/F19_B_results_exact.md` | `b080b7971f547e56e121a5f55fc3a3ae0931c9c6b43cbd26180d6e9c4a71e6e7` |
| `output_safe/F19/B_run1/F19_B_guard.txt` | `4b9373819107510cbc4795772063a4e24bbe8b42be76ca663f3eea01aa8e9ccc` |
| `output_safe/F19/B_run1/F19_B_results_masked.md` | `98b8abaa926fad96177178c48024d595a32de0e1b862acc347977269b7aa94c8` |
| `manuscript/_supp_parts/F19_runs/B_run1/F19_B_results_exact.md` | `b080b7971f547e56e121a5f55fc3a3ae0931c9c6b43cbd26180d6e9c4a71e6e7` |
| `output_safe/F19/B_run2/F19_B_guard.txt` | `6a56b34a2506980623b0287ee0dbe30bf63e96f7ed3a2b9ee3b03521c42544dd` |
| `output_safe/F19/B_run2/F19_B_results_masked.md` | `10663db82947ff37dfe00d2fdb9f86fa9880ab0ebc0b16373c3443a81908f712` |
| `manuscript/_supp_parts/F19_runs/B_run2/F19_B_results_exact.md` | `1b4ec576f7ff258555767b31b812493fe88e69e2e9c4b5992119e47fb5b55d11` |

