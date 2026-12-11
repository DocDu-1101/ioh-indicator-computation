# U68b 计划：作者手算的 3 个新测例，在冻结代码上运行（合成测例；不读任何真实数据）

Claude Code，2026-11-08。在编写任何 U68b 脚本与运行之前提交，tag `u68b-plan-r1`。R26 已完成（tag `ms-draft-v17-pre` = d05cbb8，bundle 已核对），指令第 0 节的顺序成立。

**依据：**`manuscript/v4_input/U68b_作者手算的新测例_给ClaudeCode的指令_20261107.md`（MD5 b59d52dce1287df53ec0991a1f0e6318，与 `U68b_MD5.txt` 相符）。本计划引用该指令，第 0–8 节照它执行，不另作改动；指令与本计划不一致时，以指令为准。

## 1. 输入（2026-11-07、11-08 两次核对 MD5，都与 `U68b_MD5.txt` 相符）

| 文件 | MD5 | 处理 |
|---|---|---|
| `manuscript/v4_input/U68b_cases.zip` | 91e43bd5d4a3f0244de6f65be9360a53 | 解压到 `manuscript/v4_input/U68b_cases/`（3 例，格式同 U68 A 部分的 MOVER 输入）。只看文件名与说明文件，按指令第 4 节由 `R/U68_run_A.R` 复制、只改路径 |
| `manuscript/v4_input/U68b_expected_sealed.zip` | 5e08cc826e82e7f6f7272c4e8c3c58a1 | **封存：**tag `u68b-program-r1` 打好之前不解压、不打开，只核对 MD5 |
| `manuscript/v4_input/U68b_作者手算表_20261107.md` | 3a5ae6e98d15947d1852420a7c2df38f | 作者用的空白表，原样提交，不处理 |

## 2. 顺序与 tag（指令第 2–5 节）

1. **本计划**连同 `deviations.md` 的 U68b 一行在运行之前提交，tag `u68b-plan-r1`。
2. **作者的手算记录** `manuscript/v4_input/U68b_作者手算_完成.md`：作者放进来之后，只核对它存在、只 `git add` 这一个文件、提交，tag `u68b-author-r1`；不改它，不读它的内容。**在这一 tag 之前，不运行任何 U68b 程序。**
3. **运行：**`R/U68b_run_A.R`（由 `R/U68_run_A.R` 复制，只改输入与输出路径；本轮没有 VitalDB 输入，VitalDB 一段跳过）。实现方式同 U68：每例 ENG、SPEC、SPEC_ORD2、SPEC_CF15；动脉线病例另加 F_inv_5_full、F_inv_15_full、F_hi_5_med0。两次独立运行（`derived_local/U68b/run1`、`run2`，各一个新的 R 进程），全部输出逐字节相同；第 1 次的输出复制到 `output_safe/U68b/`，提交，tag `u68b-program-r1`。
4. **此后**才核对并解压封存的期望值到 `manuscript/v4_input/U68b_expected/`。
5. **比较：**用 `R/U68_compare.R` 的暴露部分与同样的容差（W、H、NH、U 0.01 分钟；类别完全相同），写 `output_safe/U68b_comparison.md` 与 `output_safe/U68b_comparison_rows.csv`。作者的手算不由 Claude Code 比较，由 Claude 对照作者、程序与期望值三方。不改代码，不改期望值，不重跑去「对上」。
6. **99_verify** 只追加 V71a–V71c（指令第 6 节）；deviations.md 改过之后，照 U68 待决定第 5 条的裁定，先重跑 `R/U68_figure_data.R`，再跑全部 99_verify。

## 3. 规则（同 U68）

- 只用合成数据；不读、不显示任何逐行真实数据；不用 `EPIC_MRN_PAT_ID.csv`；不设置真实模式口令（`U_REAL_OUTCOME`）。
- 不改冻结代码、已有结果、稿件、补充材料与在线档案。
- 不删文件，不结束进程，不改系统、安全或电源设置；不在网络上安装软件包。
- 内存门控（≥3 GB），最多 2 个 R 进程；逐个 `git add`。
- 停下条件照指令第 8 节。

## 4. 本轮（2026-11-08）做到哪里

只做第 2 节：核对输入、解压测例、提交本计划与偏离记录、打 tag `u68b-plan-r1`。作者的手算记录还没有放进 `manuscript/v4_input/`，第 3 节起等作者手算。

**解压的测例**（`manuscript/v4_input/U68b_cases/`，3 个文件，与压缩包的清单相同；只读了说明文件）：`README_U68b_cases.md`（MD5 756ed37cef51c70061b61df97d8040d6）、`cases.csv`（35ca4c166b4378ac7cbaf7251c090f12）、`readings.csv`（147480fe5264c2fb13ec43046af98930）。说明文件写明：期望值在封存的压缩包中；作者的手算表提交、程序结果打 tag 之前，不打开封存，也不向作者显示任何逐例的程序值。
