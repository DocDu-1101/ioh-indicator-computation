# U42 计划：更正五分钟中位数一侧的沿用错误（U41 验收发现）

2026-10-28，Claude Code 按指令 `manuscript/v4_input/U42_更正五分钟中位数一侧的沿用错误_给ClaudeCode的指令.md`（MD5 99e282bde13ba5c350f22883802eea03）写。依据：`U41_验收报告_揭盲后_20261028.md`（MD5 7919b951…）。本计划在改任何代码、运行任何 U42 代码之前提交。**下面的第 2–6 步直接引用指令的第 2–6 步**；这里只补充实施上的具体做法。指令中的停止条件不变：第 2.2 步在冻结版本上的演示结果与指令表不同就停；第 3 步、第 5 步的回归检查中，中位数一侧以外的任何结果改变了就停。停下时写进 `manuscript/v4_input/U42_待决定.md`，不改规则，不调整更正去凑结果。

## 通则（指令第 1 节）

- 一次只运行一个 R 进程。不读取、不打印逐行数据；`EPIC_MRN_PAT_ID.csv` 不碰；output_safe 中计数 1–10 显示为 <11；精确数版放 `manuscript/_supp_parts/`。
- 不动任何已有 tag；主项目工作区不 checkout 任何 tag；不覆盖任何原输出。
- 重跑的登记脚本与事后脚本、以及会写入原输出文件名的测试，一律在干净克隆中运行（U38b / U39 的框架：`C:/mover/repro_20261027/<名>`，输入用 `R/U38b_link_inputs.ps1` 或 `R/U39_link_inputs2.ps1` 只读链接，输出目录不链接）；结果复制到主项目 `output_safe/U42/`，原文件名加 `_d3fix` 后缀。
- 真实结局的口令只在启动命令的进程中设置，不写进任何文件。

## 第 2 步：先在冻结版本上演示，再更正

- **2.1** 新建 `tests/test_U42_d3fix.R`（不改 `tests/test_U28_m.R`）。辅助函数 `R()`、`WIN()`、`run1()`、`eq()`、`rec()` 从 `tests/test_U28_m.R` 第 9–16 行原样照抄。测例 M22–M26 的输入与断言按指令表（时间窗 0–10 分钟，`res = 0`，沿用上限 5 分钟，M25 为 15 分钟）：有创读数在 0、1、2、3、4 分钟（M26 为 0–9 分钟），袖带读数在 4 分钟。每个测例输出 PASS／FAIL 与实际的 H、U。被测的 `R/U28_lib_m.R` 由环境变量 `U42_LIB` 指定（默认为 HEAD 的 `R/U28_lib_m.R`），结果写到 `output_safe/U9_tables/U42_d3fix_tests_<标签>.txt`（新文件，不含生成时间）。
- **2.2** `git show v3-prereal-freeze-r2:R/U28_lib_m.R` 导出到临时文件夹，`U42_LIB` 指向它运行测试（标签 `frozen`）。应当 M22、M25 不通过，且实际值等于指令表「冻结代码应得」（M22：H 4、U 1；M25：H 5、U 0），M23、M24、M26 通过。与此不符就停下。
- **2.3** 只改 HEAD 中 `R/U28_lib_m.R` 的 `m_segments_d3` 一处：对每个袖带值（`cu` 的一行，这一分钟 `[r0, r1)`、取值 `c`），若存在一个有效中位数区间 `[t0, t1)` 满足 `t0 ≤ r0` 且 `t1 ≥ r1`（这一分钟全部被同一个有效中位数窗口覆盖）并且中位数 `m > c`（严格大于），则沿用终点 `e = r1`（不沿用）；否则 `e` 照冻结写法计算。`m ≤ c`（含相等）照旧沿用；中位数不沿用；`rec`、`med`、`car`、`slot` 与其他函数都不改；只被部分覆盖的分钟按冻结行为处理（第 4 步计数）。同步改写文件开头的注释（c），写明这次更正、日期与依据（方案 §5 第 4–6 步；U28 第 4 条）。
- **2.4** 更正版本运行 `tests/test_U42_d3fix.R`（标签 `fixed`），M22–M26 全部通过。commit 后，在 HEAD 的干净克隆中运行 `tests/test_U28_m.R` 与 `tests/test_U28_pipeline.R`（两者都写原输出文件名，所以不在主项目中运行），它们的输出与主项目中冻结时的 `output_safe/U9_tables/U28_m_tests.txt`、`U28_pipeline_tests.txt` 比较：除生成时间一行外逐字相同。全部通过后打 tag `u42-d3fix-code-r1`。
- 注：`R/U28_lib_m.R` 是附录 E 列出的冻结文件之一，`99_verify.R` 的 V28d 会因这次更正而不通过；按 CLAUDE.md 第七节第 4 条，`99_verify.R` 只增加检查项，不改 V28d。是否以及怎样增加检查（例如核对冻结版本仍在 tag 中、更正只限 `m_segments_d3`），写进待决定，由 Claude 决定。

## 第 3 步：用更正后的函数重跑 U41 A 的合成测例

- `R/U42_acceptance_rerun.R` = `R/U41_acceptance_run.R` 的副本，只改一处：冻结文件表中 `R/U28_lib_m.R` 一行改为更正后的 HEAD 文件（tag `u42-d3fix-code-r1`，核对其 MD5），即 source HEAD 中更正后的 `R/U28_lib_m.R`；其他冻结文件照旧。
- 两个独立 R 进程各跑一遍（`output_safe/U42/runs/A_run1`、`A_run2`），逐字节相同后复制为 `output_safe/U42_program_results_d3fix.csv`、`output_safe/U42_program_traces_d3fix.csv`。
- 检查条件按指令第 3 步第 3 条（只有 T10 SPEC_med_s3 一行可以改变，应为 H 5、NH 18、U 7，两种分类不变；时间段只在 08:13–08:18 改变，应为 U；其余 131 行与它们的时间段逐字相同）。不符就停下。说明写 `output_safe/U42_acceptance_rerun.md`。

## 第 4 步：影响范围

- **4.1 清点**：在全部 R 脚本中查找调用 `m_run` 且 `res` 不是 `"full"`、或调用 `m_segments` 且 `IV` 不为空的地方（直接与间接），列出生成的输出文件与 v8c 中由它们得出的数字、图表（至少指令列出的各项），并确认 D3 的 `slot`（最低 MAP）是否进入任何报告结果、发现队列「5.9」用的是不是这个函数。写 `output_safe/U42_scope.md`。第 5 步的重跑清单以此为准，在第 5 步运行之前提交。
- **4.2 计数**（只用暴露数据，不读结局，不设口令）：`R/U42_impact.R`。人群与组合按指令第 4.2 节；人群的病例与读数按各自登记或事后脚本的原写法读取（确认队列、发现队列、VitalDB v1.1：`R/U28_data.R` 与 `R/U28_m.R`；MOVER 全库与 VitalDB 病例池：U35 的写法）。每个人群 × 组合，用冻结的 `m_segments_d3`（从 tag 导出、在单独的环境中 source）与更正后的版本各算一遍，逐台比较：有改变的病例数与改变的分钟总数（H→U、NH→U 分开）；两种分类的冻结 × 更正交叉表；敏感性计数 (a) 赢得最后一分钟的袖带值也不沿用（只用于计数的函数放 `R/U42_lib.R`，不改 `R/U28_lib_m.R`），(b) 袖带值与中位数相等并因此沿用的病例数与分钟数，(c) 这一分钟只被中位数窗口部分覆盖的次数。输出 `output_safe/U42_impact_counts.md`（<11 隐藏）与 `manuscript/_supp_parts/U42_impact_counts_exact.md`。

## 第 5 步：重跑受影响的输出

- 在 tag `u42-d3fix-code-r1` 的干净克隆中，按 4.1 的清单重跑（含登记的模块 M 与模块 L，用真实结局；以及受影响的各项事后分析）；U41 B 用更正后的 U35 逐台结果重跑，种子与方法同 `protocol/U41_plan.md`，点估计必须与更正后的 U35 逐位相同。
- 回归检查按指令第 5 步第 3 条：每个重跑脚本的全部输出与原运行逐个比较，只有中位数一侧的结果可以改变；引擎、全分辨率规格组合、先各自沿用、CH1–CH3b、次要分析 5、Q2 主要对比、U35 第 1–4、6 种实现方式有任何改变就停下；全部 132 行合成测例只允许第 3 步那一行改变。
- 每个重跑项目两个独立 R 进程各跑一遍，逐字节相同；不同时照实报告原因（与 U39 相同）。
- 新旧对照：`output_safe/U42_old_vs_new.md` 与 `manuscript/_supp_parts/U42_old_vs_new_exact.md`（按指令第 5 步第 5 条）。

## 第 6 步：记录与收尾

按指令第 6 步：deviations.md 记一笔；commit，打 tag `u42-d3fix-r1`；bundle 三个仓库到 `C:\mover\backup\`（`git bundle verify`，另存 MD5）；写 `manuscript/v4_input/U42_summary.md`（含 `m_segments_d3` 现有写法的引入提交：33b6c27，2026-10-22 15:52:10 +0800，「U28 冻结（v3-prereal-freeze）：按作者更正恢复 D3 的沿用规则……」）与 `U42_待决定.md`。不改稿件。克隆留在 `C:\mover\repro_20261027\`，以后只用 `R/U38b_link_inputs.ps1 -Remove` 拆除。

## 补记（2026-10-30 23:30，夜间续跑；在第 5 步运行之前提交）

依据夜间指令 `manuscript/v4_input/夜间连续任务_U42续跑与U43_给ClaudeCode的指令_20261030.md`（MD5 b3a5192d…）第 1 节：作者不在，今晚不使用真实结局的口令，跳过用结局的重跑，其余照做。

- **今晚不跑（等口令，明早补跑）：** J1 中的 C1（CH1–CH3b）与模块 L（L_C、L_R0、L_VDB）；J3（U29c）；J4（U29d）。
- **模块 M：** 登记驱动 `R/U28_m.R`、`R/U28_m6.R` 一开始调用 `u28_mode()`，真实模式要求口令；模块 M 只用暴露数据。今晚用 `R/U42_m_nomode.R`、`R/U42_m6_nomode.R`（由这两个驱动复制，只去掉 `u28_mode()` 一行与 `M_<人群>.md` 中的模式标注；先例为 `R/U30_aggregation.R`、`R/U35_run.R`），在 tag `u42-d3fix-code-r1` 的干净克隆中运行两次（任务 J1m），输出 `derived_local/U29_real/run1`、`run2`（克隆内）。下游任务（J2、J5、J7–J10）读 J1m 的模块 M 结果。明早补跑真实模式的 J1 时，模块 M 的输出应与 J1m 逐字节相同（只差 `M_<人群>.md` 的第一行），作为核对。
- **J2（U29b）：** 只用暴露数据，不调用 `u28_mode()`，今晚运行，不设口令。
- 其余各项（J5–J10、J12）照原计划。回归检查（`R/U42_regress.R`）对 J1m 不检查今晚没有运行的 C1 与模块 L 文件，`M_<人群>.md` 只允许第一行不同。
