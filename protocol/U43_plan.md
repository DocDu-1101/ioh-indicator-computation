# U43 计划：遮挡实验前的数据可行性盘点（只用暴露数据）

2026-10-30，Claude Code 按指令 `manuscript/v4_input/U43_数据可行性盘点_给ClaudeCode的指令.md`（MD5 2e4407de55e436bee4d2ac24d7eb9c82）与夜间指令（MD5 b3a5192d…）第 2 节写。本计划在运行任何 U43 代码之前提交。**第 1–3 节直接引用 U43 指令的第 1–3 节**；这里补充实施上的写法。不做任何遮挡，不计算任何遮挡后的结果、覆盖率或分类转移；不读结局，不用口令；不写 U44 的代码。

## 0. 代码来源（与 U42 隔开）

- 用到的函数（`m_points`、`m_segments` 的全分辨率部分、`m_count`、`m_windows`、`m_win`、`m_readings_mover`、`m_readings_vitaldb`、`m_tm_mover`、`m_tm_vitaldb`，模块 A 的 `readings_to_iv`、`sample_snapshots`，`prep_bp_rows`，以及 `R/U28_data.R` 的读入函数）都不受 U42 更正的影响（U42 只改了 `m_segments_d3`）。
- 一律用 `git show v3-prereal-freeze-r2:<路径>` 导出冻结版本到临时文件夹后 source：`config.R`、`U_moduleA_engine.R`、`U_vitaldb_prep.R`、`R_exposure_engine.R`、`U_retry.R`、`U9_tools.R`、`U9b_lib.R`、`U10_outcome_guard.R`、`U10_T5_lib.R`、`U11_gamma.R`、`U12_lib.R`、`R/U28_lib_m.R`、`R/U28_data.R`。不 source 工作区中的这些文件（工作区的 `R/U28_lib_m.R` 已含 U42 的更正）。
- 新代码只放在 `R/U43_feasibility.R`。

## 1. 参考病例（U43 指令第 1 节）

- 人群：三个队列的动脉线病例（确认队列 534、发现队列 320、VitalDB 745），读法同 `R/U28_m.R`；动脉线条件同 `R/U28_m.R`。
- 点：`m_points(rd, m_win(W, "spec"), fl)$p` 中 `src == "art"` 的点（MOVER `fl = TRUE`、VitalDB `fl = FALSE`，同模块 M 规格一侧）。
- **监测期** = 规格时间窗内第一个到最后一个有效动脉点。
- **间隔** = 监测期内相邻动脉点的时间差（分钟）。
- **R1**：`readings_to_iv(动脉点, 监测期, carry = 120)`（模块 A，冻结版本）。「完全覆盖」= R1 的区间在监测期内没有空档；「空档合计 ≤1 分钟」只作参考。Href = R1 下取值 <65 的分钟数（区间长度之和）。
- 患者重复：VitalDB 按 `subjectid`（`clinical_data.csv`）；确认队列、发现队列按 MRN（只在内存中计数）。

## 2. 缺失模式来源（U43 指令第 2 节）

- 人群：U35 的分析人群（49,956 台，取自 `derived_local/U35/run1` 的逐台结果与排除标记，同 `R/U42_impact.R`）中的非动脉线病例，并且患者不属于任何研究队列（确认队列与发现队列的 MRN；只在内存中比对）。U35 的人群已满足规格时间窗有定义、≥10 个读数且覆盖 ≥50%（U9b 的合格定义）。
- 读数：按 `R/U35_run.R` 的读法（`U9b_flow` 的分块）读入，`m_readings_mover` → `m_windows` → `m_points(…, TRUE)` 中 `src == "cuff"` 的点（规格一侧，每分钟一个值）。读数的流程表项目与「同一时刻多条记录」由 `prep_bp_rows` 的输出（规格时间窗内、20–200 mmHg）计数：同一精确时刻与同一整分钟分别报告。
- 间隔 = 规格时间窗内相邻袖带点的时间差；手术阶段按间隔的起点归入时间窗的前 15 分钟、中间、后 15 分钟；缺口位置按 >5 分钟间隔的起点在时间窗中的相对位置归入前 10%、中间 80%、后 10%。
- 测量间隔与血压：按每个点的取值分为 <55、55–64、≥65，报告它到下一个点的间隔；最后一个点之后没有下一个点的，作为末端删失报告（个数、各类别中的比例、到时间窗末端的时长分布），不删除。
- 报告中照指令的措辞写明：这是**数据库中的记录间隔**，不一定等于真实的测量间隔。
- VitalDB：U35 VitalDB 分析人群中的非动脉线病例（引擎来源为袖带），只报告袖带点的中位间隔与「连续两个读数数值相同」的比例。

## 3. 数据与代码状态（U43 指令第 3 节）

- VitalDB 与 MOVER：只报目录名、文件类型、文件数、大小与列名（CSV 只读表头一行，parquet 只读 schema），不打开任何数据内容。
- 代码确认：列出各函数的签名与所在文件；比较冻结版本与 HEAD 的函数定义（deparse 后是否相同）。
- 已有输出：只列文件名、对象结构与列名，不计算任何新数值。
- 计时：开发集为 U35 MOVER 分析人群中研究队列以外患者的动脉线病例，取按 LOG_ID 排序的前 100 例；对每例跑一次 5 分钟上限的规格计算（只用动脉点，时间窗为监测期：`m_segments(…, NULL, …, "spec", 5)` → `m_count`），记录用时，并按 U44 草案（MD5 e9d77c09…）各场景的运算次数外推（外推的假设逐条写明）。用时随机器状态变化，写在单独的文件中，不参与两次运行的逐字节比较。

## 4. 输出

- `output_safe/U43_feasibility.md`（计数 1–10 显示为 <11）；`manuscript/_supp_parts/U43_feasibility_exact.md`（精确数）；计时 `output_safe/U43_timing_run<k>.md`。
- 两个独立 R 进程各跑一遍，`U43_feasibility.md` 与精确数版逐字节相同。
- `manuscript/v4_input/U43_summary.md`、`U43_待决定.md`；commit，打 tag `u43-r1`。
