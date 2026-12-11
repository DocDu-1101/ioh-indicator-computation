# U23 实施说明（2026-10-20；第 1 节只读核对之后、写任何分析代码之前；与计划一起打 tag `u23-plan-r1`）

依据：`protocol/U23_posthoc_clinical_plan.md`（计划原文）、`output_safe/U23_input_check.md`（第 1 节只读核对，不读结局字段）。作者确认：用药表重新扫描以加入 DISPLAY_NAME；按指令全部执行。

## 数据与运行

1. **读取真实结局**：沿用 v2.0 的口令机制。脚本 `R/U23_posthoc_clinical.R` 的模式变量为 `U23_MODE`：
   - `permuted`（默认）：结局在患者间整体随机置换，数值输出打码；
   - `real`：同时设置 `U_REAL_OUTCOME=YES_AFTER_OSF_V2` 才放行，否则报错「已拦截」。
   口令只在运行命令的进程环境中设置。
2. **运行方式**：
   - 每次运行通过 `R/U23_plan.ps1` 调用分段运行器 `U13_chunk_run.ps1`，单段，30 分钟超时，最多 3 次。
   - 分段运行器的口令白名单由「只有 U11_moduleE.R」改为「U11_moduleE.R 与 U23_posthoc_clinical.R」。这是对冻结运行器的改动，只改环境变量向子进程的传递，记入 deviations.md。
   - 双次运行用 `U14_double_run.ps1 -Plan R/U23_plan.ps1`。全精度结果经 `u14_save()` 保存，用 `U14_compare_runs.R` 比较（数值差 ≤ 1e-12，文本相同）。
3. **顺序**：
   1. 打乱结局，双次运行，须逐项相同；
   2. 提交，打 tag `u23-prereal-freeze`；
   3. 真实结局双次运行，差 ≤ 1e-12；
   4. 写 `output_safe/U23_results.md`。
4. **小格子**：MOVER 的计数按 <11 规则显示 `<11`。交叉表中某行或某列只有一格被隐藏时，再隐藏该行或该列中次小的一格（互补隐藏）。VitalDB 写精确数（同 U8 以来的做法）。P2(b) 某层事件或非事件 < 11 时不报告该层估计（同模块 I）。

## P1（MOVER 升压药描述；只用暴露与用药数据）

5. **药物、给药动作与时间窗**：与 05_main_analysis.R 敏感性分析 7 完全相同。
   - MEDICATION_NM 正则 `PHENYLEPHRINE|NOREPINEPHRINE|EPHEDRINE|VASOPRESSIN|EPINEPHRINE`，排除含 `LIDOCAINE|BUPIVACAINE|ROPIVACAINE` 的记录。
   - MAR_ACTION_NM 属于 Given、New Bag、Bolus、Fluid - Given by Anesthesia、Given by Other、Rate Change、Restarted、Rate Verify。
   - MED_ACTION_TIME 在 IN_OR_DTTM–OUT_OR_DTTM 内（含端点）。
   - 鼻用肾上腺素（<11 条）照 R0 保留，见 U23_待决定.md 第 2 项。
6. **用药数据**：新写只读提取脚本 `R/U23_meds_extract.R`。
   - 按 R0 的方式扫描用药表：取 R0 队列的 MRN，保留 R0 缓存的字段，另加 DISPLAY_NAME。只存升压药记录，写到 `derived_local/u23_meds_vaso.parquet`。
   - 核对：与 R0 缓存中升压药记录在共同字段上的记录集合完全相同；复现 593 台。
7. **药物归类**（按先后匹配）：NOREPINEPHRINE → 去甲肾上腺素；PHENYLEPHRINE → 去氧肾上腺素；VASOPRESSIN → 血管加压素；EPHEDRINE → 麻黄碱；其余 EPINEPHRINE → 肾上腺素。
8. **输注记录**：满足以下任一条件即为输注，其余为推注。
   - `grepl("/min|/hr", DOSE_UNIT_NM, ignore.case = TRUE)`；
   - `grepl("infusion", MEDICATION_NM, ignore.case = TRUE)`；
   - `grepl("infusion", DISPLAY_NAME, ignore.case = TRUE)`。
   剂量单位缺失时只按药名、显示名判定。
9. **手术分类**：未用升压药；只用推注；用过任何输注。按药物分别统计用过推注、用过输注的手术数。
10. **暴露分组**：R0 Table 1 的分组 0、>0–5、>5–15、>15–30、>30 分钟（右闭）。各组人数与 R0 Table 1 核对。
11. **数据质量**：时间窗内缺剂量单位的升压药记录数；只靠药名或显示名判为输注、剂量单位不含 /min、/hr 的手术数。

## P2（MOVER）

12. **数据与协变量**：R0 主分析数据（analysis_data.csv，n = 730），协变量为 R0 主模型 COVS（age、female、asa3、proc、mis、log_dur、dx_htn、dx_dm、dx_ckd、dx_anemia），x10 = min_below65 / 10。
    - 输注指示变量 inf = 用过任何输注（第 9 条），未用升压药与只用推注都记为 0。
13. **(a)**：
    - glm(primary ~ x10 + inf + COVS)，报告 x10 的 OR 与 Wald 95% CI。
    - 样条：rms::lrm(primary ~ rcs(min_below65, 3) + inf + COVS)，节点与 R0 相同（同一数据、rms 默认位置），报告样条项整体 Wald 检验 P。
14. **(b)**：
    - glm(primary ~ x10 + inf + x10:inf + COVS)。无输注层 OR = exp(β_x10)；有输注层 OR = exp(β_x10 + β_交互)，CI 用协方差矩阵。
    - 交互的似然比检验：与 (a) 的线性模型比较，1 df。
    - 每层报告人数与事件数（按 <11 规则显示）。

## P3（VitalDB 主要人群，n = 1,326）

15. **人群、暴露与协变量**：与 U12_lib.R::pop_VDB() 完全相同（同一 ID 表、麻醉时间窗、bp_metrics、延续 15 分钟、完整病例），另保留 twa、monitored_min、post_los、death、intraop_rbc、intraop_ffp。
    - 核对 n = 1,326、事件 339。
    - 全模型协变量为 COV_FULL（与模块 B 全模型相同）；样条节点固定为 MOVER 位置 1.00、15.00、73.90 分钟（同模块 B）。
16. **(a) 排除输血**：排除 intraop_rbc + intraop_ffp > 0 的病例，两者都不缺失才纳入。报告线性 OR、样条整体检验、人数与事件。
17. **(b) 手术时长三分位**：照 05d_posthoc3.R 写法。
    - 切点：quantile(dur_min, c(0, 1/3, 2/3, 1))，dur_min = exp(log_dur)，即麻醉时长；cut(include.lowest = TRUE)。
    - 各三分位内拟合线性全模型，**含 log_dur**。
    - 交互：glm(primary ~ x10 + dur_t + COV_FULL) 对加上 x10:dur_t 的模型做似然比检验，2 df，**log_dur 仍在模型中**。
18. **(c) TWA65**：twa 来自同一暴露引擎（= auc / monitored_min）。x = twa / IQR(twa)，IQR 为该人群的 quantile 0.75 − 0.25（R 默认 type 7）。线性全模型，报告每 IQR 的 OR，并列 MOVER 预设结果（每 IQR 1.25，1.10–1.43）。
19. **(d) log 术后住院天数**：
    - 人群：存活者（death == 0）且 post_los > 0。
    - 模型：lm(log(post_los) ~ x10 + COV_FULL)。
    - 报告 exp(β)（每 10 分钟）与 exp(6β)（每 60 分钟），Wald 95% CI（同 R8 的 ci()），端点同样换算。

## P4（MOVER）

20. **不重拟合**：R8 的 log 术后住院天数模型估计值已全精度保存在 output_safe/tables/R8_estimates.csv（1.02569856637126，95% CI 1.0094627529944–1.04219551036956）。
    - 每 60 分钟比值 = 已保存值的 6 次方，CI 端点同样，保留 3 位小数。
    - 近似天数 = 4.1 × (比值 − 1)，注明为近似值。
    - 真实运行时另按 R8_outcomes.R 原代码重拟合一次，只作核对，报告与已保存值之差。
