# U26 实施说明（2026-10-21 23:xx；写任何分析代码之前；与计划一起打 tag `u26-plan-r1`）

依据：`protocol/U26_composite_reference_plan.md`（计划原文）。作者在夜间不回复，指令要求独立完成；全部为事后分析（post hoc），在 R0、v1.1、v2.0、U23、U24、U24b、U24c 全部结果已知之后决定；不登记 OSF；不论结果如何全部报告，不做多重比较校正。不碰确认人群，不碰 VitalDB。

## 数据与运行（同 U24、U24b、U24c）

1. **模式**：`U26_MODE`（U12_lib.R::u12_mode 的规则）。
   - `permuted`（默认）：结局整体置换，结局相关数值打码，写 output_safe/U26_dryrun.md；
   - `real`：须同时设置 `U_REAL_OUTCOME=YES_AFTER_OSF_V2`（口令只在运行命令的进程环境中设置），写 output_safe/U26_results.md。
2. **运行器与测试**：分段运行器 U13_chunk_run.ps1 的口令白名单加入 `U26_composite.R`（冻结运行器的改动，记入 deviations.md）。单元测试 `tests/test_U26.R`，其 G0 取代 test_U24c.R 的 G0（test_U24c.R 不改）。
3. **置换**：primary、post_los、death、DISCH_DISP、再次手术（主定义、排除次要操作、H2c）、AKI 可评估标记与 AKI ≥2 期作为一个整体在病人间置换，种子 20261030。
4. **双次运行**：`U14_double_run.ps1 -Plan R/U26_plan.ps1`，两次运行保存的全精度结果逐项差 ≤ 1e-12。
5. **真实模式下的参照核对**（不符即停止）：
   - 主要结局线性完整模型 1.10（1.04–1.17）；
   - H4（U24 计划定义）1.08（1.02–1.14）；
   - 非回家出院（R0 归类）完整模型 1.12（1.05–1.20）；
   - H2c Firth 1.14（1.04–1.23）。
   - 第 5 项 CH2 应复现 S21a 模型 4：1.12（1.04–1.20）、P = 0.001、似然比 χ² 约 11.2。这一项按指令不停止，不一致时写明原因。
6. **小格子**：output_safe 规则，计数 1–10 写 <11，0 直接写 0（作者 2026-10-21 的规则）；同一列只隐藏一格时互补隐藏。

## 结局定义（与 U24、U24b 完全相同的代码）

7. 定义与组合：
   - **院内死亡**：analysis_data.csv 的 death。
   - **再次手术（U24 主定义）**：LOG_ID 在 derived_local/u24_reop_mover.parquet 中。
   - **再次手术（排除次要操作，U24 H2 敏感性）**：其中 minor == FALSE。
   - **回手术室（U24b H2c 严格定义）**：R/U24b_lib.R::h2c_keep。
   - **非回家出院**：只在存活者中定义，DISCH_DISP 缺失者为缺失。
     - U24 计划定义：DISCH_DISP 不含「Home」；
     - R0 预设归类：不以「Home」开头。两者只差 Hospice Home。
   - **AKI ≥2 期**：R/U24_lib.R::kdigo，可评估者中 aki2 = 1。不可评估者在复合结局中按 U24 的编码记为没有这一成分。
   - **H4（U24）**：死亡 | 再次手术（主定义）| AKI ≥2 期 | 非回家出院（计划定义）。
   - **H4b**：死亡 | 再次手术（主定义）| 非回家出院，两种归类各一次（H4b-计划定义、H4b-R0 归类）。
   - **H4c**：死亡 | 回手术室（H2c）| 非回家出院（R0 归类）。
   - 复合结局中，非回家出院缺失（死亡者、去向缺失）按「不是这一成分」处理，与 U24 H4 的写法相同（`%in% 1L`）。

## 模型

8. **logistic 模型**：
   - 写法同 U24 H2–H4：Hfit，完整协变量 COV_FULL。
   - 线性模型：fit_glm（v1.1 失败规则 + U15 稳定性检查），Wald CI。
   - 样条：Hmisc::rcspline.eval，节点 1、15、73.9，整体 Wald 检验 2 df。
   - thr_rule：事件数与非事件数中较小者 ≥50 用完整模型；30–49 用 Firth；<30 只报计数。
9. **H2c**：Firth，logistf 1.26.1，与 U24b 相同写法（`reop_c ~ x10 + COV_FULL`），profile likelihood 的 CI 与 P。
10. **核心集对应模型（第 6 项）**：
    - 暴露（÷10）、年龄（线性）、ASA 三类、log 手术时长、入路（腔镜或机器人）。
    - logistic 结局用 fit_glm（Wald CI）；H2c 用 logistf（profile likelihood CI）。
    - log OR 的标准误：logistic 取 Wald 方差；Firth 取 logistf 的方差矩阵（`vcov`）。
11. **第 5 项 CH2**：写法同 U24c 模型 2 与模型 4。
    - 模型 a：I(累计分钟 ≥15) + COV_FULL；模型 b：累计分钟 ÷10 + I(≥15) + COV_FULL。
    - 似然比 = deviance(a) − deviance(b)，1 df。
12. **第 4 项 自由度**：
    - 参数个数 = 设计矩阵的列数（含截距与暴露）；
    - 自由度 = 不含截距的参数个数；
    - 「事件数 / 自由度」用不含截距的自由度。
    - 样条模型另加 1 个参数，一并列出。
    - R0 预设的非回家出院精简模型按 05_main_analysis.R 第 432 行：`nonhome ~ x10 + age + asa3 + colorectal + mis`，人群为存活者（R0 归类）。
13. **第 3 项 重叠**：
    - 两两交叉表：报两者都发生的人数；对角线为各成分人数。
    - 每名病人符合几个成分的分布：按 H4、H4b（两种归类）、H4c 各自的成分集合分别统计，因为三种再手术定义、两种出院归类是同一事件的不同写法，混在一起计数没有意义。
    - 单独贡献：H4、H4b（两种归类）、H4c 各列一次，即只有这一个成分发生的人数。
