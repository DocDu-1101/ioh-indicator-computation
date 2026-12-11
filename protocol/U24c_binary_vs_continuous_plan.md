# U24c 计划：R0 中的连续 vs 二分拟合比较（post hoc；读真实结局，照 U24 流程）

本文件为作者指令（2026-10-21，「C0b：扩大确认人群 + 把握度模拟；U24c：连续 vs 15 分钟二分的拟合比较」）中 U24c 一节的原文，在写任何分析代码之前提交并打 tag `u24c-plan-r1`。实施细节见 `protocol/U24c_implementation_notes.md`。

## U24c R0 中的连续 vs 二分拟合比较（post hoc；读真实结局，照 U24 流程）

* 计划原文存为 `protocol/U24c_binary_vs_continuous_plan.md`，打 tag `u24c-plan-r1`。
* 打乱结局双次运行，冻结，打 tag `u24c-prereal-freeze`；真实结局双次运行；99_verify；打 tag `u24c-real-r1`。
* 内容（MOVER R0，协变量 COVS；VitalDB 用模块 B 全模型）：
   * 主要结局（两库）、非回家出院、复合结局（MOVER）：比较四个模型的 AIC。
      1. 线性累计分钟（每 10 分钟）；
      2. ≥15 分钟二分（即 BP-03 不达标）；
      3. ≥30 分钟二分；
      4. 线性加 ≥15 分钟二分。
   * 报告：各模型的 AIC 与 OR；模型 4 中二分项的 OR 与 P，即在连续分钟之外，「超过 15 分钟」是否还有额外信息。
* 结果写 `output_safe/U24c_results.md`。
