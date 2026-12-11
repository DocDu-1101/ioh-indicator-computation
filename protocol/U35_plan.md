# U35 计划：全库层面的 BP-03 达标率随计算方式的变化（事后分析，只用暴露数据）

依据：`manuscript/v4_input/U35_全库达标率与实现方式_给ClaudeCode的指令.md`（MD5 74b5ec5a8e25b322aac42d31a693782d）。本计划在编写分析代码与运行之前提交，并打 tag `u35-plan-r1`。登记结果不变，仍以 `v3-real-r1` 为准。

**定位：**
- 这是测量层面的演示，不评价任何机构的照护质量；
- 日期已按病人平移；规格是近似的；
- 写进稿件时只称「database-wide」，不称某医院的表现；
- 两个库的病例构成不同，相互之间不作质量比较。

只用暴露数据（血压读数、手术时间界限）与纳入、排除所需的字段（年龄、ASA、麻醉类型、手术名称），不读取结局字段，不设置真实模式口令，不打印逐行数据。只描述，不做检验。

## 1. 达标线（原文核对）

- **来源：** 已下载的 `protocol/external/MPOG_SDF_MeasureAppendix2020.pdf`，BP-03 一节，PDF 第 16 页（文档页码 14；页脚「Last Updated: 09/20/2021」）。
- **逐字摘录：** 小标题「Threshold」，其下一行「90%」。
- 同页「Success」：「MAP <65mmHG that does not exceed cumulative time of 15 minutes OR」「MAP >65mmHG throughout case length.」
- **理解：** 原文只写了「Threshold」与「90%」，没有写比较的方向。本项把「达标率（未标记病例的比例）≥ 90%」记为达到达标线。这是对原文的理解，记进待决定；结果中只描述是否跨线，不是统计检验。

## 2. 人群

### 2.1 MOVER（沿用 U9b T8a 全库提取的定义，以手术为单位）

按 `U9b_T8a_mover_cohort.R` 的定义重建（读 `derived_local/U9b_mover_bucket/` 中冻结引擎的逐台结果与 patient_information 的允许字段）。**实现检查：** 各步人数必须与 U9b 的流程（`output_safe/U9b_T8a_cohort.md`）相同，不符即停止。

| 步骤 | 手术 | 患者 |
|---|---|---|
| EPIC 部分全部手术（LOG_ID 去重） | 64,354 | 39,683 |
| 年龄 ≥18 岁 | 64,320 | 39,661 |
| 有有效时间窗（入／出手术室，或麻醉起止） | 59,105 | 38,679 |
| 时间窗内有血压读数 | 55,775 | 36,949 |
| 血压数据合格（≥10 个读数且覆盖 ≥50%；**合格人群**） | 52,461 | 35,577 |

合格人群中有 2 台及以上手术的患者 9,113 人（占 35,577 人的 25.6%；指令写「约 30%」，以实际数为准，排除后重新计数）。

### 2.2 VitalDB

- 本地有血压读数的病例来自 U9b T8a 的全库提取：全部有 Solar8000/ART_MBP 通道的病例，下载了 ART 与 NIBP 两个通道（`vitaldb_local/U9b_bp_readings_full.parquet`）。
- 没有动脉通道的病例（6,388 − 3,724 = 2,664 例），本地只有研究队列中的一部分有袖带数据。把它们并进来会得到一个没有明确定义的混合人群，所以不并入；本项**不新下载数据**。
- 所以 VitalDB 的「全库」在本项中是：**有动脉通道、且血压数据合格的成人病例**。按 `U9b_T8a_vitaldb.R` 的定义重建，各步人数必须与 U9b 的流程相同：

| 步骤 | 病例 | 患者 |
|---|---|---|
| VitalDB 全部病例 | 6,388 | 6,090 |
| 有 Solar8000/ART_MBP 通道 | 3,724 | 3,579 |
| ART_MBP 通道已下载且可解析 | 3,724 | 3,579 |
| 年龄 ≥18 岁 | 3,683 | 3,547 |
| 有有效麻醉时间窗 | 3,682 | 3,546 |
| 时间窗内有血压读数 | 3,682 | 3,546 |
| 血压数据合格（**合格人群**） | 3,653 | 3,520 |

这一限制记进待决定：两个库的人群定义不同（MOVER 包括全部监测方式，VitalDB 只有有动脉通道的病例），库间差值更不能作比较解释。

### 2.3 分母条件：按 `protocol/external/BP-03_2020_public_rules.md` 逐条处理

两个库都没有 CPT 字段，所以凡是按 CPT 或 MPOG phenotype 定义的条目，最多只能用名称规则近似。名称：MOVER 用 `PRIMARY_PROCEDURE_NM`；VitalDB 用 `opname` 与 `optype` 连起来（同 U31F）。匹配不分大小写。

| 条目（公开版） | 处理 | 怎样做 |
|---|---|---|
| 纳入：全身、椎管内、MAC 或区域麻醉 | 近似 | MOVER `PRIMARY_ANES_TYPE_NM` 为 General、Monitored Anesthesia Care (MAC)、Regional、Epidural、Spinal 的计入；Moderate Sedation - by non-anesthesia staff only、Local、Topical、None、Choice Per Patient on Day of Surgery 与缺失的不计入（合格人群中依次约 668、43、<11、<11、<11、12 台）。VitalDB `ane_type` 为 General、Spinal、Sedationalgesia（相当于 MAC），全部计入 |
| 必须有血压读数、有效时间窗 | 近似（比公开版更严） | 沿用 U9b 的合格定义（≥10 个读数且覆盖 ≥50%） |
| 1 年龄 <18 | 照做 | 已在合格定义中排除（MOVER 的 `BIRTH_DATE` 实为年龄；VitalDB「>99」按 99） |
| 2 ASA 5 和 6 | 照做 | MOVER `ASA_RATING_C`；VitalDB `asa`。ASA 缺失的不排除（原文没有后备规则） |
| 3 基线 MAP <65 | 近似（只限 MOVER） | 同 U33 的 G1：进室前 24 小时内（含进室时刻）PRE-OP 记录的最高 MAP（20–200）<65 排除；没有术前记录的不排除。VitalDB 无法实现（没有术前血压字段） |
| 4 住院期间硬膜外管理（CPT 01996） | 无法实现 | 没有 CPT，也没有可靠的名称规则 |
| 5 产科非手术操作（CPT 01958） | 无法实现 | 同上 |
| 6 分娩镇痛硬膜外 | 近似 | 名称规则 `LABOR|LABOUR`（探查时两个库的合格人群中都是 0 台） |
| 7 器官获取（CPT 01990） | 近似 | U31F 的名称规则 `PROCUREMENT|BRAIN[ -]?DEAD|CADAVER|DECEASED DONOR|ORGAN HARVEST|HARVEST(ING)? OF ORGAN`；脑死亡供者多为 ASA 6，已由第 2 条排除 |
| 8–12 心脏手术（CPT 00561、00562、00563、00566、00567） | 近似 | U31F 的名称规则 `CARDIAC|CORONARY|CABG|CARDIOPULMONARY BYPASS|AORTIC VALVE|MITRAL|TRICUSPID|HEART TRANSPLANT|STERNOTOMY` |
| 13–15 心脏、肝、肺移植 | 近似 | 名称同时含 `TRANSPLANT` 与 `LIVER|HEPATIC|LUNG|HEART`（心脏移植也在上一条中）。肾、胰、角膜等移植不排除 |
| 16 未列明的麻醉操作（CPT 01999） | 无法实现 | 没有 CPT |
| 17 终点早于起点（invalid） | 近似 | 规格时间窗无定义的病例排除；第 4 种实现方式下规格时间窗无定义的病例也排除，使六种实现方式用同一个分母 |

**报告：** 每一条在合格人群中符合的人数，以及按上表顺序依次排除后的剩余人数（手术与患者）。

## 3. 实现方式（都用冻结的模块 M 函数与 U33 的 G2 规则，不新写引擎）

所有实现方式都用 `R/U28_lib_m.R` 的 `m_readings_mover` / `m_readings_vitaldb`、`m_tm_mover` / `m_tm_vitaldb`、`m_windows`、`m_win`、`m_run`，参数与模块 M 相同：
- MOVER 规格一侧读数取整到分钟（`floor_min = TRUE`），VitalDB 不取整；
- 动脉线 = 引擎时间窗内有效有创记录 ≥10 条（`m_run` 引擎组合给出的 `art_src`，与模块 M 相同）；
- 门槛 >15 分钟。

| 种 | 内容 | 冻结函数的调用 |
|---|---|---|
| 1 | 规格组合（登记的近似） | `m_run(rd, W, "spec", "spec", 5, "full", FALSE, fl)` |
| 2 | 引擎组合 | `m_run(rd, W, "eng", "eng", 15, "full", FALSE, FALSE)` |
| 3 | 规格组合，各来源先沿用、再取较高值 | `m_run(rd, W, "spec", "spec", 5, "full", TRUE, fl)`：冻结函数已有这个参数（`sep = TRUE` → `m_segments_separate`，即模块 M 第 1 项的顺序敏感性分析），所以照做，不跳过 |
| 4 | 规格组合，伪差规则换成 2020 公开版（U33 G2） | MOVER：U33 的 `g2_bad` 剔除收缩压与舒张压相差 <5 的读数，再用 `with_g2` 换常数后的 `m_readings_mover`（MAP ≥10，不设上限；函数体不变）；规格时间窗按 G2 读数重定（同 U33）。VitalDB：只用适用的部分（MAP ≥10、不设上限；没有成对的收缩压与舒张压，相差 5 一条不适用）。`g2_bad`、`with_g2` 与常数从 `R/U33_run.R` 中按名称取出原样执行，不另抄写 |
| 5 | 规格组合，动脉序列五分钟中位数（起点 0） | 动脉线病例：`m_run(rd[动脉线], W[动脉线], "spec", "spec", 5, 0, FALSE, fl)`（同模块 M 第 2 项）；其余病例取第 1 种的结果 |
| 6 | 规格组合，沿用上限 15 分钟 | `m_run(rd, W, "spec", "spec", 15, "full", FALSE, fl)` |

## 4. 每个库、每种实现方式报告

- **分母：** 第 2.3 节排除之后的病例（六种实现方式相同）。
- **达标率**（未标记病例 / 全部病例；未标记 = H ≤ 15）及 95% CI（Wilson 法）。
- **三种状态的人数：** 肯定标记（H > 15）、无法判定（H ≤ 15 < H + U）、肯定不标记（H + U ≤ 15）。
- **下界：** 把无法判定当作肯定标记的达标率，即「肯定不标记 / 全部病例」，及 95% CI（Wilson 法），与常规达标率并列。
- **与第 1 种的配对差**（第 k 种减第 1 种）：配对比例差的 95% CI 用 Newcombe (1998) 的方法 10（混合得分法，以两个 Wilson 区间与配对 2×2 表的 φ 系数组合；φ 不做连续性校正；边际为 0 时 φ 取 0），不做 bootstrap。表注写明：MOVER 有多台手术的患者占比（实际数），CI 没有考虑同一患者内的相关。
- **改变分类的病例数**（是否达标与第 1 种不同），以及每 1,000 例的数目。
- **是否跨过达标线**（达标率 ≥ 90%；下界同样列出），只描述。

## 5. 按外科服务单元分层（MOVER）：无法实现

- 先看了列名：MOVER `patient_information` 的列为 LOG_ID、MRN、DISCH_DISP_C、DISCH_DISP、HOSP_ADMSN_TIME、HOSP_DISCH_TIME、LOS、ICU_ADMIN_FLAG、SURGERY_DATE、BIRTH_DATE、HEIGHT、WEIGHT、SEX、PRIMARY_ANES_TYPE_NM、ASA_RATING_C、ASA_RATING、PATIENT_CLASS_GROUP、PATIENT_CLASS_NM、PRIMARY_PROCEDURE_NM、IN_OR_DTTM、OUT_OR_DTTM、AN_START_DATETIME、AN_STOP_DATETIME。**没有科室或服务字段。**
- 指令要求用现有的科室或服务字段，所以这一项无法照做，跳过，记进待决定。
- 不用替代的分组：U9b 的手术名称关键词分组 `spec_mover` 不是服务单元，而且合格人群的大多数会落进「其他（未归类）」；病人类别（住院、门诊）也不是服务单元。

## 6. 两个库之间

每种实现方式下报告 MOVER 达标率减 VitalDB 达标率，95% CI 用 Newcombe (1998) 独立比例差的混合得分法（方法 10），并列出这个差在六种实现方式之间的变化范围。

**解读：** 只描述实现方式改变了多少，不解释为照护质量的差别。两个库的病例构成与人群定义不同（第 2.2 节）。

## 7. 运行与实现检查

- **脚本：** `R/U35_run.R`（每个进程处理若干块，用完成标记做断点续跑）；`R/U35_finalize.R`（两次运行逐字节比较、汇总、写报告）。
- **分块：** MOVER 按 LOG_ID 末两位分 100 块（同 U9b 的桶）；VitalDB 按 caseid 除以 10 的余数分 10 块。
- **两次独立运行**（`derived_local/U35/run1`、`run2`），全部输出文件逐字节相同。
- **实现检查（不符即停止，记进待决定）：**
  1. 合格人群各步人数与 U9b 的流程相同（第 2.1、2.2 节）。
  2. 引擎组合（第 2 种）逐台重现冻结引擎 `bp_metrics(carry = 15)` 的低于 65 分钟数与有创来源。MOVER 对照 U9b 桶中保存的结果；VitalDB 按 U9b 的写法重算后对照。合格人群的全部病例都核对。
  3. 三个研究队列（R0、人群 C、VitalDB 主要人群）中落在本项合格人群内的病例，逐台结果与模块 M 的登记结果文件相同：
     - 第 1 种对照 `spec_H`、`spec_U`、`spec_gt_bound`；
     - 第 2 种对照 `eng_H`、`eng_U`、`eng_gt_bound` 与 `art`；
     - 第 3 种对照 `sep_H`、`sep_U`、`sep_gt`；
     - 第 5 种对照动脉线病例的 `d3_0_H`、`d3_0_U`、`d3_0_gt_bound`；
     - 第 6 种对照动脉线病例的 `f_spec_15_full_H`、`f_spec_15_full_U`、`f_spec_15_full_gt_bound`。登记结果只在动脉线病例中算过沿用 15 分钟，其他病例没有可对照的登记值。
     - 第 4 种对照 U33：某个队列的全部病例都在本项合格人群内时，规格组合（全部、动脉线、其他）三种状态的人数必须与 U33 G2 的 `U33_<队列>_G2_item4.csv` 相同；不是全部病例都在时，写明无法对照的原因与人数。
     - 每个队列报告落在合格人群内的病例数。
- **收尾：** 打 tag `u35-r1`；deviations 记一条（事后分析，只用暴露数据，原因是外部审阅建议提高现实意义）；跑 99_verify；重做 bundle。

## 8. 输出

- 精确数版 `manuscript/_supp_parts/U35_results_exact.md`；
- <11 版 `output_safe/U35_results.md`（计数 1–10 显示为 <11，被遮蔽的计数不附百分比）；
- 两次运行的比较 `output_safe/U35_runs_compare.md`。
- 每次运行的逐台结果只存在 `derived_local/U35/` 中，不读出、不打印。
- **稿件不改。**
