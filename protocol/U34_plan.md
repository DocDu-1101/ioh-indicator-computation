# U34 计划：「无法判定」病例距离改变分类还差多少分钟；无法判定与监测缺口、BP-02 的关系（事后分析，只用暴露数据）

依据：
- `manuscript/v4_input/U34_无法判定病例的改变分类所需分钟_给ClaudeCode的指令.md`（MD5 06d0d79dc787c758d8c0cdb0e1f621d3）；
- `manuscript/v4_input/U34_补充_监测缺口与BP02_20261025.md`（MD5 8b3e017842db88a0137e5c6b3bac3f28）。U34 的计划此前没有提交，按补充文件的规定，补充内容写进本计划（第 5 节），一起提交，不另打 tag。

本计划在编写分析代码与运行之前提交，并打 tag `u34-plan-r1`。登记结果不变，仍以 `v3-real-r1` 为准。

**定位：** 这只是规则下的情景描述。D 不能解释为缺口中真有低血压的概率，不构成新的评分；间隔是数据库中记录的读数之间的间隔，不代表临床上实际的测量频率，也不能据此判断是否符合监测标准。只描述，不做检验。

## 1. 数据与人群

- **第 2–4 节（U34 本身）：** 直接使用登记结果文件 `derived_local/U29_real/run1/M_<队列>_cases.csv`（v3-real-r1）中每台的 H、U 与状态列，**不重算暴露**；实现检查读同一目录的 `M_<队列>_item4.csv`。
- **第 5 节（补充）：** 需要每台的读数时刻。数据读取同 `R/U28_m.R`（暴露数据：血压读数与手术时间界限），只调用冻结函数 `m_readings_mover` / `m_readings_vitaldb`、`m_tm_mover` / `m_tm_vitaldb`、`m_windows`、`m_win`、`m_points`，不改它们，也不新写引擎逻辑。
- 不读取结局字段，不设置真实模式口令，不打印逐行数据；每次运行只写汇总表。
- **人群：** 三个队列中规格时间窗有定义的病例，即模块 M 第 4 项的分母。三个队列的规格时间窗都全部有定义：
  - R0：730 例（动脉线 320，其他 410）；
  - 人群 C：1,690 例（动脉线 534，其他 1,156）；
  - VitalDB：1,363 例（动脉线 745，其他 618）。
  - 动脉线 = 模块 M 的 `art` 列（引擎的动脉线条件，与登记相同）。

## 2. 规则组合

| 组合 | 所用的列（M_<队列>_cases.csv） | 子集 | 第 4 项中对应的行 |
|---|---|---|---|
| 规格组合，全分辨率，门槛 >15（**主要**） | `spec_H`、`spec_U`、`spec_gt_bound` | 全部；按监测方式分层（动脉线、其他） | 规则「规格组合」，子集全部／动脉线／其他，边界 >15 |
| 引擎组合，门槛 >15 | `eng_H`、`eng_U`、`eng_gt_bound` | 全部 | 规则「引擎组合」，子集全部，边界 >15 |
| 规格组合，五分钟中位数（起点 0），门槛 >15 | `d3_0_H`、`d3_0_U`、`d3_0_gt_bound` | 只限动脉线病例 | 规则「规格组合，五分钟中位数（起点 0）」，子集动脉线，边界 >15 |

按监测方式分层只对规格组合做（指令）。

## 3. 无法判定病例与所需分钟 D

- **无法判定：** 状态列为 `indet`，即 H ≤ 15 < H + U（冻结函数 `m_count` 的定义；H = 低于 65 的分钟，U = 时间窗内没有被任何值覆盖的分钟）。
- **实现检查：** 每个组合、每个子集的无法判定人数，必须等于 `M_<队列>_item4.csv` 对应行的「无法确定」。不符即停止，记进 `U34_待决定.md`。
- **所需分钟 D = 15 − H。** 病例被标记的条件是：缺口中低于 65 的分钟超过 D。因为 H ≤ 15 < H + U，所以 0 ≤ D < U。
- **每个组合、每个子集报告：**
  - 人数；
  - D 的中位数、IQR（第 25–75 百分位数，R 默认算法 type 7）、最小值、最大值；
  - D ≤ 1、≤ 5、≤ 10 分钟的人数及比例（分母为该组合、该子集的无法判定人数）；
  - U 的中位数与 IQR；D/U 的中位数与 IQR。D/U 表示缺口时间中至少要有多大比例低于 65，病例才会被标记（0 ≤ D/U < 1）。
- VitalDB 的引擎 H 与各 U 不是整数（每分钟序列与不在整分钟上的时间窗界限），报告保留一位小数；MOVER 为整数分钟。

## 4. 缺口的来源

- **规格组合、全分辨率：** 所有 U 都是「沿用上限（5 分钟）内没有读数」。依据是冻结函数 `m_segments` 的定义：每个值沿用到下一个值、沿用上限、时间窗末端三者中最早者，此外没有别的覆盖方式。写明即可，不另计算。
- **引擎组合、动脉线病例：** 冻结函数与登记结果文件都没有直接给出「被舍弃的袖带读数本来可以覆盖的未覆盖分钟」：`m_run` 只返回 H、U 等计数；登记结果中，引擎时间窗上没有「两个来源」的对应列。所以写「不可区分」，**不新写引擎逻辑**，也不另行运行。
- **聚合（五分钟中位数）：** 引用 U30 的 b3 分钟数（窗口无效、没有袖带值，低于 65 的分钟变为未覆盖），不重算：R0 700、人群 C 411、VitalDB 242 分钟（`manuscript/_supp_parts/U30_results_exact.md`）。U30 同一张表中的时间账（U→U、B→U、N→U）也只引用。

## 5. 补充：无法判定与监测缺口、BP-02

### 5.1 BP-02 的原文（已下载的 `protocol/external/MPOG_SDF_MeasureAppendix2020.pdf`，PDF 第 11–12 页，文档页码 9–10；页脚「Last Updated: 09/20/2021」）

逐字摘录（补充指令写「第 9 页」，指文档页码）：

- Description：「Percentage of cases where gaps greater than 10 minutes in blood pressure monitoring are avoided.」
- Measure Time Period：「Intraoperative. See ‘Other Measure Build Details’ for more information」
- Inclusions：「All patients receiving anesthesia care by an anesthesiology provider, regardless of primary anesthesia technique.」
- Exclusions：「ASA 5 and 6.」「Obstetric Non-Operative Procedures (CPT: 01958)」「Labor Epidurals as determined by the MPOG 'Obsteric Anesthesia Type' phenotype results 'Labor Epidural' and 'Conversion (Labor Epidural Portion)'」「Diagnostic Procedures (CPT: 01922)」「MRI Rooms (Rooms tagged as Radiology-MRI)」、MRI 的手术名称清单，以及「Cases where the ‘Measure End Time’ precedes ‘Measure Start Time’ will be excluded and marked 'invalid'」。
- Success：「Blood pressure monitoring with ≤10-minute gap in measurement interval.」
- Other Measure Build Details：「A measurement gap will be recorded for cases that have greater than ten minutes between consecutive blood pressure readings. The measure will capture non-invasive and invasive BP measurements.」
- Measure Start Time：「First Blood Pressure Reading after the latest of these 3 times: 1. First documented Anesthesia Start time. 2. First documented Patient in Room time. 3. First documented Data Capture Start time.」
- Measure End Time：「1. Patient Out of Room. If not available, 2. Data Capture End. If not available, 3. Anesthesia End」
- Threshold：「90%」（只记录；本项不报告 BP-02 的达标率）。
- MPOG Concept IDs Required：有创与无创血压的概念编号（3011–3015、3040–3043 等；PDF 第 12 页起）。原文没有写读数的伪差规则。

### 5.2 逐条实现

| 原文条目 | 处理 |
|---|---|
| 缺口 = 相邻两个血压读数之间 >10 分钟 | **照做**：规格时间窗内相邻有效读数时刻之差 >10 分钟 |
| 有创与无创读数都算 | **照做**：两个来源的读数时刻合并（同一时刻只算一次）后计算相邻间隔 |
| 读数的有效性 | 原文没有写 → **近似**：用规格组合的有效读数（20–200 mmHg，即 BP-03 的登记近似），按补充指令「规格组合的时间窗和读数」。MOVER 规格一侧的读数按冻结函数取整到所在分钟（间隔为整分钟）；VitalDB 为每分钟序列 |
| 起点：麻醉开始、进手术室、数据采集开始三者中最晚者之后的第一个读数 | **近似**：两个库都没有数据采集开始字段；用规格时间窗的起点，即麻醉开始与进手术室中较晚者当时或之后的第一个有效读数（与登记的 BP-03 近似相同） |
| 终点：出手术室；没有时用数据采集结束；再没有时用麻醉结束 | **近似**：出手术室，没有时用麻醉结束（没有数据采集结束字段；与规格时间窗相同）。VitalDB 用 caseend（同规格时间窗） |
| 最后一个读数到终点的时间 | 原文只说「consecutive blood pressure readings」之间，**不算缺口**；另行描述这段时间，因为它计入 BP-03 的 U |
| 排除条目（ASA 5–6、产科、诊断性操作、MRI） | **不执行**：本项在三个研究队列中描述，人群与模块 M 第 4 项相同（三个队列都是成人手术病例，没有 CPT 字段）；写明 |
| 终点早于起点 → 无效 | 规格时间窗无定义的病例不参与（三个队列中都是 0 例） |
| 责任人、达标线 | 不适用；不报告 |

### 5.3 每个病例的量（三个队列，规格组合的时间窗与读数）

- **L：** 规格时间窗内相邻有效读数之间的最长间隔（分钟）；只有一个读数的病例没有间隔，L 记为 0，并单独计数；
- **G10：** 是否有 >10 分钟的间隔（BP-02 的缺口）；
- **N5：** 间隔 >5 分钟的个数；
- **T（描述用）：** 最后一个读数到时间窗终点的分钟。
- **实现检查（不符即停止）：** 用这些读数按沿用上限 5 分钟算出的未覆盖分钟，即 Σ max(0, 间隔 − 5) + max(0, T − 5)，必须逐台等于登记的 `spec_U`（容差 10⁻⁶ 分钟）。这一检查保证本节用的读数与时间窗与登记的规格组合完全相同。

### 5.4 报告

1. **交叉表：** BP-03 的三种状态（肯定标记、无法判定、肯定不标记；规格组合、门槛 >15）× BP-02（有或没有 >10 分钟的缺口）。全部病例一张，再按监测方式（动脉线、其他）分开。每个队列分别报告。
2. **各状态中 L 与 N5 的分布：** 中位数与 IQR。
3. **重点数字：** 无法判定的病例中，L 在 5–10 分钟之间（>5 且 ≤10）、因而 BP-02 不会发现的人数与比例。同时列出另外两类，使三类相加等于无法判定人数：
   - L ≤ 5：未覆盖时间全部来自最后一个读数之后（T > 5）；
   - L > 10：BP-02 会发现。
4. **袖带病例的测量间隔：** 对其他病例（非动脉线），只取袖带来源的有效读数，计算规格时间窗内相邻袖带读数的间隔。按「无法判定」与「可以判定」（肯定标记 + 肯定不标记）分开报告：
   - 病例数与间隔个数；
   - 全部间隔合在一起的中位数与 IQR；
   - >5 分钟的间隔所占的比例。

## 6. 运行、输出与收尾

- **脚本：** `R/U34_run.R <R0|C|VDB>`（`U34_OUT=derived_local/U34/run1` 或 `run2`，每个队列一个进程，用完成标记做断点续跑）；`R/U34_finalize.R`（两次运行逐字节比较；写报告）。
- **两次独立运行，**全部输出文件逐字节相同。
- **输出：**
  - 精确数版 `manuscript/_supp_parts/U34_results_exact.md`（供 S11；补充内容作为单独一节）；
  - <11 版 `output_safe/U34_results.md`（计数 1–10 显示为 <11）；
  - 两次运行的比较 `output_safe/U34_runs_compare.md`。
- **表注写明：**
  - D 是按规则计算的「距离被标记还差多少分钟」，不是缺口中真有低血压的概率；
  - 间隔指数据库中记录的读数之间的间隔，不代表临床上实际的测量频率；也不能据此判断是否符合监测标准。
- **收尾：** 打 tag `u34-r1`；deviations 记一条（事后分析，只用暴露数据，原因是外部审阅）；跑 99_verify；重做 bundle。
- **稿件不改。**
