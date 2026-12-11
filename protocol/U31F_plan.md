# U31F 计划：按一份无法核实的 BP-03 排除标准做稳健性检查（事后分析，只用暴露数据）

依据：指令 `manuscript/v4_input/U31_BP03排除标准与AI使用核查_给ClaudeCode的指令.md`（MD5 5b1acc1b6935e52e55e9f326401eba33）第一部分第 3 节，以及补充 `U31_补充_F部分无条件执行_20261024.md`（MD5 026e8d310157bfe7d61d4f78ea812ce8）。本计划在编写分析代码与运行之前提交，并打 tag `u31f-plan-r1`。登记结果不变，仍以 `v3-real-r1` 为准。

## 门槛的来源（必须写明）

- 所用门槛来自**无法核实的二手描述**：Claude Science 给出的一段搜索引擎摘录，没有栏目标题，抓取日期不明。MPOG 公开规格页面（Spec/Public/34）的 Exclusions 一栏为空；流程图需要登录，本次没有下载（U32 第 3 项）。
- 因此本分析是**稳健性检查**，不代表 MPOG 的正式定义；正文不能把这些门槛当作 MPOG 的定义来引用。
- 摘录中的条目：年龄 <18 岁；ASA 5 和 6，包括器官获取（CPT 01990）；基线 MAP <60 mmHg（以「Preop Blood Pressure – Mean」判定，没有时用「Blood Pressure Mean – First in Room」）；按手术类型判定的心脏手术；分娩镇痛硬膜外（按 Obstetric Anesthesia Type）。

## 人群

- 三个队列的全部病例，以及其中的动脉线病例，与模块 M 相同：
  - R0：730 例（动脉线 320）；
  - 人群 C：1,690 例（动脉线 534）；
  - VitalDB：1,363 例（动脉线 745）。
- 数据读取与 `R/U28_m.R` 相同（`R/U28_data.R` 的 `r0_ids`、`load_C`、`raw_R0`、`raw_C`、`info_times`、`vdb_main`）。**不读取任何结局字段，不设置真实模式口令。**

## 排除变体

每个变体单独做，最后做一个合并的。

### F1：排除 ASA 5–6，以及能从手术名称识别的器官获取

- **ASA：**
  - MOVER（R0、人群 C）：`patient_information.csv` 的 `ASA_RATING_C`（按 LOG_ID 去重保留第一条，同项目规则），转为数值后 ≥5 即排除；
  - VitalDB：`clinical_data.csv` 的 `asa`，≥5 即排除。
  - ASA 缺失的病例不排除，单独计数。
- **器官获取：** 两个库都没有 CPT 字段（MOVER `patient_information` 的 23 列中没有 CPT 或 billing 代码；VitalDB 74 列中也没有），所以只能用手术名称识别：
  - 字段：MOVER `PRIMARY_PROCEDURE_NM`；VitalDB `opname` 与 `optype`；
  - 规则（不区分大小写的正则）：`PROCUREMENT|BRAIN[ -]?DEAD|CADAVER|DECEASED DONOR|ORGAN HARVEST|HARVEST(ING)? OF ORGAN`；
  - 不用「DONOR」单独匹配：活体供者手术（例如活体供肝切除）不是 CPT 01990 的情形。
- 只输出计数，不输出任何手术名称。

### F2：排除基线 MAP <60 mmHg

基线取值的优先顺序（每个病例取能得到的最高一级）：

1. **术前血压字段。** 先只看列名确认字段是否存在：
   - MOVER：三个血压文件夹（`flow_bp_parts`、`uc0b_bp_parts`、`uc0b2_bp_parts`）都有 `RECORD_TYPE` 列，可取 `RECORD_TYPE = PRE-OP` 的记录。
     - 写法沿用登记分析中 R0 相对阈值的基线（`05_main_analysis.R` 的 `baseline_map`）：用 `R_exposure_engine.R::prep_bp_rows` 换算 MAP（与模块 M 第 1 步相同），只取 20–200 mmHg，取进室时间（`IN_OR_DTTM`）之前 24 小时内（含进室时刻）的全部 PRE-OP 读数，取中位数。
     - 没有进室时间，或 24 小时内没有 PRE-OP 读数时，这一级不可用。
   - VitalDB：`clinical_data.csv` 的 74 列中没有术前血压（`preop_*` 是化验、高血压、糖尿病、心电图、肺功能）。这一级不可用。
2. **进室后的第一个 MAP。**
   - 读数：模块 M 第 1 步的读数（两个来源）。
   - 时间范围：
     - MOVER：从进室时间起，到规格时间窗的终点（出室，缺失时麻醉结束）为止；
     - VitalDB 没有进室时间字段，以 `casestart`（记录开始）代替，到 `caseend` 为止。这一点在报告中注明。
   - 取值：用冻结的 `m_points`（精确时间戳；同一来源同一时刻优先直接记录的 MAP，再取中位数），取最早的时刻，两个来源取较高值。这与模块 M 中 `first_map` 的取值规则相同。
   - 没有进室时间，或进室后没有读数时，这一级不可用。
3. **规格时间窗内的第一个有效 MAP（近似）。** 即登记结果文件 `M_<队列>_cases.csv`（v3-real-r1）中的 `first_map`。

其余规定：
- 三级都没有的病例不排除，单独计数。
- 每个队列报告：每一级实际用了多少例，每一级中 <60 的例数（全部病例与动脉线病例）。

### F3：F1 加 F2

两条排除的并集。

### 年龄 <18 岁、心脏手术与分娩镇痛

这几条只核对计数，不作为排除执行：
- **年龄 <18 岁：** MOVER 用 `BIRTH_DATE`（本库中实为年龄，岁）；VitalDB 用 `age`。预期为 0，同时报告无法转为数值的个数。
- **心脏手术：**
  - MOVER：在手术名称中查找 `CARDIAC|CORONARY|CABG|CARDIOPULMONARY BYPASS|AORTIC VALVE|MITRAL|TRICUSPID|HEART TRANSPLANT|STERNOTOMY`；
  - VitalDB：除上述名称规则外，再看 `department` 是否不是 General surgery。
  - 三个队列按定义只含消化道或普通外科手术，预期为 0。不为 0 时只报告计数，记进待决定，不排除。
- **分娩镇痛硬膜外：** 三个队列都是手术麻醉病例，不适用，只写明。

## 重算

- 每个队列、每个变体：把输入限制在剩下的病例，即读数 `rd`、时间界限 `tm`、动脉线 `art_ref` 与引擎参照 `eng_ref` 都取剩下的病例。然后调用冻结的 `R/U28_lib_m.R::m_population`，参数与 `R/U28_m.R` 相同（`NBOOT`、`SEED_BOOT`，以及 MOVER 规格一侧取整），得到模块 M 的第 1、2、4 项：
  - **第 1 项：** 规格与引擎之间的 kappa、标记比例的净差及其 bootstrap CI。四种比较，子集为全部、动脉线、其他。
  - **第 2 项：** 聚合造成的净差，即规格全分辨率对五分钟中位数，起点 0–4，动脉线。
  - **第 4 项：** H/U 三种状态的计数（一定标记、无法确定、一定不标记）与无法判定的比例。
- 函数会顺带算出第 3、5 项。这两项不报告，也不写出。
- 某个变体在某个队列中没有排除任何病例时，不重算；该格的结果就是登记结果，报告中写明。

## 实现检查（断言，不通过即停止）

1. `m_population` 内部的核对：引擎组合逐台重现冻结的引擎分钟数，动脉线集合相符。
2. **逐台核对：** 模块 M 的每台结果只取决于该台自己的数据。所以重算得到的每台结果表（`cases`），必须与登记结果文件 `M_<队列>_cases.csv` 中对应病例的各列相同（数值列绝对差 <1e-9，其余列完全相同）。
3. 动脉线台数 = 登记的动脉线病例中剩下的台数。

## 报告

- 与登记结果并列（`derived_local/U29_real/run1/M_<队列>_item1.csv`、`item2`、`item4`，即 v3-real-r1），写出差值：变体减登记。
  - 差值的对象：净差、kappa、三种状态的计数与无法判定的比例。
  - 只描述，不做检验。
- 输出：
  - 精确数版：`manuscript/_supp_parts/U31F_results_exact.md`，全部行另存 `manuscript/_supp_parts/U31F_full_exact.csv`；
  - `output_safe/U31F_results.md`：病例计数 1–10 显示为 <11；
  - 两次运行的比较：`output_safe/U31F_runs_compare.md`。

## 运行

- 两个独立运行：`derived_local/U31F/run1`、`run2`。每次运行中，每个队列一个独立进程：`Rscript R/U31F_run.R <R0|C|VDB>`，输出目录由环境变量 `U31F_OUT` 指定。
- 两次运行的全部输出文件逐字节相同，才写报告。
- 环境错误（本机 R 的 locked binding 等）按 U32 规则原样重跑；同一步连续失败 3 次就记录，并跳到下一项。
- 收尾：
  - 打 tag `u31f-r1`；
  - deviations 记一条：事后分析，原因是外部审阅提到了一份无法核实的排除标准。

## 不做的事

- 模块 L 与 C1 涉及结局，不重算。
- 不修改冻结文件。
- 不打印逐行数据或标识符取值。
