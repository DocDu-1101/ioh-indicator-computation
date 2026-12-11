# U67 计划：因血压数据不足而被排除的病例（事后、描述性；只用暴露数据与非结局变量）

Claude Code，2026-11-07。在编写分析代码之前提交，tag `u67-plan-r1`。

**依据：**`manuscript/v4_input/U67_血压数据不足而被排除的病例_给ClaudeCode的指令_20261107.md`（MD5 ebe8634c1805cbf26e384a8b8af27f4e）。
- 本计划照抄指令第 3–6 节的规定，另写明照代码查到的来源与做法。
- 与指令有出入时以指令为准，并记入 `U67_待决定.md`。
- 执行顺序：R25 已完成并打 tag（`ms-draft-v16-pre` = 8944f79，bundle 已核对）之后才开始。

## 0. 性质与规则

- **性质：**事后、描述性。在全部登记结果与事后结果已知之后，按作者 11-07 的要求进行；不做检验，不报 P 值。
- **数据：**只用暴露数据（血压读数、时间界限）与非结局变量；不读取任何结局字段，不设置真实模式口令。登记结果不变，仍以 `v3-real-r1` 为准。
- **稿件不改：**结果拟作补充材料 S11.10。图 1 的标注与正文措辞在下一次组装时再做（第 6 节）。
- **代码：**只用 `source()` 调用冻结函数，不修改；新代码写在 `R/U67_run.R`、`R/U67_finalize.R` 中。
- **小格子：**output_safe 中计数 1–10 显示为 <11；精确数版放 `manuscript/_supp_parts/`。
- **读取（指令第 1 节）：**
  - 每个文件都在读入时就限定列（`fread(select = )`、`read_parquet(col_select = )` 或 `scan()` 跳过不读的字段），不先整表读入再选列。
  - 读入内存的列中没有结局字段。名单同 R25 补充 01 第 1 节：LOS、HOSP_DISCH_TIME、HOSP_ADMSN_TIME、DISCH_DISP、DISCH_DISP_C、ICU_ADMIN_FLAG、院内死亡、回手术室、O1–O4 及其派生列；VitalDB 的 dis、adm、icu_days、death_inhosp。
  - 冻结函数中有几个会读入结局字段或不限定列，U67 不调用它们，改用第 1 节所列的读法（见第 1.4 节）。

## 1. 读取：每个函数读哪些文件、哪些列

### 1.1 确认队列（MOVER；R/U67_run.R C）

| 读取 | 文件 | 读入方式 | 列 |
|---|---|---|---|
| 「血压合格」之前的候选 | `derived_local/uc0b3_candidate_ids.csv`（`R/UC0b3_exposure.R` 第 32 行写出的 r3 候选） | `fread(select = )` | LOG_ID、MRN |
| r1 候选（用于去重两批血压行，同 `R/UC0b3_exposure.R` 第 36 行） | `derived_local/uc0b_candidate_ids.csv` | `fread(select = )` | LOG_ID |
| 病例信息 | `patient_information.csv` | `fread(select = )` | LOG_ID、MRN、BIRTH_DATE、SEX、ASA_RATING_C、PATIENT_CLASS_NM、PRIMARY_PROCEDURE_NM、IN_OR_DTTM、OUT_OR_DTTM、AN_START_DATETIME、AN_STOP_DATETIME |
| 血压行 | `derived_local/uc0b_bp_parts/*.parquet`、`uc0b2_bp_parts/*.parquet`（各 19 个） | `read_parquet(col_select = )` | LOG_ID、FLO_DISPLAY_NAME、RECORDED_TIME、MEAS_VALUE（`prep_bp_rows` 所用的全部列） |
| 诊断（合并症，C 部分） | `patient_visit.csv`、`patient_history.csv` | 冻结的 `uc0_read_dx()`（`R/UC0_lib.R` 第 43–47 行，`fread(select = )`） | log_id、mrn、diagnosis_code、dx_name |
| 最终队列（1,690 人，C 部分的纳入组与 B 部分的核对） | `derived_local/C0b3_confirm_exposure.parquet` | `read_parquet(col_select = )` | LOG_ID、g8、age、female、asa3、mis、case_min、n_readings、monitored_min、coverage、bp_source、art、H1、dx_htn、dx_dm、dx_ckd、dx_anemia |
| 同上 | `derived_local/C0b3_confirm_ids.csv` | `fread(select = )` | LOG_ID、MRN |
| 模块 M 的逐例结果（u42-d3fix-r1 更正之后；B 部分的核对） | `C:/mover/repro_20261027/u42-J1/derived_local/U29_real/run1/M_C_cases.csv` | `fread(select = )` | LOG_ID、art、spec_defined、spec_H、spec_U、spec_gt_bound、spec_ge_bound |

### 1.2 发现队列（MOVER；R/U67_run.R R0）

| 读取 | 文件 | 读入方式 | 列 |
|---|---|---|---|
| 「血压合格」之前的候选（02 的输出） | `derived_local/cohort_candidates.csv` | `fread(select = )` | LOG_ID、MRN |
| 原流程的合格标记与指标（03 的输出） | `derived_local/exposure_ioh.csv` | `fread(select = )` | LOG_ID、case_min、n_readings、bp_source、monitored_min、coverage、adequate、min_below65 |
| 病例信息 | `patient_information.csv` | `fread(select = )` | 同 1.1 |
| 血压行 | `derived_local/flow_bp_parts/*.parquet`（19 个） | `read_parquet(col_select = )` | 同 1.1 |
| 模块 M 的逐例结果（B 部分的核对；最终队列 730 人即其中的 LOG_ID） | `…/u42-J1/…/M_R0_cases.csv` | `fread(select = )` | 同 1.1 |

### 1.3 VitalDB（R/U67_run.R VDB）

| 读取 | 文件 | 读入方式 | 列 |
|---|---|---|---|
| 病例信息（白名单流程与时间界限） | `C:/vitaldb/clinical_data.csv`（`VITALDB_DIR`） | `fread(select = )` | caseid、subjectid、casestart、caseend、anestart、aneend、department、optype、dx、opname |
| 血压通道清单 | `C:/vitaldb/trks_raw`（gz 文本：caseid、tname、tid） | `scan(gzfile(…), what = list(caseid, tname, NULL))`：第 3 个字段（tid）在读入时跳过 | caseid、tname |
| 读数 | `vitaldb_local/bp_readings_r2.parquet` | `read_parquet(col_select = )` | caseid、src、sec、val |
| 最终队列（1,363 例） | `vitaldb_local/cohort_r2_ids.csv` | `fread(select = )` | caseid、grp、cohort |
| 模块 M 的逐例结果（B 部分的核对） | `…/u42-J1/…/M_VDB_cases.csv` | `fread(select = )` | 同 1.1 |
| 白名单定义 | `U3_whitelist.R`（只定义 DX_WL、OP_WL 等常量，不读文件） | `source()` | — |

### 1.4 不调用的冻结函数及其原因

- **`uc0b3_candidates()`、`uc0_candidates()`：**读 `patient_information` 时用 `UC0_INFO_COLS`，其中含 HOSP_ADMSN_TIME，属于结局字段名单。所以改读 1.1 所列的 r3 候选文件（即这个函数在 C0b3 中的输出），病例信息按 1.1 的列另读。
- **`uc0_windows()`：**要用 HOSP_ADMSN_TIME 一列（只解析为入院时间 `adm`，用于 C0b3 的择期判断，不影响时间窗）。
  - U67 仍调用它，好让时间窗与原流程相同；
  - 但不读这一列，而是传入 IN_OR_DTTM 的副本作占位（冻结的 `parse_dt` 遇到全为缺失的列会停止）；
  - 所得的 `adm` 不使用。
- **`raw_C()`、`raw_R0()`、`rd_parts()`：**整表读入 parquet，改用 1.1 的 `col_select` 读法，读入后的处理（两批去重、`prep_bp_rows`）照 `R/UC0b3_exposure.R` 第 36 行与 `R/U28_data.R` 第 31–33 行。
- **`load_C()`、`r0_ids()`：**前者读 `C0b3_confirm_ids.csv` 时不限定列，后者读 `cohort_candidates.csv` 时不限定列。改用 1.1、1.2 的读法。
- **`vdb_main()`：**只读主分析的 1,363 例，B 部分需要 1,372 例，改用 1.3 的读法（列与 `vdb_main()` 相同）。
- **`U3b_vitaldb_cohort_r2.R` 第 26 行：**整表读入 `clinical_data.csv`（含 dis、death_inhosp 等）。改用 1.3 的列；流程中的「排除出院早于手术结束」一步要用 dis（见第 2 节）。
- **不调用的结局函数：**`mover_quantities`、`vdb_quantities`、`r0_outcomes`、`vdb_outcome1`、`04_outcomes_covariates.R`；也不读 `analysis_data.csv`、`C1_*`、`L_*`。

## 2. 人群：在「血压数据合格」这一步被排除的病例（指令第 3 节）

照各队列原有的流程重建这一步之前的病例，只调用冻结的函数：

- **确认队列：**r3 候选（`R/UC0b3_lib.R::uc0b3_candidates` 的输出），用 `uc0_windows()` 取时间窗，用 `bp_metrics(…, carry = 15)` 算指标。合格 = 读数 ≥10 且 `monitored_min / case_min` ≥0.5（`R/UC0b3_exposure.R` 第 56–59 行）。
- **发现队列：**02 的候选，同样用 `uc0_windows()` 与 `bp_metrics()` 重算（`R/UC0b3_exposure.R` 第 40–43 行在 R0 上的核对写法）。
  - 合格标记须与 03 的 `exposure_ioh.csv` 逐台相同（C0b3 已核对过）；
  - 两者不同即停。
- **VitalDB：**`U3b_vitaldb_cohort_r2.R` 主分析人群的流程（第 26–37 行与第 128–145 行）。
  - 依次做：白名单范围、dx 与 opname 为「纳入」、术式组为结直肠、胃、胰腺、排除本队列中有 ≥2 例手术的患者、有 ART_MBP 或 NIBP_MBP 通道。
  - 合格 = 麻醉时间窗内每分钟中位数读数 ≥10 个且覆盖 ≥50%（第 125–131 行；`bp_metrics(…, carry = 15)`）。
  - 原流程中「排除出院早于手术结束（数据错误）」一步要用 dis（结局字段），U67 不读。原流程在这一步排除了 0 例（`output_safe/U29d_vitaldb_flow_check.md`：1,378 → 1,378），所以略去这一步得到的是同一组病例。由下面的人数核对确认。

| 队列 | 这一步之前 | 合格 | 被排除 |
|---|---|---|---|
| 确认队列 | 2,010 台（1,923 人） | 1,776 台（1,732 人） | 234 台 |
| 发现队列 | 823 台（780 人） | 758 台（735 人） | 65 台 |
| VitalDB | 1,372 例 | 1,363 例 | 9 例 |

- **实现检查（不符即停）：**
  - 三个队列各自的「之前 / 合格 / 被排除」与上表相同；
  - 确认队列合格者中属于最终队列的 1,690 台，`case_min`、`n_readings`、`monitored_min`、`coverage`、`bp_source` 与累计分钟（`min_below` = H1）与 `C0b3_confirm_exposure.parquet` 逐台相同（差 <1e-9）；
  - 发现队列 823 台的合格标记与 `exposure_ioh.csv` 逐台相同；
  - VitalDB 的合格病例与 `cohort_r2_ids.csv` 的主分析 1,363 例相同。
- **患者数：**照实际报告被排除病例的患者数。其中另有合格手术并进入最终队列的患者（按 MRN；VitalDB 按 subjectid）也报告。

## 3. 要报告的内容（三个队列分别报告；指令第 4 节）

### A. 被排除的原因（互斥，按顺序归类）

1. 引擎时间窗内没有任何有效读数（`bp_metrics` 没有结果，或有效读数为 0）；
2. 有 1–9 个有效读数；
3. 有 ≥10 个读数，但覆盖率 <50%。

- **另报**被排除病例的以下各项的中位数（IQR）：时间窗长度（`case_min`）、有效读数个数（`n_readings`）、覆盖率（纳入标准的定义 `monitored_min / case_min`，同 S11.9）。
- **另报**有动脉线的比例：同 Table 1 的定义，即 `bp_source` 为有创动脉，要求时间窗内有创读数 ≥10。因为这个定义要求 ≥10 条有创读数，另报时间窗内至少有 1 条有效有创读数的比例，作描述。
- 引擎时间窗无定义的病例（进出手术室与麻醉起止都缺失或顺序颠倒）如果出现，单列一类，不并入上面三类。

### B. 规格近似下的分类：排除对结果的影响

- **人群：**这一步之前的全部病例。
- **方法：**冻结的模块 M 函数，照登记的规格组合计算。只算暴露，不新写引擎逻辑。
  - 调用：`m_readings_mover()` 或 `m_readings_vitaldb()` → `m_tm_mover()` 或 `m_tm_vitaldb()` → `m_windows()` → `m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", FALSE, fl)`。
  - 参数：全分辨率；沿用上限 5 分钟；门槛 >15，另报 ≥15 的敏感性分析。
  - `fl` 与模块 M 相同：MOVER 规格一侧取整到分钟，`fl = TRUE`；VitalDB 为 `FALSE`。
  - 时间界限：MOVER 用冻结的 `info_times()` 所读的四列，与模块 M 相同（`R/U28_m.R`）；VitalDB 用 1.3 的四列。
- **类别：**
  - 明确超标（H > 15）、无法判定（H ≤ 15 < H + U）、明确未超标（H + U ≤ 15）；
  - 规格时间窗没有定义（例如时间窗内没有有效读数）的单列为「无法计算」。
- **动脉线、其他：**动脉线用模块 M 的引擎条件，即 `m_run(…, "eng", "eng", CARRY_ENG, "full")` 的 `art_src`，引擎时间窗内 ≥10 条有效有创记录。最终队列中与模块 M 的 `art` 逐例相同（实现检查）。
- **报告三行：**合格病例、被排除病例、两者合计。
  - 每行写各类别的 n 与百分比，以及「无法判定」与「无法判定 + 无法计算」两个比例；
  - >15 与 ≥15 各一套；
  - 另按动脉线、其他分开报告。
- **实现检查（不符即停）：**最终队列中的病例（1,690、730、1,363）逐例与模块 M 登记结果（u42-d3fix-r1 更正后的版本）相同：
  - `spec_defined` 与「无法计算」；
  - `spec_H`、`spec_U`（差 <1e-9）；
  - `spec_gt_bound` 与 `spec_ge_bound`；
  - `art`。

### C. 被排除与纳入病例的特征

- **队列范围：**只做确认队列与 VitalDB。发现队列已有 S3.2，引用即可，不重做。VitalDB 只有 9 例，只列人数，不算标准化差。
- **比较的两组：**确认队列 234 台被排除的手术，与最终队列 1,690 名患者（Table 1 的人群）。两组的口径不同：被排除组是这一步时的手术，没有再做透析排除和「每人首台」；照 S3.2 的做法，在表注中写明。
- **变量：**Table 1 的非结局行。
  - 年龄、性别、ASA（1–2、3、4–5）；
  - 术式：Gastrointestinal、其中 Colorectal、Urological、Hysterectomy、Exenteration/cytoreduction/HIPEC，用 `uc0b3_category()` 与 `uc0b3_group8()`；
  - 微创入路、手术时长、动脉线；
  - 引擎累计 MAP<65 分钟与 >15 分钟（`bp_metrics` 的 `min_below`，沿用 15 分钟）；
  - 高血压、糖尿病、慢性肾病、贫血。
- **算法：**
  - 被排除组的合并症与年龄、性别、ASA、入路，用确认队列流程中不读结局的冻结协变量函数 `uc0_covariates()`（`R/UC0_lib.R` 第 66–81 行；C0b3 的写法）计算；
  - 纳入组取 `C0b3_confirm_exposure.parquet` 的同名列，即 Table 1 所用的值；
  - 被排除的手术没有有效读数时，动脉线与引擎分钟没有值，照实写非缺失人数；
  - 某个变量算不出时写「not available」，不改用会读结局的脚本。
- **报告：**两组的 n (%) 或中位数 (IQR)，以及标准化差（被排除组减纳入组）。不报 P 值。
  - 连续变量：均值之差除以合并标准差 √[(s₁² + s₂²)/2]；
  - 二分类及分类变量的每一层：比例之差除以 √[(p₁(1 − p₁) + p₂(1 − p₂))/2]（同 S11.9）。
- **实现检查（不符即停）：**纳入组各行的数值与 Table 1 确认队列一列相同（从 `manuscript/manuscript_v16.md` 的 Table 1 读出）。

## 4. 运行、输出与收尾（指令第 5 节）

- **脚本：**
  - `R/U67_run.R`：按队列分进程；`U67_OUT=derived_local/U67/run1 Rscript R/U67_run.R <C|R0|VDB>`，再以 run2 运行；调试用 `dev<k>`。
  - `R/U67_finalize.R`：比较两次运行、写报告。
- **两次独立运行**（`derived_local/U67/run1`、`run2`）：全部输出逐字节相同。各队列一个进程，同时最多 2 个 R 进程，启动前过内存门控。
- **只写汇总 CSV**（各类的人数、比例、分位数），不写逐例结果，不打印逐行数据。
- **输出：**
  - `manuscript/_supp_parts/U67_results_exact.md`：英文精确数版，可直接作为补充材料新的一节。
    - 标题："S11.10 Cases excluded for inadequate blood-pressure data (post hoc)"。
    - 开头一句："Post hoc and descriptive, using exposure data and the non-outcome variables of Table 1 only (plan, public code repository: protocol/U67_plan.md, committed before running; tags u67-plan-r1 and u67-r1; two independent runs byte-identical). No outcome data were read."
    - 第 0 节的读取规则做不到时，按实际情况改写，并写进待决定。
    - 表注写明：「无法计算」不是分类结果；被排除病例的分类只说明它们如果纳入会落在哪一类，不代表它们的真实低血压暴露。
  - `output_safe/U67_results.md`：<11 版；
  - `output_safe/U67_runs_compare.md`。
- **99_verify 新增 V68a–V68d（只追加）：**
  - V68a：三个队列的「之前 / 合格 / 被排除」与第 2 节的表相同；
  - V68b：B 部分中最终队列病例的分类与模块 M 登记结果逐例相同（报告相同的例数）；
  - V68c：B 部分各行类别之和等于该行人数，三行之间相加一致（合格 + 被排除 = 合计；动脉线 + 其他 = 全部）；
  - V68d：U67 的脚本与输出中不出现结局字段名。用 V66d 的整词匹配，名单同 R25 补充 01 第 1 节；附阳性对照：`preop_htn` 应放行，`LOS`、`DISCH_DISP` 应拦截。
- **核对：**跑全部 99_verify，只允许 V28d 不通过。
- **收尾：**
  - 逐个文件提交，打 tag `u67-r1`；
  - bundle：单线程、实际克隆、fsck，最多 5 次；
  - 写 `U67_summary.md` 与 `U67_待决定.md`，summary 中逐个写明读取函数读入了哪些文件和列。

## 5. 偏离记录

`deviations.md` 记一条，在运行之前提交：
- 事后、描述性；
- 只用暴露数据与非结局变量；
- 原因：作者 11-07 的要求；
- 不涉及结局。

## 6. 下一次组装时才做的（这一轮不做）

- 图 1B：在三个「Adequate intraoperative BP data」框旁标出被排除的数目与比例。
- 补充材料：S11.10。
- 正文：一处措辞，等 Claude 看过结果后再定。

## 7. 停下条件（指令第 7 节）

- 第 2 节的人数与流程不符。
- B 部分最终队列病例的分类与模块 M 登记结果不符。
- 读取任何文件时无法在读入时限定列，或者会读入结局字段。
- 两次运行不是逐字节相同。
- 99_verify 中 V28d 以外的项目不通过（新检查项第一次不通过、照 R23b 第 4 条处理的除外）。
