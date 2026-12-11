# U68 计划：核心算法与统计代码的手工核对（合成测例；不读任何真实数据）

Claude Code，2026-11-07。在编写比较代码之前提交，tag `u68-plan-r1`。

**依据：**`manuscript/v4_input/U68_核心算法与统计代码的手工核对_给ClaudeCode的指令_20261107.md`（MD5 3b9084787000ccb2b3e4322f9daf0eba）。本计划照抄指令第 4–8 节，另写明照代码查到的函数、行号、参数与格式转换。与指令有出入时以指令为准，并记入 `U68_待决定.md`。

- **执行顺序：**U67 已完成、提交并打 tag（`u67-r1` = 625a6b5；bundle 已核对；监督 11-07 已核对通过）。
- **输入：**`manuscript/v4_input/U68_cases.zip`（MD5 2cf385e4c3500efbc3f7daf65c3fca6c）解压到 `manuscript/v4_input/U68_cases/`（10 个文件）。写适配脚本时只看 `README_U68_cases.md` 与指令，不看各 csv 的内容；调试时只看列名与行数。
- **封存：**`U68_expected_sealed.zip`（MD5 1949fd8544c879c3e8cbd0037e16b305）在程序结果提交并打 tag `u68-program-r1` 之前不解压、不打开，只核对 MD5。

## 0. 性质与规则

- **性质：**事后的方法核查，不是新的分析。A–C 部分只读本轮的合成文件，不读任何真实数据，不设置真实模式口令。
- **不改的：**冻结代码、已有结果、稿件都不改；登记结果仍以 `v3-real-r1` 及 U42 更正后的版本为准。
- **冻结代码：**只用 `source()` 调用；新代码写在 `R/U68_run_A.R`、`R/U68_run_B.R`、`R/U68_run_C.R`、`R/U68_compare.R`、`R/U68_figure_data.R` 中。
- **每个 A–C 脚本开头都检查**，结果写进运行日志：
  - 所有输入路径都在 `manuscript/v4_input/U68_cases/` 之下，否则停止。读文件只经由一个检查路径的函数；冻结函数自己会读文件的，不调用，或只取不读文件的语句（见第 1.2 节）。
  - `Sys.getenv("U_REAL_OUTCOME")` 为空，否则停止。
- **格式转换：**适配脚本只做格式转换（列名、字段名、时间格式、因子编码），不改变任何数值。每一处写进本计划与报告。
- **程序给出什么就报告什么，**不推测「应该」得到什么。程序与期望值不符本身不是停下条件；不改代码、不改期望值、不重跑去「对上」。

## 1. 冻结文件与调用方式

### 1.1 source 的文件（HEAD 与所用 tag 逐字节相同；运行时再核对 MD5，不同即停止）

| 文件 | 所用 tag | MD5 |
|---|---|---|
| `config.R`（`parse_dt`） | v3-prereal-freeze-r2 | 3f3062ed9fdcf64b75d80a29684b69c3 |
| `U_moduleA_engine.R`（模块 M 的依赖） | v3-prereal-freeze-r2 | 3dd8e49ad0a0092396683158807cd6b3 |
| `R_exposure_engine.R`（`bp_metrics` 第 14 行，`prep_bp_rows` 第 46 行） | c0b-exposure-r3 | 4296304458e32cf478348f0e40d18087 |
| `R/U28_lib_m.R`（模块 M，U42 更正后） | u42-d3fix-r1 | 1afd9ab155700547bf5fc313752710ca |
| `R/U28_lib_c1.R`（C1） | v3-prereal-freeze-r2 | 0d3049c7553d297bb2eebdac72e2962d |
| `R/U28_lib_l.R`（L） | v3-prereal-freeze-r2 | 3289401280aacdfe24c465d21c253784 |
| `R/U28_data.R`（只取 `mover_quantities` 函数体中的推导语句，见 1.2） | v3-prereal-freeze-r2 | 28ed836319211036edb621d3029b10ef |
| `R/UC0_lib.R`、`R/UC0b_lib.R`、`R/UC0b2_lib.R`、`R/UC0b3_lib.R`（协变量） | c0b-exposure-r3 | 5b295314…、f0d4727d…、1705116a…、506e4c4a… |
| `R/U33_run.R`（只取 G2 的常数与函数定义：第 22、29–30、33–40 行；不 source 整个文件，因为它随后读真实数据） | u33-r1 | 105e431c06524a6b740cec264e3208c1 |

### 1.2 会读真实文件的冻结函数：不调用，只取其中不读文件的语句（写进待决定，由 Claude 判断）

以下冻结函数在函数体里直接读真实文件，或要经过真实结果文件。U68 不调用这些函数本身，也不替换它们读文件的路径。做法是：从函数体中按语句取出读文件之后的推导语句，在合成数据上原样执行，函数文件本身不改。脚本断言跳过的语句确实是读文件的语句，并把跳过与执行的语句原文写进报告。

- **`mover_quantities()`（`R/U28_data.R` 第 42–50 行）：**
  - 跳过：第 1 条语句（读病例信息文件），以及 `reop_pairs()` 与 `h2c_keep()` 两条（读真实的手术配对）。
  - 执行：解析出手术室与出院时间（第 45 行）；术后小时、负值为缺失（第 46 行）；院内死亡、去向与回手术室（第 48–49 行，此时配对表为空）；按 ids 排序（第 50 行）。
  - 回手术室随后用合成输入的 `o3_given`（B1）或 `o3`（C）代替。这是指令的规定（「O3 用输入中的 o3_given」），属于格式转换。
- **`uc0_read_dx()`（`R/UC0_lib.R` 第 43–47 行）：**
  - 跳过：`find_file`、表头与 `fread` 三条。
  - 改为：用检查路径的函数读合成诊断表，列为 log_id 或 mrn、diagnosis_code、dx_name，`colClasses = "character"`，`na.strings` 同 config.R 的 `NA_STRINGS`。
  - 执行：其后的语句（列名小写、code、nm）。
- **`uc0_covariates()`（第 66–81 行）：**
  - 跳过：读两张诊断表的两条（用上一条得到的合成表）。
  - 执行：其余语句，即诊断定义的循环（`UC0_DX_DEF`：dx_esrd、dx_htn、dx_dm、dx_ckd、dx_hf、dx_anemia）、消化道肿瘤、ASA 与三组、入路、术式因子。
  - 女性一条也跳过：合成输入没有 SEX，指令也不要求。
- **`uc0b3_any_malignancy()`（`R/UC0b3_lib.R` 第 48–54 行）：**同样跳过读诊断表的两条，执行其余语句（`UC0B_ANY_ICD`、`UC0B_ANY_NAME`、`UC0B3_ANY_EXCL`）。
- **`r0_ref_load()`（`R/U28_lib_c1.R` 第 30–40 行）：**读真实结果文件 `U26_results.rds`，不调用。
  - C1 的相容性比值改用同一文件中的方案常量表 `R0_REF`（第 22–25 行：OR 两位小数、SE 四位小数），log OR = log(or)；
  - 报告中写明这与管线所用的全精度值不同；全精度值要读真实结果文件，不在本轮读取范围之内。
- **`uc0_windows()`（第 83–91 行）：**要解析入院时间一列，合成输入没有，不调用。病例时长改用冻结的 `m_tm_mover()` 的引擎时间窗（进出手术室，缺失时麻醉起止；定义同 `uc0_windows`）。log 时长 = log(病例时长)，同 `R/UC0b3_exposure.R` 第 67 行。

### 1.3 不出现在 A–C 脚本中的名字（V69b 的名单）

- **路径：**`derived_local/`（`derived_local/U68/` 除外）、`vitaldb_local`、`C:/vitaldb`。
- **文件名或对象名：**
  - `patient_information`、`patient_visit`、`patient_history`、`patient_labs`、`patient_medications`、`patient_post_op`；
  - `flow_bp_parts`、`uc0b_bp_parts`、`uc0b2_bp_parts`、`clinical_data`、`bp_readings_r2`、`trks_raw`；
  - `EPIC_MRN_PAT_ID`、`U26_results`、`U29_real`、`exposure_ioh`、`analysis_data`、`C0b3_confirm`；
  - `find_file(`、`VITALDB_DIR`、`DATA_DIR`、`LOCAL_DIR`。
- **口令：**`U_REAL_OUTCOME` 只出现在「检查为空」的一行中，不设置。

## 2. A 部分：暴露算法（`R/U68_run_A.R`；指令第 4 节）

沿用 `R/U41_acceptance_run.R` 第 A.3 节的适配方式，新写脚本，不改 U41 的文件。

**格式转换（MOVER）：**
- **直接 MAP 的读数：**转成流程表行。
  - `LOG_ID` = case_id；
  - `FLO_DISPLAY_NAME` = `MAP-ART A-line`（ART）或 `NIBP - MAP`（NIBP），即真实 MOVER 中两个直接 MAP 的名称（`output_safe/03_exposure_summary.txt` 第 13、18 行）；
  - `MEAS_VALUE` = map；`RECORDED_TIME` = time。
- **收缩压/舒张压读数**（`map` 为空、`sbp`/`dbp` 有值；H04、H15）：
  - `FLO_DISPLAY_NAME` = `BP-ART A-line`（ART）或 `NIBP`（NIBP），即真实 MOVER 中成对记录的名称（同上，第 12、17 行）；
  - `MEAS_VALUE` = `<sbp>/<dbp>`：`prep_bp_rows` 第 52–56 行按「收缩压/舒张压」解析，收缩压 > 舒张压时 MAP = (收缩压 + 2 × 舒张压)/3。
- **同一时刻的两条记录**（H03、H04）都保留。
- **病例时间：**`parse_dt`（`%Y-%m-%d %H:%M:%OS`，UTC 读入，只用作钟面时间）；空格为缺失。

**调用与实现方式**（MOVER 规格一侧 `floor_min = TRUE`，同 `R/U28_m.R`）：

| impl | 调用 | 病例 |
|---|---|---|
| `ENG` | `bp_metrics(bp, win, carry = 15)`，其余为默认值；`win` = `m_tm_mover` 的引擎时间窗；读数为 `m_readings_mover` 的结果转为 POSIXct（同 U41） | 全部 |
| `SPEC` | `m_run(rd, W, "spec", "spec", 5, "full", FALSE, TRUE)` | 全部 MOVER 病例 |
| `SPEC_ORD2` | `m_run(rd, W, "spec", "spec", 5, "full", TRUE, TRUE)` | 同上 |
| `SPEC_CF15` | `m_run(rd, W, "spec", "spec", 15, "full", FALSE, TRUE)`（U35 的第 6 种实现） | 同上 |
| `F_inv_5_full`、`F_inv_15_full` | `m_run(rda, Wa, "spec", "eng", 5 或 15, "full", FALSE, TRUE)` | 动脉线病例 |
| `F_hi_5_med0` | `m_run(rda, Wa, "spec", "spec", 5, "0", FALSE, TRUE)` | 动脉线病例 |
| `SPEC_G2` | U33 的 G2：`g2_bad(raw)` 剔除成对行收缩压 − 舒张压 <5 的整个读数 → `m_readings_mover_g2`（MAP <10 剔除、不设上限）→ `m_windows` → `m_run(…, "spec", "spec", 5, "full", FALSE, TRUE)`；同 `R/U33_run.R` 第 64 行 | 只算 H15 |

- **动脉线：**`art_line` = `bp_metrics` 的 `bp_source == "有创动脉"`（同 U41）；`rda`、`Wa` 为动脉线病例的读数与时间窗。
- **VitalDB（V01）：**
  - 格式转换：src `ART` → `art`、`NIBP` → `nibp`（`bp_readings_r2.parquet` 中的写法）；
  - 调用：`m_readings_vitaldb()` → `m_tm_vitaldb(caseid, casestart, caseend, anestart, aneend)` → `m_windows()` → `m_run(…, fl = FALSE)`，算 SPEC、SPEC_ORD2；
  - ENG 用 v1.1 的写法（`R/U28_m.R` 第 19–21 行）：`bp_metrics` 作用于每分钟中位数序列，窗口为 anestart–aneend，carry = 15。
- **纳入标准：**
  - MOVER：`bp_metrics(prep_bp_rows 的结果, 引擎时间窗, 15)`，再照抄 `R/UC0b3_exposure.R` 第 59 行原式：`coverage := monitored_min / case_min`；`adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE`。其中 case_min = 引擎时间窗长度。
  - VitalDB：照抄 `U3b_vitaldb_cohort_r2.R` 第 107–115 行的写法（指令写第 125–131 行；当前文件中这段代码在第 107–115 行）：
    - 每分钟中位数 `rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]`；
    - `bp_metrics(…, carry = 15)`；
    - `coverage = monitored_min / win_min`、`adequate = n_readings >= 10 & monitored_min / win_min >= 0.5`。
- **输出：**
  - `U68_program_exposure.csv`：列同 U41 的 results.csv，分钟 2 位小数；
  - `U68_program_traces.csv`：同 U41 的 traces.csv；
  - `U68_program_eligibility.csv`：case_id、n_readings、monitored_min、case_min、coverage、adequate、bp_source。
- **自检（同 U41 第 A.4 节；不通过只报告，不绕开）：**
  - W = H + NH + U；
  - 时间段恰好铺满时间窗；
  - `ENG` 与模块 M 引擎组合（`m_run(rd, W, "eng", "eng", 15, "full", FALSE, FALSE)`）逐例相同。
- **调用不了的**（例如不改代码就表示不了的输入）记为「未运行」，写明原因。

## 3. B 部分：结局与协变量的推导（`R/U68_run_B.R`；指令第 5 节）

- **B1 结局**（`outcome_patients.csv`）：
  - 格式转换：pid → `LOG_ID`；procedure_group `colorectal` → `结直肠`、`hysterectomy` → `子宫切除`（G8 的写法）；空格为缺失。
  - `mover_quantities` 的推导语句（1.2）给出术后小时、院内死亡、去向；回手术室 = `o3_given`。
  - 然后调用冻结的 `c_outcomes(Q, g8)`（`R/U28_lib_c1.R` 第 44–52 行；75 百分位为第 9 行的 `LOS_P = 0.75`、`type = 7`）得到 O1、O2、O3、O4、各组 P75 与计数。
  - 不经过 `u28_mode()` 的入口，不打乱。
- **B2 协变量**（`covariate_*.csv`）：
  - 术式：`uc0b3_category()` 给出 proc_group（`R/UC0b3_lib.R` 第 11–20 行）；
  - 高血压、糖尿病、慢性肾病、贫血（另报透析/终末期肾病与心衰）、ASA 三组、入路：`uc0_covariates()` 的推导语句（1.2）；
  - 任何恶性肿瘤：`uc0b3_any_malignancy()` 的推导语句（neo_any3）；
  - 病例时长：`m_tm_mover()` 的引擎时间窗长度；log 时长 = log(病例时长)。
  - 算不出的写「未运行」并说明，不改用会读结局的脚本。
- **输出：**`U68_program_outcomes.csv`、`U68_program_covariates.csv`。

## 4. C 部分：统计函数（`R/U68_run_C.R`；指令第 6 节）

**输入：**`synthetic_stats_input.csv`（1,500 人）。格式转换：
- `LOG_ID` = id；`age`、`female`、`mis`、`in_n4` 原样；`asa3` = asa（`1-2`、`3`、`4-5`）。
- g8 英文 → G8 中文：colorectal 结直肠、upper_gi 上消化道、hpb 肝胆胰、cystectomy 膀胱切除、nephrectomy 肾或肾输尿管切除、prostatectomy 前列腺切除、hysterectomy 子宫切除、exenteration 廓清/减灭/HIPEC。四大组由冻结的 `BIG4_OF` 映射。
- `log_dur` = log(case_min)。
- `dx_htn`、`dx_dm`、`dx_ckd`、`dx_anemia` = htn、dm、ckd、anemia；`neo_any3` = malig；`nonelective` 原样。
- `H1` = minutes；规格分钟 = spec_minutes。
- 结局量：
  - 术后小时 = stay_h（空为缺失）；
  - 院内死亡与去向由 `mover_quantities` 的推导语句（1.2）从 disch_disp 得出；
  - 回手术室 = o3（空为缺失）。
- 合成输入没有动脉线一列（只用于 C1 的次要分析 4，指令不要求）：`art` 设为缺失。如果冻结函数因此报错，按第 0 节记为「未运行」。

**C1（不经过真实或遮蔽运行的入口）：**
- 调用：
  - `DS <- c_design(d, check_counts = FALSE)`：合成数据的八组人数不等于登记的人数，所以不核对人数；
  - `oc <- c_outcomes(Q, d$g8)`；
  - `r <- c1_analyze(DS, oc$Y, specH = spec_minutes, firth_fun = est_firth, boot = TRUE, r0ref = R0_REF 的 log OR 与 SE)`（第 147–213 行）；
  - CH2 的似然比统计量另由冻结的 `fit_ch2()`（第 108–111 行）对同样输入给出，`c1_analyze` 的结果表不含它。
- 报告：
  - 事件数与协变量集；
  - CH1、CH2（模型 a、b 的似然比检验，分钟系数的 Wald CI）、CH3a、CH3b（按事件数跳过时的探索性 Firth 估计）、O4；
  - 门槛与 Holm 的判定；
  - AIC 比较（点值与自助法）；
  - E 值；
  - 次要分析 5、7；
  - 相容性比值（报告所用的发现队列 log OR 与 SE）。

**L（`R/U28_lib_l.R`）：**
- 主对比：参照 `minutes > 15`，比较 `spec_minutes > 15`；`grp <- l_group(ref, comp)`；
- `l_adjusted(grp, DS$Xc, O1, NBOOT, SEED_BOOT)` 与 `l_flag_or(ref, comp, DS$Xc, O1, NBOOT, SEED_BOOT + 1L)`（同 `l_population`）；
- 报告四组的人数与事件数、标准化风险、报告规则的判定、两个标记的 OR 及其比值、自助法 CI。

**输出：**`U68_program_stats.json`。键名尽量与参数名一致，每个数值写明来源（函数与对象）；数值全精度（`jsonlite::toJSON(digits = NA)`）。

## 5. 运行与提交（指令第 7 节）

1. A、B、C 三部分各用两个独立的 R 进程跑两遍（`derived_local/U68/run1`、`run2`），全部输出逐字节相同。调试运行用 `derived_local/U68/dev<k>`。每次运行写日志，含「输入路径检查通过」「U_REAL_OUTCOME 为空」两行与冻结文件的 MD5 表。
2. 第 1 次的输出复制到 `output_safe/U68/`。这些是合成数据的结果，不做小格子处理。
3. 提交脚本与输出，打 tag `u68-program-r1`。
4. 此后才核对并解压 `U68_expected_sealed.zip`，解压到新目录 `manuscript/v4_input/U68_expected/`。

## 6. 比较（`R/U68_compare.R`；指令第 8 节；在 tag `u68-program-r1` 之后编写和首次提交）

- **容差：**同指令第 8 节的表。
- **每一处不符写进 `output_safe/U68_comparison.md`：**期望值、程序值、该病例的时间段、冻结代码中对应的行，以及初步归类：(a) 期望值算错；(b) 程序与文字规则不符；(c) 文字规则没有写到的细节。
- **另报：**`U68_comparison_rows.csv`，各部分的总行数、相同数、不符数、未运行数。
- **不改任何代码，不改期望值，不重跑去「对上」，**由 Claude 逐条裁定。

## 7. D 部分：图中数值的导出（`R/U68_figure_data.R`；指令第 9 节）

- 导出图 1–4（`manuscript/figures_v16/`；图 1、2、4 与 figures_v10 相同）各自画出的数值，写成 CSV，放在 `manuscript/_supp_parts/U68_figure_data/`。
- 从画图时所用的对象或文件读取，不重新计算。每个文件注明来源：脚本、行号、输入文件与它的 MD5。
- 这一部分只读汇总输出，不读逐行数据。它不受 A–C 的「只读合成文件」限制，但不读任何逐行数据。

## 8. 99_verify 新增 V69a–V69e（只追加；指令第 10 节）

- V69a：`U68_expected_sealed.zip` 的 MD5 与第 0 节相同；比较脚本的首次提交晚于 tag `u68-program-r1`。
- V69b：U68 的 A–C 脚本中不出现第 1.3 节的名字；每个运行日志中有「输入路径检查通过」「U_REAL_OUTCOME 为空」两行。
- V69c：A–C 两次运行的全部输出逐字节相同。
- V69d：比较表的行数等于期望值表的行数，每行都有「相同」「不符」或「未运行」，不符的行都有归类。
- V69e：`U68_figure_data/` 中每个文件都注明了来源，且所注输入文件的 MD5 与当前文件相同。
- 跑全部 99_verify：只允许 V28d 不通过（V69 各项第一次不通过的，照 R23b 第 4 条处理）。

## 9. 停下条件（指令第 11 节）

- 某个脚本要读真实数据，或要设置真实模式口令。
- 要改冻结代码才能调用。
- 两次运行不是逐字节相同。
- 99_verify 中 V28d 以外的旧检查项不通过。

## 10. 收尾

- 逐个文件提交，打 tag `u68-r1`；bundle（单线程、实际克隆、fsck，最多 5 次）。
- 写 `U68_summary.md` 与 `U68_待决定.md`：每部分的行数、相同数、不符数、未运行数；每一处不符的一句话说明；source 的冻结文件及其 MD5。
- 稿件不改。
