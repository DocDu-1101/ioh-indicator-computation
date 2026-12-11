# U41 计划：算法验收（合成测例）与 U35 按患者重抽样（事后的方法核查）

2026-10-28，Claude Code 按指令 `manuscript/v4_input/U41_算法验收与U35按患者重抽样_给ClaudeCode的指令.md`（MD5 84def27bf693efdca257ce352ac70ffe）写。本计划在运行任何 U41 代码之前提交；方法、参数与种子运行后不改。两项都**不用任何结局数据**，不改任何冻结的代码和已有结果，不改稿件。两项都是看过全部登记结果与 U35 结果之后的事后方法核查，运行后在 deviations.md 记一笔。

## A. 算法验收：用冻结函数跑合成测例

### A.1 输入

- `manuscript/v4_input/U41_testcases.zip`（MD5 29e91449221edd584ef4d6465092091f），解压到 `manuscript/v4_input/U41_testcases/`：`cases.csv`（20 个合成病例，MD5 80719a3a…）、`readings.csv`（399 条读数，MD5 003af12b…）、`TASK_README.md`（MD5 0fe88191…），与 `U41_MD5.txt` 相同。全部是合成数据。

### A.2 冻结的函数（HEAD 与 tag 逐字节相同，直接 source；不 checkout）

| 文件 | tag | MD5（HEAD = tag） |
|---|---|---|
| `R_exposure_engine.R`（`bp_metrics`、`prep_bp_rows`） | `c0b-exposure-r3`（v3-prereal-freeze-r2 中相同） | 4296304458e32cf478348f0e40d18087 |
| `R/U28_lib_m.R`（模块 M） | `v3-prereal-freeze-r2` | 3df96a4441196238fc408dff7fd81438 |
| `U_moduleA_engine.R`（`readings_to_iv`、`window_medians`，模块 M 的依赖） | `v3-prereal-freeze-r2` | 3dd8e49ad0a0092396683158807cd6b3 |
| `config.R`（`parse_dt`，`prep_bp_rows` 的依赖） | `v3-prereal-freeze-r2` | 3f3062ed9fdcf64b75d80a29684b69c3 |

运行时脚本再核对一次这些 MD5，不同即停止。

### A.3 适配脚本 `R/U41_acceptance_run.R`：只做格式转换、调用冻结函数、收集输出

格式转换（不改变任何数值）：
1. 读数 → MOVER 流程表行：`LOG_ID` = `case_id`；`FLO_DISPLAY_NAME` = `MAP-ART A-line`（`ART`）或 `NIBP - MAP`（`NIBP`），即真实 MOVER 数据中两个直接 MAP 的名称（output_safe/03_exposure_summary.txt），`prep_bp_rows` 由名称判定直接 MAP 与来源；`MEAS_VALUE` = `map`；`RECORDED_TIME` = `time`（`parse_dt` 识别 `%Y-%m-%d %H:%M:%OS`）。然后调用 `m_readings_mover`（第 1 步：`prep_bp_rows` + 20–200 mmHg）。
2. 病例时间 → `parse_dt` → `m_tm_mover(case_id, in_room, out_room, anes_start, anes_end)`；空格为缺失。规格时间窗 `m_windows(rd, tm)`。
3. 引擎一侧的输入与 `R/U28_m.R`、`tests/test_U28_pipeline.R` 的写法相同：`bp_metrics(rd 转为 t = POSIXct、source = 有创动脉／无创袖带, 窗口 = tm 的 eng_ws–eng_we, carry = 15)`，其余参数用默认值（`art_min = 10`、`mode = "case"`、伪差 20–200）。
4. 动脉线条件（`art_line`）：与 `R/U28_m.R` 相同，取 `bp_metrics` 的 `bp_source == "有创动脉"`（引擎时间窗内有创记录 ≥10 条）。`bp_metrics` 不输出的病例（窗口内没有有效读数）记为 `FALSE`，在 notes 中注明。

各实现方式（MOVER：规格一侧 `floor_min = TRUE`，与 `R/U28_m.R` 对人群 R0、C 相同）：

| impl | 调用 | 病例 |
|---|---|---|
| `ENG` | `bp_metrics(…, carry = 15)` | 全部 |
| `SPEC` | `m_run(rd, W, "spec", "spec", 5, "full", FALSE, TRUE)` | 全部 |
| `SPEC_ORD2` | `m_run(rd, W, "spec", "spec", 5, "full", TRUE, TRUE)` | 全部 |
| `F_<src>_<cf>_<res>`（8 种） | `m_run(rda, Wa, "spec", src_rule, cf, res, FALSE, TRUE)`；`inv` → `"eng"`，`hi` → `"spec"`；`full` → `"full"`，`med0` → `"0"`（与 `m_population` 相同） | 动脉线病例 |
| `SPEC_med_s1`–`s4` | `m_run(rda, Wa, "spec", "spec", 5, k, FALSE, TRUE)`，k = 1–4 | 动脉线病例 |

`rda`、`Wa` = 动脉线病例的读数与时间窗（与 `m_population` 相同）。

各列：
- `W_min`：模块 M 取 `m_count` 输出的 `dur`；`ENG` 取 `m_tm_mover` 的引擎时间窗长度 (eng_we − eng_ws)/60。
- `H_min`：模块 M 取 `H`；`ENG` 取 `min_below`。
- `U_min`：模块 M 取 `U`；`ENG` 由冻结输出算 W − `monitored_min`（notes 注明 derived）。
- `NH_min`：模块 M 用覆盖时间 `cov`：`cov − H`；`ENG` 用 `monitored_min − min_below`（覆盖时间的输出）。
- flag 与 class：按 TASK_README 由 H、U 计算；另与 `m_count` 自己的 `gt`、`ge`、`gt_bound`、`ge_bound` 核对（自检）。
- 冻结函数不给出结果的行（例如规格时间窗无定义；`bp_metrics` 不输出的病例）：数值写 `NA`，notes 写原因。
- 分钟保留 2 位小数。

时间段（`traces.csv`）只来自冻结函数自己的中间结果，只做格式转换：
- 模块 M：`m_run` 内部调用 `m_count(S, win)`；把全局的 `m_count`、`m_d3`、`m_points` 各包一层，只把参数或返回值另存一份后原样调用冻结函数（计算不变）。时间段 = `S$seg` 的 [a, b) 与取值 v；时间窗内没有被区段覆盖的部分为 `U`。
- `ENG`：`bp_metrics` 只返回每台的合计。用 R 的 `trace()` 在它最后一步之前插入一句「把中间表 b（每个读数的 t、t_stop、map、source）另存一份」，计算不变；时间段 = 每个读数的 [t, t_stop)（长度为 0 的去掉），时间窗内其余部分为 `U`。
- `origin`：冻结函数没有记录每段取值的来源。按数值反查（只是标签，不影响任何分钟）：区段起点所在的五分钟中位数区间取值等于 v → `MED`；该来源在区段起点或之前最近的一个点取值等于 v → `ART` 或 `NIBP`；多个都符合时全部列出，用 `|` 连接；都不符合写 `?`。
- 相邻且状态、取值、来源都相同的区段合并。

### A.4 输出与自检

- `output_safe/U41_program_results.csv`、`output_safe/U41_program_traces.csv`（格式按 TASK_README）、`output_safe/U41_acceptance_run.md`（各实现方式的函数与参数、格式转换、NA 行及原因、自检、冻结文件 MD5、A.5 的元数据）。
- 自检：每行 W = H + NH + U（差 <1e-9 分钟）；时间段恰好铺满时间窗，各状态的时长之和等于 results 中的 W、H、NH、U；flag 与 class 与 `m_count` 自己的判定相同；`ENG` 的 H 与模块 M 引擎组合（`m_run(rd, W, "eng", "eng", 15, "full", FALSE, FALSE)`）逐台相同（`m_population` 中的同一核对）。自检不通过只报告，不改脚本去绕开。
- 用两个独立的 R 进程各跑一遍（输出到 `output_safe/U41_runs/A_run1`、`A_run2`），全部输出逐字节相同后，把第 1 次的结果复制为上面的正式文件名。
- 不根据测例的 `tests` 描述推测「应该」得到什么；程序给出什么就报告什么。发现冻结函数可能有错时照实记录，写进 `manuscript/v4_input/U41_待决定.md`，不改冻结函数，也不改适配脚本去绕开。

### A.5 元数据（只报文件名、哈希与提交信息）

- `protocol/registration/v3_frozen_analysis_code.zip`：SHA-256（应为 c2e036a6…18c8）；文件清单；其中的 `R/U28_lib_m.R`、`R_exposure_engine.R`（另加 `U_moduleA_engine.R`、`config.R`）与实际 source 的文件是否逐字节相同。
- `protocol/U28_implementation_choices.md`：MD5；首次提交与最后一次修改提交的哈希与时间；是否在 OSF 登记的附件中（登记记录：云端 `D_方案与登记/OSF登记记录_补充方案v3.0.md`；另看它是否在冻结代码包中、SHA-256 是否与附录 E 相同）。
- 打 tag `u41-acceptance-r1`。

## B. U35 按患者整群自助法

### B.1 输入与点估计

- `derived_local/U35/run1`（tag `u35-r1`；`R/U35_finalize.R`、`R/U35_run.R` 与 tag 相同，MD5 4bdcc20b…、14292a91…）。只用每台手术在六种实现方式下的三态分类（`m<k>_gt_bound`）与患者编号（`pid`）；不重算暴露。患者编号只在内存中用于分组，不写进任何输出。
- 分析人群：与 `R/U35_finalize.R` 第 20–36 行完全相同（读 `<库>_pop.csv` 与 `c_*.csv`，按同样顺序排除），MOVER 49,956 台、VitalDB 3,544 台。
- **点估计必须先通过：**用 U35 的同一组公式（`wil`、`newc_paired`、`newc_indep`）与同一套格式重建表 B（两库各 6 行）与表 C（6 行加范围行），与精确数版 `manuscript/_supp_parts/U35_results_exact.md` 中对应各行**逐字相同**。不同就停止，写进待决定。

### B.2 自助法（运行前定好，运行后不改）

- 次数 B = 2,000；`set.seed(20261028)` 只设一次（R 默认的 Mersenne-Twister，抽样方式 Rejection）。
- 每一轮依次：MOVER `cnt = tabulate(sample.int(P, P, replace = TRUE), P)`，然后 VitalDB 同样一次。P = 该库分析人群的患者数；患者按编号排序（`order(method = "radix")`，与区域设置无关）后编号 1…P。
- 每台手术的权重 = 它所属患者在这一轮被抽中的次数（带入被抽中患者的全部手术）。同一轮中六种实现方式用同一组权重。
- 每个比例 = Σ 权重 × 指示 / Σ 权重（仍按手术计，不改为各患者比例的平均）。
- 实现方式之间的差在同一轮内计算；两库之差（表 C）由同一轮编号的两库结果相减。
- 区间：2,000 个值的 2.5% 与 97.5% 分位数（`quantile(type = 7)`，与冻结的 `boot_net` 相同）。报告的点估计一律来自原样本。

### B.3 报告的量（每个量：点估计、原区间、患者整群区间、整群区间宽度 ÷ 原区间宽度）

- 表 B（两库各自）：六种实现方式的 pass rate（flagged proportion = 100 − pass rate）、flagged regardless、indeterminate、not flagged regardless 的比例；第 2–6 种与第 1 种的 pass rate 之差（同 U35 表 B）。
- 表 C：各实现方式的 pass rate，MOVER − VitalDB。
- 正文引用的量：indeterminate 在 5 分钟（第 1 种）与 15 分钟（第 6 种）沿用上限下的比例与两者之差（MOVER、VitalDB）；VitalDB 聚合前（第 1 种）与聚合后（第 5 种，五分钟中位数）的 indeterminate 比例与两者之差。
- 原区间：比例用 Wilson（U35 报告了 pass rate 与 not flagged regardless；flagged regardless 与 indeterminate 的 Wilson 区间 U35 没有报告，用同一公式计算并注明）；配对差用 Newcombe 方法 10（pass rate 之差同 U35；indeterminate 之差 U35 没有报告，用同一公式计算并注明）；两库之差用 Newcombe 混合得分法（同 U35）。
- 一句话：有没有哪个差的区间由不含 0 变为含 0，或者反过来。区间是否变宽、结论是否改变都不是验收条件，照实报告。

### B.4 输出

- `output_safe/U41b_U35_cluster_bootstrap.md`（只有汇总；计数 1–10 显示为 <11）。两个独立 R 进程各跑一遍（`output_safe/U41_runs/B_run1`、`B_run2`），逐字节相同后复制为正式文件名。
- 打 tag `u41b-cluster-r1`。

## C. 回报

- `manuscript/v4_input/U41_summary.md`、`manuscript/v4_input/U41_待决定.md`（没有就写「无」）；deviations.md 记一笔。commit 并打上述两个 tag，然后停下（之后做 U40）。不改稿件。
