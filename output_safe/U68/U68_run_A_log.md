# U68 A：暴露算法——冻结函数对合成测例的程序结果（运行日志与报告）

计划 `protocol/U68_plan.md` 第 2 节（tag u68-plan-r1）。输入为合成数据 `manuscript/v4_input/U68_cases/`。程序给出什么就报告什么；与期望值的比较在 tag u68-program-r1 之后另做。

## 0. 运行前的检查

- U_REAL_OUTCOME 为空
- 输入路径检查通过：4 个输入文件（cases.csv、readings.csv、vitaldb_cases.csv、vitaldb_readings.csv）都在 `manuscript/v4_input/U68_cases/` 之下；全部经由 rin() 读入

## 1. 冻结文件（运行时核对 MD5，并与 tag 比较）

| 文件 | tag | 用法 | MD5（HEAD） | 与 tag 逐字节相同 |
|---|---|---|---|---|
| `config.R` | v3-prereal-freeze-r2 | source（parse_dt） | 3f3062ed9fdcf64b75d80a29684b69c3 | 是 |
| `U_moduleA_engine.R` | v3-prereal-freeze-r2 | source（readings_to_iv、window_medians） | 3dd8e49ad0a0092396683158807cd6b3 | 是 |
| `R_exposure_engine.R` | c0b-exposure-r3 | source（bp_metrics、prep_bp_rows） | 4296304458e32cf478348f0e40d18087 | 是 |
| `R/U28_lib_m.R` | u42-d3fix-r1 | source（模块 M，U42 更正后） | 1afd9ab155700547bf5fc313752710ca | 是 |
| `R/U33_run.R` | u33-r1 | 只取第 22、29–30、33–40 行（G2 的常数与函数） | 105e431c06524a6b740cec264e3208c1 | 是 |
| `R/UC0b3_exposure.R` | c0b-exposure-r3 | 只取第 59 行（纳入标准原式） | 77b9b0a19a88dabe280069b4ba96e005 | 是 |
| `U3b_vitaldb_cohort_r2.R` | c0b-exposure-r3 | 只取第 107–112、114–115 行（VitalDB 纳入标准原式） | 1e078e77a7ba95dd36d3636e985d7623 | 是 |

## 2. 各实现方式调用的函数与参数

| 人群 | impl | 调用 | 病例 |
|---|---|---|---|
| MOVER、VitalDB | ENG | `bp_metrics(bp, win, carry = 15)`，其余参数为默认值；`win` = `m_tm_mover` / `m_tm_vitaldb` 的引擎时间窗；VitalDB 的读数为 `m_readings_vitaldb` 的每分钟中位数序列（v1.1 的写法，`R/U28_m.R` 第 19–21 行） | 全部 |
| MOVER | SPEC | `m_run(rd, W, "spec", "spec", 5, "full", FALSE, TRUE)` | 全部 |
| MOVER | SPEC_ORD2 | `m_run(rd, W, "spec", "spec", 5, "full", TRUE, TRUE)` | 全部 |
| MOVER | SPEC_CF15 | `m_run(rd, W, "spec", "spec", 15, "full", FALSE, TRUE)` | 全部 |
| MOVER | F_inv_5_full | `m_run(rda, Wa, "spec", "eng", 5, "full", FALSE, TRUE)` | 动脉线病例 |
| MOVER | F_inv_15_full | `m_run(rda, Wa, "spec", "eng", 15, "full", FALSE, TRUE)` | 动脉线病例 |
| MOVER | F_hi_5_med0 | `m_run(rda, Wa, "spec", "spec", 5, "0", FALSE, TRUE)` | 动脉线病例 |
| MOVER | SPEC_G2 | `m_run(rd2, W2, "spec", "spec", 5, "full", FALSE, TRUE)` | 只算 H15 |
| VitalDB | SPEC | `m_run(rdV, WV, "spec", "spec", 5, "full", FALSE, FALSE)` | 全部 |
| VitalDB | SPEC_ORD2 | `m_run(rdV, WV, "spec", "spec", 5, "full", TRUE, FALSE)` | 全部 |

- 动脉线条件：`bp_metrics` 的 `bp_source == "有创动脉"`（写法同 U41 与 `R/U28_m.R`）。MOVER 动脉线病例 4 个：H03、H09、H10、H11；VitalDB 0 个：无。
- `rda`、`Wa`：动脉线病例的读数与规格时间窗（同 `m_population`）。
- SPEC_G2：从 `R/U33_run.R` 取第 22、29–30、33–40 行（常数 `G2_LO = 10`、`G2_DIFF = 5`；`with_g2`、`m_readings_mover_g2`、`g2_bad`）执行；`rd2 = m_readings_mover_g2(raw[!g2_bad(raw)$drop])`，`W2 = m_windows(rd2, tm)`（同 U33 第 64 行起的写法）。合成输入中被 `g2_bad` 判为收缩压与舒张压相差 <5 mmHg 的读数 2 个，剔除原始行 2 行。

## 3. 格式转换（不改变任何数值）

- 直接 MAP 的读数 → 流程表行：`FLO_DISPLAY_NAME` = `MAP-ART A-line`（ART）或 `NIBP - MAP`（NIBP），`MEAS_VALUE` = map，`RECORDED_TIME` = time，`LOG_ID` = case_id。
- 收缩压/舒张压读数（`map` 为空，`sbp`、`dbp` 有值）→ `FLO_DISPLAY_NAME` = `BP-ART A-line`（ART）或 `NIBP`（NIBP），`MEAS_VALUE` = `<sbp>/<dbp>`。这是真实 MOVER 中成对记录的名称（`output_safe/03_exposure_summary.txt`）；`prep_bp_rows` 的识别已用 4 行合成记录核对（直接 MAP 与成对、来源、换算 (收缩压 + 2 × 舒张压)/3）。
- 读数：输入 156 条（直接 MAP 150 条、收缩压/舒张压 6 条、两者都空 0 条，两者都空的按直接 MAP 写入，`prep_bp_rows` 解析为缺失后去掉）；流程表行 156 行；`m_readings_mover` 之后 148 条（有创 55、袖带 93）。

  含收缩压/舒张压或空读数的病例：

  | case_id | 直接 MAP | 收缩压/舒张压 | 两者都空 |
  |---|---|---|---|
  | H04 | 3 | 5 | 0 |
  | H15 | 5 | 1 | 0 |

- 同一时刻的两条记录都保留（同 README）；同一来源同一时刻有直接 MAP 时只用直接 MAP，是冻结函数自己的规则（`bp_metrics`、`m_points`）。
- 病例时间：`parse_dt`（`%Y-%m-%d %H:%M:%OS`，UTC 读入，只用作钟面时间）；空格为缺失。→ `m_tm_mover` → `m_windows`。
- VitalDB：来源标签 `ART` → `art`、`NIBP` → `nibp`（提取文件中的写法）；时间为相对 casestart 的秒。原始值 9 条，每分钟中位数序列 7 条。轨迹文件中 VitalDB 的 start、end 为秒，MOVER 为钟面时间。
- 各列：模块 M 的 W、H、U 取 `m_count` 的 `dur`、`H`、`U`，NH = `cov` − `H`；ENG 的 W 为引擎时间窗长度，H = `min_below`，NH = `monitored_min` − `min_below`，U = W − `monitored_min`。flag 与 class 由 H、U 计算（>15 与 ≥15）。分钟保留 2 位小数。
- 时间段：模块 M 取 `m_count` 的输入 `S$seg`；ENG 取 `bp_metrics` 的中间表 b（用 `trace()` 在汇总前另存，计算不变）的每个读数 [t, t_stop)。origin 按数值反查，只是标签（同 U41）。

## 4. 纳入标准

MOVER：`bp_metrics(prep_bp_rows 的结果, 引擎时间窗, 15)`，与 `case_min`（引擎时间窗长度）合并（`all.x = TRUE`），然后执行 `R/UC0b3_exposure.R` 第 59 行原文：

```r
d[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]
```

第 56 行的 `uc0_windows()` 要解析入院时间一列，合成输入没有，所以时间窗与 `case_min` 改用 `m_tm_mover()` 的引擎时间窗（进出手术室，缺失时麻醉起止；起止颠倒为缺失；定义同 `uc0_windows`）。

VitalDB：在合成的 `pool`（vitaldb_cases）与 `rd`（vitaldb_readings，来源标签转为小写）上执行 `U3b_vitaldb_cohort_r2.R` 第 107–112、114–115 行原文（第 106 行的 T0 相同；第 113 行 `e_nat` 不需要）。指令写第 125–131 行；当前文件中这段代码在第 107–115 行。

```r
win <- pool[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))][
  !is.na(win_start) & !is.na(win_end) & win_end > win_start]
mk_bp <- function(r) r[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE,
                           source = fifelse(src == "art", "有创动脉", "无创袖带"))]
rd_min <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
e_min <- bp_metrics(mk_bp(rd_min), win, carry = 15)
e_min <- merge(e_min, win[, .(LOG_ID, win_min = as.numeric(difftime(win_end, win_start, units = "mins")))], by = "LOG_ID")
e_min[, `:=`(coverage = monitored_min / win_min, adequate = n_readings >= 10 & monitored_min / win_min >= 0.5)]
```

`U68_program_eligibility.csv` 的 `case_min` 对 VitalDB 为 `win_min`；`bp_metrics` 没有返回行的病例 n_readings 等为 NA，合格为 FALSE（MOVER 原式中的 `%in% TRUE`；VitalDB 原式没有这一步，NA 照原样写出）。

## 5. NA 的行

| case_id | impl | 原因 |
|---|---|---|
| H12 | ENG | bp_metrics returned no row (no valid reading in the engine window) |
| H12 | SPEC | specification window not defined (m_windows: no valid reading at or after the later of anaesthesia start and in-room up to the end, or start not before end) |
| H12 | SPEC_ORD2 | specification window not defined (m_windows: no valid reading at or after the later of anaesthesia start and in-room up to the end, or start not before end) |
| H12 | SPEC_CF15 | specification window not defined (m_windows: no valid reading at or after the later of anaesthesia start and in-room up to the end, or start not before end) |
| H13 | ENG | engine window not defined (m_tm) |
| H13 | SPEC | specification window not defined (m_windows: lower bound or end missing) |
| H13 | SPEC_ORD2 | specification window not defined (m_windows: lower bound or end missing) |
| H13 | SPEC_CF15 | specification window not defined (m_windows: lower bound or end missing) |

## 6. 自检（同 U41 第 A.4 节；不通过只报告）

- 每行 W = H + NH + U（差 <1e-9 分钟）：72 行中 72 行成立。
- 时间段铺满时间窗且互不重叠：72 组中 72 组成立；各状态时长之和等于结果表的 W、H、NH、U：72 组中 72 组成立。
- flag 与 class 与 `m_count` 自己的判定相同：模块 M 的 57 行中 57 行（不同的行在 notes 中注明）。
- ENG（`bp_metrics`）与模块 M 引擎组合（`m_run(rd, W, "eng", "eng", 15, "full", FALSE, FALSE)`）逐例比较，MOVER：两者都有结果 14 例，其中 H 相同 14 例、来源相同 14 例；只有一方有结果 1 例（H12：`bp_metrics` 没有返回行，模块 M 给出 H = 0.00）。
- ENG（`bp_metrics`）与模块 M 引擎组合（`m_run(rd, W, "eng", "eng", 15, "full", FALSE, FALSE)`）逐例比较，VitalDB：两者都有结果 1 例，其中 H 相同 1 例、来源相同 1 例；只有一方有结果 0 例。
- origin 写 `?` 的时间段：0 个；含多个来源（`|`）的：0 个。

U68_program_exposure.csv 80 行；U68_program_traces.csv 316 行；U68_program_eligibility.csv 17 行。

## 7. 冻结函数运行中的警告（只记录，没有处理）

无。

R 4.6.1；data.table 1.18.6.1。
