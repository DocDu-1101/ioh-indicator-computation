# U68 C：统计函数——冻结的 C1、L 函数对合成分析数据的程序结果（运行日志与报告）

计划 `protocol/U68_plan.md` 第 1.2、4 节（tag u68-plan-r1）。输入为合成数据 `manuscript/v4_input/U68_cases/synthetic_stats_input.csv`。程序给出什么就报告什么；全部数值见 `U68_program_stats.json`。

## 0. 运行前的检查

- U_REAL_OUTCOME 为空
- 输入路径检查通过：1 个输入文件（synthetic_stats_input.csv）在 `manuscript/v4_input/U68_cases/` 之下；经由 rin() 读入

## 1. 冻结文件（运行时核对 MD5，并与 tag 比较）

| 文件 | tag | 用法 | MD5（HEAD） | 与 tag 逐字节相同 |
|---|---|---|---|---|
| `config.R` | v3-prereal-freeze-r2 | source（NA_STRINGS） | 3f3062ed9fdcf64b75d80a29684b69c3 | 是 |
| `R/U28_lib_c1.R` | v3-prereal-freeze-r2 | source（C1：c_design、c_outcomes、c1_analyze、fit_ch2、fit_logit、est_logit、est_firth、R0_REF、G8、BIG4_OF、NBOOT、SEED_BOOT） | 0d3049c7553d297bb2eebdac72e2962d | 是 |
| `R/U28_lib_l.R` | v3-prereal-freeze-r2 | source（L：l_group、l_fit、gstd、l_adjusted、l_flag_or） | 3289401280aacdfe24c465d21c253784 | 是 |
| `R/U28_data.R` | v3-prereal-freeze-r2 | source；只执行 mover_quantities 函数体中形成院内死亡与去向的语句 | 28ed836319211036edb621d3029b10ef | 是 |

## 2. 格式转换（不改变任何数值）

- `LOG_ID` = id；`g8`：colorectal 结直肠、upper_gi 上消化道、hpb 肝胆胰、cystectomy 膀胱切除、nephrectomy 肾或肾输尿管切除、prostatectomy 前列腺切除、hysterectomy 子宫切除、exenteration 廓清/减灭/HIPEC；四大组由冻结的 `BIG4_OF` 映射（`c_design` 内）。
- `asa3` = asa；`age`、`female`、`mis`、`nonelective`、`in_n4` 原样（换为数值或整数，不产生新的缺失）；`log_dur` = log(case_min)；`dx_htn`、`dx_dm`、`dx_ckd`、`dx_anemia` = htn、dm、ckd、anemia；`neo_any3` = malig；`H1` = minutes；规格分钟 = spec_minutes。
- `art` = NA（合成输入没有动脉线一列；只用于 `c1_analyze` 的次要分析 4 中的动脉线亚组）。
- 行序：按 LOG_ID 字符排序（同 `load_C` 与 `l_population` 中的 merge）；点估计不受行序影响，自助法受影响。协变量与暴露的缺失数：age 0、female 0、mis 0、log_dur 0、dx_htn 0、dx_dm 0、dx_ckd 0、dx_anemia 0、neo_any3 0、nonelective 0、H1 0、in_n4 0、spec 0。
- 结局量：住院小时 = stay_h（空为缺失）；回手术室 = o3（空为缺失）；院内死亡与去向由 `mover_quantities()`（`R/U28_data.R` 第 42–50 行）函数体中的语句从 disch_disp 得出。没有执行的 5 条（读真实文件、回手术室配对、由时间算住院小时）：

  - `x <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "OUT_OR_DTTM", "HOSP_DISCH_TIME", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ids]`
  - `x[, ':='(out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), disch = parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME"))]`
  - `x[, ':='(stay_h, as.numeric(difftime(disch, out_or, units = "hours")))][!(stay_h >= 0) %in% TRUE, ':='(stay_h, NA_real_)]`
  - `rp <- reop_pairs(ids)`
  - `rp[, ':='(keep2, h2c_keep(rp))]`

  按原顺序执行的 4 条（`x` = LOG_ID、stay_h、DISCH_DISP；配对表为空）：

  - `x[, ':='(death = as.integer(DISCH_DISP %in% "Expired"), dispo = fifelse(is.na(DISCH_DISP), NA_character_, fifelse(grepl("^Home", DISCH_DISP), "home", "nonhome")), reop = fifelse(is.na(stay_h), NA_integer_, as.integer(LOG_ID %in% rp[keep2 == TRUE]$LOG_ID)))]`
  - `x <- x[match(ids, LOG_ID)]`
  - `stopifnot(identical(x$LOG_ID, ids))`
  - `x[, .(LOG_ID, stay_h, death, dispo, reop)]`

- 然后调用冻结的 `c_outcomes(Q, g8)`。

## 3. 调用

- `DS <- c_design(d, check_counts = FALSE)`：合成数据的八组与四大组人数不等于登记的人数，所以不核对人数（`check_counts = TRUE` 时也核对 19 df 与 8 df）。
  完整集 19 列、核心集 8 列。
- `r <- c1_analyze(DS, Y, specH = spec_minutes, firth_fun = est_firth, boot = TRUE, r0ref = R0U)`；`R0U` = `R0_REF` 的 hyp、set、firth、`b = log(or)`、`se`。`r0_ref_load()`（读真实结果文件）没有调用；相容性比值所用的发现队列 log OR 与 SE 因此是方案常量表的值（OR 两位小数、SE 四位小数），不是管线所用的全精度值。
- **`c1_analyze` 直接调用报错：** Argument mu must be a nonempty numeric vector。冻结函数没有捕获这一错误，整个函数停下。
- 改为：c1_analyze 函数体的 25 条语句按原顺序执行（第 20 条，次要分析 4，单独捕获报错），参数同上；冻结文件不改。次要分析 4（亚组：胃肠手术、恶性适应证、动脉线病例）一条报错「Argument mu must be a nonempty numeric vector」：合成输入没有动脉线一列（`art` = NA），动脉线亚组为 0 行，0 行的模型矩阵在 `glm.fit` 中报错（前面的警告「number of rows of result is not a multiple of vector length」也来自这一步）。这一条（三个亚组）记为未运行；其余语句全部执行完成。
- CH2 的似然比统计量：`fit_ch2(Xf[i1, ], i15[i1], x10[i1], O1[i1], est_firth)`（i1 = O1 非缺失者，同 `c1_analyze`）；模型 a、b 的偏差与系数：`fit_ch2` 第 1 行的两个调用（`fit_logit`、`est_logit`）以同样输入另行调用。
- L：`grp <- l_group(minutes > 15, spec_minutes > 15)`；`l_adjusted(grp, DS$Xc, O1, NBOOT, SEED_BOOT)`；`l_flag_or(ref, comp, DS$Xc, O1, NBOOT, SEED_BOOT + 1L)`（同 `l_population`；核心集 8 列）。
  `l_adjusted` 只在达到报告规则时给出标准化风险；四组的点估计另由 `l_adjusted` 函数体中 `est <- gstd(...)` 及其之前的语句（不含失败时返回的一条）原样执行得到（JSON 的 `gstd_point_all`）。

## 4. 结果摘要（全部数值见 JSON）

- 事件数：O1 381 / 1497；O2 89 / 1477；O3 28 / 1497；O4 126 / 1486。
- 协变量集：CH1 full；CH2 full；CH3a core；CH3b skip；O4 core。
- CH1：状态 confirmed；full，logistic；n 1497，事件 381；OR 1.16863（1.067233–1.27966），P 0.000765156；相容性比值 1.062391（相容）。
- CH2：状态 confirmed；full，logistic；n 1497，事件 381；OR 1.18779（1.021535–1.38110），P 0.021888441；相容性比值 1.060525（相容）。
- CH3a：状态 not_confirmed；core，logistic；n 1477，事件 89；OR 1.05995（0.904658–1.24190），P 0.471320259；相容性比值 0.981437（相容）。
- CH3b：状态 skipped；core，Firth；n 1497，事件 28；OR 1.01079（0.707747–1.29504），P 0.946884030；相容性比值 0.910623（相容）。
- O4：状态 次要分析；core，logistic；n 1486，事件 126；OR 1.02996（0.893299–1.18752），P 0.684438502；相容性比值 0.953664（相容）。
- CH2 似然比统计量 5.254631073，P 0.0218884。
- L 四组：一致未标记 n 1119（O1 非缺失 1117，事件 261）；一致标记 n 257（O1 非缺失 257，事件 86）；只在参照规则下标记 n 43（O1 非缺失 43，事件 9）；只在比较规则下标记 n 81（O1 非缺失 80，事件 25）。
- L 报告判定：一致未标记 报告；一致标记 报告；只在参照规则下标记 不足 40 人或不足 10 个事件，只作描述；只在比较规则下标记 报告。
- 标记的 OR：参照 1.44397，比较 1.59486，比 1.1045。

## 5. 冻结函数运行中的警告（只记录，没有处理）

| 来源：内容 | 次数 |
|---|---|
| c1_analyze 的语句：次要分析 4（亚组）：number of rows of result is not a multiple of vector length (arg 1) | 1 |
| c1_analyze（直接调用）：number of rows of result is not a multiple of vector length (arg 1) | 1 |

R 4.6.1；data.table 1.18.6.1；logistf 1.26.1；Hmisc 5.3.0；jsonlite 2.0.0。
