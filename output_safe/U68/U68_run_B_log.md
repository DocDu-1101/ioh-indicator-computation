# U68 B：结局与协变量的推导——冻结函数对合成测例的程序结果（运行日志与报告）

计划 `protocol/U68_plan.md` 第 1.2、3 节（tag u68-plan-r1）。输入为合成数据 `manuscript/v4_input/U68_cases/`。程序给出什么就报告什么。

## 0. 运行前的检查

- U_REAL_OUTCOME 为空
- 输入路径检查通过：4 个输入文件（outcome_patients.csv、covariate_cases.csv、covariate_visit_dx.csv、covariate_history_dx.csv）都在 `manuscript/v4_input/U68_cases/` 之下；全部经由 rin() 读入

## 1. 冻结文件（运行时核对 MD5，并与 tag 比较）

| 文件 | tag | 用法 | MD5（HEAD） | 与 tag 逐字节相同 |
|---|---|---|---|---|
| `config.R` | v3-prereal-freeze-r2 | source（parse_dt、NA_STRINGS） | 3f3062ed9fdcf64b75d80a29684b69c3 | 是 |
| `R/U28_lib_m.R` | u42-d3fix-r1 | source（m_tm_mover） | 1afd9ab155700547bf5fc313752710ca | 是 |
| `R/U28_lib_c1.R` | v3-prereal-freeze-r2 | source（c_outcomes、G8、LOS_P） | 0d3049c7553d297bb2eebdac72e2962d | 是 |
| `R/U28_data.R` | v3-prereal-freeze-r2 | source；只执行 mover_quantities 函数体中不读文件的语句 | 28ed836319211036edb621d3029b10ef | 是 |
| `R/UC0_lib.R` | c0b-exposure-r3 | source；只执行 uc0_read_dx、uc0_covariates 中不读文件的语句 | 5b295314d10793a054bea2b25df95e0b | 是 |
| `R/UC0b_lib.R` | c0b-exposure-r3 | source（UC0B_W、UC0B_ANY_*） | f0d4727de31bb0f186252627e5b3cbcf | 是 |
| `R/UC0b2_lib.R` | c0b-exposure-r3 | source（uc0b2_prostatectomy） | 1705116a3e59327e7ce3672001142849 | 是 |
| `R/UC0b3_lib.R` | c0b-exposure-r3 | source（uc0b3_category、uc0b3_group8）；只执行 uc0b3_any_malignancy 中不读文件的语句 | 506e4c4a2cc0903a9083d8f9fd09cf7b | 是 |
| `R/UC0b3_exposure.R` | c0b-exposure-r3 | 只取第 67 行（log 时长）与第 76 行（g8）的原文 | 77b9b0a19a88dabe280069b4ba96e005 | 是 |

## 2. B1 结局

- 格式转换：pid → `LOG_ID`；procedure_group `colorectal` → `结直肠`、`hysterectomy` → `子宫切除`（G8 的写法）；读入时 `colClasses = "character"`、`na.strings = NA_STRINGS`（同原函数），空格为缺失。
- `mover_quantities()`（`R/U28_data.R` 第 42–50 行）函数体共 9 条语句。没有执行的 3 条（读真实文件、回手术室配对）：

  - `x <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "OUT_OR_DTTM", "HOSP_DISCH_TIME", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ids]`
  - `rp <- reop_pairs(ids)`
  - `rp[, ':='(keep2, h2c_keep(rp))]`

  代替：第 1 条由合成表的同样四列代替（`unique(…, by = "LOG_ID")[LOG_ID %in% ids]`）；第 4–5 条的配对表为空表（`LOG_ID`、`keep2`），所以这里的 `reop` 只是中间值。按原顺序执行的 6 条：

  - `x[, ':='(out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), disch = parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME"))]`
  - `x[, ':='(stay_h, as.numeric(difftime(disch, out_or, units = "hours")))][!(stay_h >= 0) %in% TRUE, ':='(stay_h, NA_real_)]`
  - `x[, ':='(death = as.integer(DISCH_DISP %in% "Expired"), dispo = fifelse(is.na(DISCH_DISP), NA_character_, fifelse(grepl("^Home", DISCH_DISP), "home", "nonhome")), reop = fifelse(is.na(stay_h), NA_integer_, as.integer(LOG_ID %in% rp[keep2 == TRUE]$LOG_ID)))]`
  - `x <- x[match(ids, LOG_ID)]`
  - `stopifnot(identical(x$LOG_ID, ids))`
  - `x[, .(LOG_ID, stay_h, death, dispo, reop)]`

- 然后 `reop` = `o3_given`（指令：O3 用输入中的 o3_given），调用冻结的 `c_outcomes(Q, g8)`（`R/U28_lib_c1.R` 第 44–52 行；75 百分位 `LOS_P = 0.75`、`type = 7`，第 9 行）。`c_outcomes` 中 O3 = 住院小时缺失时为 NA，否则为 `reop`；输出的 `o3_given` 列是转换后的输入，`O3` 列是 `c_outcomes` 的结果。
- 各组 75 百分位（小时）：结直肠 120；子宫切除 42。
- `c_outcomes` 的计数：n = 11；O1_unc_dead = 1；O1_unc_excl = 1；O2_dead = 2；O2_dispo_missing = 1；O3_missing = 2；O4_missing = 2。
- 事件数：O1 4 / 10（NA 1）；O2 2 / 8（NA 3）；O3 1 / 9（NA 2）；O4 5 / 9（NA 2）。
- 没有经过 `u28_mode()` 的入口（真实或遮蔽模式），没有打乱。

## 3. B2 协变量

- `uc0_read_dx()`（`R/UC0_lib.R` 第 43–47 行）共 10 条语句。没有执行的 4 条：

  - `f <- find_file(pattern)`
  - `hdr <- names(fread(f, nrows = 0))`
  - `x <- fread(f, select = keep, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)`
  - `keep <- hdr[tolower(hdr) %in% c("log_id", "mrn", "diagnosis_code", "dx_name")]`

  代替：用 `rin()` 读合成诊断表的表头，按同样的写法选列（log_id 或 mrn、diagnosis_code、dx_name，不分大小写），`colClasses = "character"`、`na.strings = NA_STRINGS`、`showProgress = FALSE`。按原顺序执行的 6 条：

  - `setnames(x, tolower(names(x)))`
  - `x[, ':='(code, toupper(gsub("[^A-Za-z0-9]", "", diagnosis_code)))]`
  - `x[is.na(code), ':='(code, "")]`
  - `x[, ':='(nm, tolower(dx_name))]`
  - `x[is.na(nm), ':='(nm, "")]`
  - `x`

- `uc0_covariates()`（第 66–81 行）共 14 条语句。没有执行的 3 条（读两张诊断表；女性一条要用 SEX，合成输入没有，指令也不要求）：

  - `dx_v <- uc0_read_dx("patient_visit")[log_id %in% d$LOG_ID | mrn %in% d$MRN]`
  - `dx_h <- uc0_read_dx("patient_history")[mrn %in% d$MRN]`
  - `d[, ':='(female, fifelse(SEX == "Female", 1L, fifelse(SEX == "Male", 0L, NA_integer_)))]`

  代替：`dx_v` = 合成的本次就诊诊断表中 `log_id %in% d$LOG_ID` 的行（原写法另有 `| mrn %in% d$MRN`；合成表没有 mrn 列，按 README 只有 log_id，这一部分不适用）；`dx_h` = 合成的既往诊断表中 `mrn %in% d$MRN` 的行。按原顺序执行的 11 条：

  - `for (k in names(UC0_DX_DEF)) {     ids_log <- unique(dx_v[log_id %in% d$LOG_ID][uc0_dx_hit(dx_v[log_id %in% d$LOG_ID], UC0_DX_DEF[[k]])]$log_id)     ids_mrn <- unique(dx_h[uc0_dx_hit(dx_h, UC0_DX_DEF[[k]])]$mrn)     d[, ':='((paste0("dx_", k)), as.integer(LOG_ID %in% ids_log | MRN %in% ids_mrn))] }`
  - `gi_hit <- function(x) (grepl(UC0_GI_ICD10, x$code) | grepl(UC0_GI_ICD9, x$code) | grepl(UC0_GI_NAME, x$nm)) & !grepl(UC0_GI_EXCL, x$nm)`
  - `v_hit <- dx_v[gi_hit(dx_v)]`
  - `h_hit <- dx_h[gi_hit(dx_h)]`
  - `d[, ':='(neo_visit = as.integer(LOG_ID %in% v_hit$log_id), neo_patient = as.integer(MRN %in% c(h_hit$mrn, v_hit$mrn)))]`
  - `d[, ':='(neo_r0, as.integer(neo_visit == 1 | neo_patient == 1))]`
  - `d[, ':='(asa, suppressWarnings(as.integer(as.numeric(ASA_RATING_C))))][asa == 6, ':='(asa, NA)]`
  - `d[, ':='(asa3, factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")))]`
  - `d[, ':='(pnU, toupper(PRIMARY_PROCEDURE_NM))][, ':='(mis, as.integer(grepl("LAPAROSCOP|ROBOT", pnU) & !grepl("LAPAROTOMY", pnU)))]`
  - `d[, ':='(proc, factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆")))]`
  - `d[]`

- `uc0b3_any_malignancy()`（`R/UC0b3_lib.R` 第 48–54 行）共 7 条语句。没有执行的 2 条（读两张诊断表，代替同上）：

  - `dx_v <- uc0_read_dx("patient_visit")[log_id %in% d$LOG_ID | mrn %in% d$MRN]`
  - `dx_h <- uc0_read_dx("patient_history")[mrn %in% d$MRN]`

  按原顺序执行的 5 条：

  - `hit <- function(x) (grepl(UC0B_ANY_ICD, x$code) | grepl(UC0B_ANY_NAME, x$nm)) & !grepl(UC0B3_ANY_EXCL, x$nm)`
  - `v <- dx_v[hit(dx_v)]`
  - `h <- dx_h[hit(dx_h)]`
  - `d[, ':='(neo_any3_visit = as.integer(LOG_ID %in% v$log_id), neo_any3 = as.integer(LOG_ID %in% v$log_id | MRN %in% c(v$mrn, h$mrn)))]`
  - `d[]`

- 术式：`uc0b3_category(toupper(名称), tolower(名称))` 给出 `proc_big`（big）与 `proc_group`（同 `uc0b3_candidates`）；`g8` 为 `R/UC0b3_exposure.R` 第 76 行原文：

```r
d[, pnU := toupper(PRIMARY_PROCEDURE_NM)][, g8 := uc0b3_group8(pnU, proc_group, big)]
```

- 病例时长：`m_tm_mover(LOG_ID, IN_OR_DTTM, OUT_OR_DTTM, NA, NA)` 的引擎时间窗长度（分钟；合成输入没有麻醉起止，`uc0_windows` 在进出手术室都有时用的是同一个时间窗）；`log_dur = log(case_min)`（`R/UC0b3_exposure.R` 第 67 行）。时间用 `parse_dt` 解析。
- 「手术方式」按入路给出（`mis`：名称含 LAPAROSCOP 或 ROBOT 且不含 LAPAROTOMY），另列术式 8 组（`g8`）。另外列出同一循环算出的透析/终末期肾病（`dx_esrd`）、心衰（`dx_hf`）与本次就诊的任何恶性肿瘤（`neo_any3_visit`），不在指令要求之内。
- 没有用会读结局的脚本（如 `04_outcomes_covariates.R`）。

U68_program_outcomes.csv 11 行；U68_program_covariates.csv 11 行；本次就诊诊断 4 行、既往诊断 6 行。

## 4. 冻结函数运行中的警告（只记录，没有处理）

无。

R 4.6.1；data.table 1.18.6.1。
