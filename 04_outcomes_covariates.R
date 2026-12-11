# ============================================================
# 第 4 步：构建分析队列、结局（AKI 等）与协变量
# 前提：已运行 02_feasibility.R 和 03_intraop_bp_exposure.R
#
# 主要结局（方案调整后）：术后住院时间延长（> 本手术类型 P75）或院内死亡；
# 次要结局：非回家出院；AKI 仅在有基线肌酐的子集中做探索性分析。
# 本脚本只报告「总体」结局发生率和协变量缺失情况，
# 不做任何暴露与结局的关联分析（那是 05 的任务，需先确认队列）。
#
# 输出：output_safe/04_cohort_outcomes.txt（可发给 Claude）
#       derived_local/labs_cr_hb.parquet  （筛出的肌酐/血红蛋白原始行，只留本机）
#       derived_local/analysis_data.csv   （分析数据，只留本机）
# 实施细则（时间零点、编码清单等）见 deviations.md
# ============================================================
source("config.R")
need_pkgs(c("arrow", "dplyr", "readr"))   # 2026-10-10：不再自动安装（见 config.R）
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
options(arrow.use_threads = FALSE)
arrow::set_cpu_count(2)
arrow::set_io_thread_count(2)

rep_ <- open_report(file.path(OUT_DIR, "04_cohort_outcomes.txt"))
w <- rep_$w
w("分析队列、结局与协变量    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("说明：所有计数 <", MIN_CELL, " 的格子显示为 <", MIN_CELL, "；本报告只有总体汇总，不含暴露-结局关联。")

# ---------- 参数（方案第 3、5 节，事先固定） ----------
BASE_DAYS  <- 30      # 基线肌酐：术前 30 天内最近一次
AKI_ABS_H  <- 48      # 绝对升高 ≥0.3 mg/dL 的时间窗（小时）
AKI_ABS    <- 0.3
AKI_REL_D  <- 7       # 相对升高 ≥1.5 倍的时间窗（天）
AKI_REL    <- 1.5
CR_RANGE   <- c(0.1, 20)   # mg/dL，范围外视为不合理值
CR_EXCL    <- 4.0     # 基线肌酐 ≥4.0 排除
UMOL_PER_MGDL <- 88.4
HB_RANGE   <- c(3, 25)     # g/dL
BMI_RANGE  <- c(12, 70)
OZ_PER_KG  <- 35.274
LOS_GRP_MIN <- 30     # 术后住院时间 P75 按手术类型计算；例数 <30 的类型并为「其他」

# ---------- 1. 候选队列 + 暴露 + 手术信息 ----------
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))
expo[, adequate := as.logical(adequate) %in% TRUE]

info <- fread(find_file("patient_information"), colClasses = "character",
              na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% cand$LOG_ID]
d <- merge(cand, info[, .(LOG_ID, SEX, BIRTH_DATE, HEIGHT, WEIGHT, ASA_RATING_C,
                          PRIMARY_PROCEDURE_NM, SURGERY_DATE, IN_OR_DTTM, OUT_OR_DTTM,
                          HOSP_DISCH_TIME, DISCH_DISP)], by = "LOG_ID")
d <- merge(d, expo, by = "LOG_ID", all.x = TRUE)
d[is.na(adequate), adequate := FALSE]
d[, `:=`(in_or  = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"),
         out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"),
         surg_date = parse_dt(SURGERY_DATE, "SURGERY_DATE"))]
d[, age := suppressWarnings(as.numeric(BIRTH_DATE))]   # BIRTH_DATE 实际是年龄（岁）

# ---------- 2. 诊断：透析/ESRD、合并症、本次就诊肿瘤诊断 ----------
read_dx <- function(pattern) {
  f <- find_file(pattern)
  hdr <- names(fread(f, nrows = 0))
  keep <- hdr[tolower(hdr) %in% c("log_id", "mrn", "diagnosis_code", "dx_name")]
  x <- fread(f, select = keep, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
  setnames(x, tolower(names(x)))
  x[, code := toupper(gsub("[^A-Za-z0-9]", "", diagnosis_code))]
  x[is.na(code), code := ""]
  x[, nm := tolower(dx_name)]
  x[is.na(nm), nm := ""]
  x
}
dx_v <- read_dx("patient_visit")[log_id %in% d$LOG_ID]     # 本次就诊，按 LOG_ID
dx_h <- read_dx("patient_history")[mrn %in% d$MRN]         # 既往史，按 MRN（无日期）

# 编码为去掉小数点后的形式（585.6 -> 5856）；ICD-10 以字母开头，不会与 ICD-9 数字编码冲突
dx_def <- list(
  esrd = list(
    code = "^5856|^V4511|^V56|^N186|^Z992|^Z49",
    name = "end stage renal|end-stage renal|\\besrd\\b|dialysis status|dependence on (renal )?dialysis|hemodialysis|peritoneal dialysis|encounter for dialysis|renal dialysis",
    excl = "injur|accident|collision|occupant|rider|pedestrian|cyclist|without"),
  htn = list(
    code = "^40[1-5]|^I1[0-35]",
    name = "hypertension|hypertensive",
    excl = "pulmonary hypert|portal hypert|intracranial hypert|ocular hypert|gestational|pregnan|preeclampsia|white coat|without hypertension"),
  dm = list(
    code = "^250|^E0[89]|^E1[013]",
    name = "diabet",
    excl = "insipidus|prediabet|pre-diabet|gestational|without diabet|borderline|screening"),
  ckd = list(
    code = "^585|^403[019]1|^404[019][23]|^N18|^I1[23]",
    name = "chronic kidney disease|chronic renal (failure|insufficiency|disease)|\\bckd\\b|end stage renal|end-stage renal|\\besrd\\b",
    excl = "without chronic kidney"),
  hf = list(
    code = "^428|^402[019]1|^404[019][13]|^I50|^I110|^I13[02]",
    name = "heart failure|cardiac failure",
    excl = "without heart failure"),
  # 贫血：术前血红蛋白覆盖不足时的替代变量（方案调整第 3 条）
  anemia = list(
    code = "^28[0-5]|^D5[0-9]|^D6[0-4]",
    name = "anemia|anaemia",
    excl = "trait|without anemia|screening")
)
dx_hit <- function(x, def) {
  (grepl(def$code, x$code) | grepl(def$name, x$nm)) & !grepl(def$excl, x$nm) &
    !grepl("family history|\\bfh\\b", x$nm)
}
for (k in names(dx_def)) {
  ids_log <- unique(dx_v[dx_hit(dx_v, dx_def[[k]])]$log_id)
  ids_mrn <- unique(dx_h[dx_hit(dx_h, dx_def[[k]])]$mrn)
  d[, (paste0("dx_", k)) := as.integer(LOG_ID %in% ids_log | MRN %in% ids_mrn)]
}

# 本次就诊有消化道恶性肿瘤诊断（敏感性分析 4 用；定义与 02_feasibility.R 完全相同）
gi_icd10 <- "^C(1[5-9]|2[0-6])"
gi_icd9  <- "^15[0-79]"
gi_name  <- paste0("malignant neoplasm.*(esoph|stomach|gastr|small intestine|duoden|colon|cecum|rect|sigmoid|anus|anal|liver|hepat|bile|biliary|gallbladder|pancrea|ampulla|appendix)",
                   "|hepatocellular carcinoma|cholangiocarcinoma",
                   "|(adenocarcinoma|carcinoma|cancer) of (the )?(esoph|stomach|colon|rect|anus|liver|pancrea)")
gi_excl  <- "secondary|history of|family history|metasta.* to|benign|carcinoma in situ|neoplasm of uncertain"
gi_log <- unique(dx_v[(grepl(gi_icd10, code) | grepl(gi_icd9, code) | grepl(gi_name, nm)) & !grepl(gi_excl, nm)]$log_id)
d[, dx_visit_cancer := as.integer(LOG_ID %in% gi_log)]

# ---------- 3. 化验：肌酐与血红蛋白（arrow 边读边筛，结果缓存） ----------
lab_cache <- file.path(LOCAL_DIR, "labs_cr_hb.parquet")
lab_cols  <- c("MRN", "Lab Name", "Observation Value", "Measurement Units", "Collection Datetime")
if (!file.exists(lab_cache)) {
  f_lab <- find_file("patient_labs")
  mrns <- unique(d$MRN)
  message("正在扫描化验表（约 3.4 GB），可能需要 10-30 分钟……")
  lab_types <- do.call(arrow::schema, lapply(c("LOG_ID", lab_cols), function(n) arrow::field(n, utf8())))
  res <- tryCatch({
    open_dataset(f_lab, format = "csv",
                 read_options = csv_read_options(block_size = 4L * 1024L * 1024L),
                 convert_options = csv_convert_options(column_types = lab_types)) |>
      filter(MRN %in% mrns, tolower(`Lab Name`) %in% c("creatinine", "hemoglobin")) |>
      select(all_of(lab_cols)) |>
      collect()
  }, error = function(e) {
    message("    arrow 读取失败（", conditionMessage(e), "），改用备用方案，会慢一些……")
    NULL
  })
  if (is.null(res)) {
    cb <- readr::DataFrameCallback$new(function(x, pos) {
      x[x$MRN %in% mrns & tolower(x[["Lab Name"]]) %in% c("creatinine", "hemoglobin"), lab_cols]
    })
    res <- readr::read_csv_chunked(f_lab, cb, chunk_size = 500000, progress = FALSE,
                                   col_types = readr::cols(.default = readr::col_character()))
  }
  tmp <- paste0(lab_cache, ".tmp")
  write_parquet(as.data.frame(res), tmp)
  file.rename(tmp, lab_cache)
  rm(res); invisible(gc())
}
lab <- as.data.table(read_parquet(lab_cache))
setnames(lab, lab_cols, c("MRN", "lab", "val_raw", "unit", "time_raw"))
lab[, lab := tolower(lab)]
lab[, t := parse_dt(time_raw, "Collection Datetime")]
lab[, val := suppressWarnings(as.numeric(gsub("[<>= ]", "", val_raw)))]

w("\n## 1. 化验数据清理")
for (lb in c("creatinine", "hemoglobin")) {
  x <- lab[lab == lb]
  w("\n  -- ", lb, "：行数 ", fmt_n(nrow(x)), "；无法转成数值 ", fmt_n(sum(is.na(x$val))),
    "；时间缺失 ", fmt_n(sum(is.na(x$t))))
  w("  单位分布：")
  w(table_text(safe_freq(x$unit)))
}
lab[lab == "creatinine" & grepl("mol", unit, ignore.case = TRUE), val := val / UMOL_PER_MGDL]
lab[lab == "hemoglobin" & grepl("^g/l$", trimws(unit), ignore.case = TRUE), val := val / 10]
n_cr_bad <- lab[lab == "creatinine" & !is.na(val) & (val < CR_RANGE[1] | val > CR_RANGE[2]), .N]
n_hb_bad <- lab[lab == "hemoglobin" & !is.na(val) & (val < HB_RANGE[1] | val > HB_RANGE[2]), .N]
w("\n剔除不合理肌酐（<", CR_RANGE[1], " 或 >", CR_RANGE[2], " mg/dL）：", fmt_n(n_cr_bad),
  "；剔除不合理血红蛋白（<", HB_RANGE[1], " 或 >", HB_RANGE[2], " g/dL）：", fmt_n(n_hb_bad))
cr <- lab[lab == "creatinine" & !is.na(val) & !is.na(t) & val >= CR_RANGE[1] & val <= CR_RANGE[2], .(MRN, t, v = val)]
hb <- lab[lab == "hemoglobin" & !is.na(val) & !is.na(t) & val >= HB_RANGE[1] & val <= HB_RANGE[2], .(MRN, t, v = val)]
q <- quantile(cr$v, c(.01, .25, .5, .75, .99), names = FALSE)
w(sprintf("清理后肌酐（mg/dL）分布：P1=%.2f P25=%.2f 中位=%.2f P75=%.2f P99=%.2f", q[1], q[2], q[3], q[4], q[5]))

# 每台手术：基线（入室前 30 天内最近一次）与术后（出室后）值
win <- d[, .(LOG_ID, MRN, in_or, out_or)]
last_before <- function(labdt, days = BASE_DAYS) {
  x <- merge(win, labdt, by = "MRN", allow.cartesian = TRUE)
  x <- x[t < in_or & t >= in_or - days * 86400]
  setorder(x, LOG_ID, -t)
  x[, .(value = v[1], gap_d = as.numeric(difftime(in_or[1], t[1], units = "days"))), by = LOG_ID]
}
base_cr <- last_before(cr); setnames(base_cr, c("value", "gap_d"), c("base_cr", "base_cr_gap_d"))
base_hb <- last_before(hb); setnames(base_hb, c("value", "gap_d"), c("base_hb", "base_hb_gap_d"))

xp <- merge(win, cr, by = "MRN", allow.cartesian = TRUE)
xp <- xp[t > out_or & t <= out_or + AKI_REL_D * 86400]
post <- xp[, .(n_post_cr = .N,
               max_cr7  = max(v),
               max_cr48 = if (any(t <= out_or + AKI_ABS_H * 3600)) max(v[t <= out_or + AKI_ABS_H * 3600]) else NA_real_),
           by = LOG_ID]

d <- merge(d, base_cr, by = "LOG_ID", all.x = TRUE)
d <- merge(d, base_hb, by = "LOG_ID", all.x = TRUE)
d <- merge(d, post,    by = "LOG_ID", all.x = TRUE)
d[is.na(n_post_cr), n_post_cr := 0L]

# ---------- 4. 主分析队列（STROBE 流程图） ----------
# 方案调整（见 deviations.md）：主要结局改为术后住院时间延长或院内死亡，
# 主分析队列不再要求有肌酐；AKI 只在有基线肌酐的子集中做探索性分析。
w("\n## 2. STROBE 流程：主分析队列")
flow <- list()
step <- function(dt, lab_) {
  flow[[length(flow) + 1]] <<- data.table(步骤 = lab_, 手术数 = fmt_n(nrow(dt)), 患者数 = fmt_n(uniqueN(dt$MRN)))
  dt
}
excl_line <- function(before, after, why) {
  w(sprintf("  排除 %s：手术 %s 台 / 患者 %s 人", why, fmt_n(nrow(before) - nrow(after)),
            fmt_n(uniqueN(before$MRN) - uniqueN(after$MRN))))
}
s0 <- step(d, "候选队列（消化道大手术 + 消化道恶性肿瘤诊断）")
s1 <- step(s0[(age >= 18) %in% TRUE], "年龄 ≥18 岁")
excl_line(s0, s1, "年龄 <18 或缺失")
s2 <- step(s1[adequate == TRUE], "术中血压数据合格")
excl_line(s1, s2, "术中血压数据不足（读数 <10 或覆盖 <50%）")
s3 <- step(s2[dx_esrd == 0], "无透析/终末期肾病诊断")
excl_line(s2, s3, "透析/终末期肾病诊断")
setorder(s3, MRN, in_or)
s4 <- step(s3[, .SD[1], by = MRN], "每名患者保留首次符合条件的手术（主分析队列）")
excl_line(s3, s4, "同一患者的后续手术")
w("\n", table_text(rbindlist(flow)))
a <- s4

# ---------- 5. 结局 ----------
pct <- function(x) {
  n1 <- sum(x == 1, na.rm = TRUE); n <- sum(!is.na(x))
  sprintf("%s / %s（%s%%）", fmt_n(n1), fmt_n(n), fmt_pct(n1, n))
}
qs <- function(x, lab_) {
  q <- quantile(x, c(.1, .25, .5, .75, .9), na.rm = TRUE, names = FALSE)
  w(sprintf("  %-32s P10=%.1f  P25=%.1f  中位=%.1f  P75=%.1f  P90=%.1f", lab_, q[1], q[2], q[3], q[4], q[5]))
}

# 5a 主要结局：术后住院时间延长（> 本手术类型 P75）或院内死亡
a[, disch := parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME")]
a[, post_los := as.numeric(difftime(disch, out_or, units = "days"))]
n_neg_los <- a[post_los < 0, .N]
a[post_los < 0, post_los := NA]
a[, death := as.integer(DISCH_DISP %in% "Expired")]
grp_n <- a[, .N, by = proc_group]
a[, los_grp := fifelse(proc_group %in% grp_n[N >= LOS_GRP_MIN]$proc_group, proc_group, "其他")]
p75 <- a[!is.na(post_los), .(n = .N, los_p75 = quantile(post_los, .75, names = FALSE)), by = los_grp]
a <- merge(a, p75[, .(los_grp, los_p75)], by = "los_grp", all.x = TRUE)
a[, los_prolonged := as.integer(post_los > los_p75)]
a[, primary := fifelse(death == 1, 1L, los_prolonged)]
a[, nonhome := fifelse(death == 1 | is.na(DISCH_DISP), NA_integer_, as.integer(!grepl("^Home", DISCH_DISP)))]

w("\n## 3. 结局总体发生率（主分析队列，未按暴露分组）")
w("术后住院时间为负（数据错误，设为缺失）：", fmt_n(n_neg_los))
qs(a$post_los, "术后住院时间（天）")
w("\n  -- 各手术类型的术后住院时间 P75（例数 <", LOS_GRP_MIN, " 的类型并为「其他」）")
w(table_text(p75[, .(手术类型 = los_grp, 例数 = fmt_n(n), P75天数 = round(los_p75, 1))]))
w("\n主要结局「术后住院时间延长或院内死亡」：", pct(a$primary))
# 院内死亡 <11 时，不显示能与主要结局相减得出死亡人数的数字（互补泄露）
few_death <- sum(a$death) < MIN_CELL
if (few_death) {
  w("  其中院内死亡：<", MIN_CELL, "（其余为住院时间延长）")
  nh <- a$nonhome
  w("次要结局「非回家出院」（居家护理算回家；院内死亡者不计入分母）：",
    fmt_n(sum(nh == 1, na.rm = TRUE)), " / 存活出院者（", fmt_pct(sum(nh == 1, na.rm = TRUE), sum(!is.na(nh))), "%）")
} else {
  w("  其中院内死亡：", pct(a$death), "；住院时间延长：", pct(a$los_prolonged))
  w("次要结局「非回家出院」（居家护理算回家；院内死亡者不计入分母）：", pct(a$nonhome))
}

# 5b 探索性：AKI（仅有基线肌酐的子集，KDIGO 定义不变）
a[, aki_eval := as.integer(!is.na(base_cr) & base_cr < CR_EXCL & n_post_cr > 0)]
a[, cr_ratio7 := max_cr7 / base_cr]
a[aki_eval == 1, aki_abs := (max_cr48 - base_cr >= AKI_ABS) %in% TRUE]
a[aki_eval == 1, aki_rel := (cr_ratio7 >= AKI_REL) %in% TRUE]
a[, aki := fifelse(aki_eval == 1, as.integer(aki_abs | aki_rel), NA_integer_)]
a[, aki_stage := fifelse(is.na(aki), NA_integer_,
                 fifelse(aki == 0, 0L,
                 fifelse(cr_ratio7 >= 3 | max_cr7 >= 4.0, 3L,
                 fifelse(cr_ratio7 >= 2, 2L, 1L))))]
a[, aki23 := as.integer(aki_stage >= 2)]
w("\n## 3b. 探索性分析：AKI 子集（有术前 30 天内基线肌酐 <4.0 且术后 7 天内有复查）")
w("可评估 AKI 的手术：", pct(a$aki_eval), "（注意选择偏倚：有术前住院化验的患者与其余患者不同）")
w("AKI：", pct(a$aki), "；AKI 2–3 期：", pct(a$aki23))
qs(a[aki_eval == 1]$base_cr,       "基线肌酐（mg/dL）")
qs(a[aki_eval == 1]$base_cr_gap_d, "基线肌酐距入室（天）")

# ---------- 6. 协变量 ----------
ckd_epi_2021 <- function(scr, age, female) {
  k <- ifelse(female, 0.7, 0.9); al <- ifelse(female, -0.241, -0.302)
  142 * pmin(scr / k, 1)^al * pmax(scr / k, 1)^(-1.200) * 0.9938^age * ifelse(female, 1.012, 1)
}
a[, female := fifelse(SEX == "Female", 1L, fifelse(SEX == "Male", 0L, NA_integer_))]
ft  <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*'.*$", "\\1", a$HEIGHT)))
inc <- suppressWarnings(as.numeric(sub("^\\s*[0-9.]+\\s*'\\s*([0-9.]*).*$", "\\1", a$HEIGHT)))
inc[is.na(inc) & !is.na(ft)] <- 0
a[, height_m := (ft * 12 + inc) * 0.0254]
a[, weight_kg := suppressWarnings(as.numeric(WEIGHT)) / OZ_PER_KG]
a[, bmi := weight_kg / height_m^2]
n_bmi_bad <- a[!is.na(bmi) & (bmi < BMI_RANGE[1] | bmi > BMI_RANGE[2]), .N]
a[!is.na(bmi) & (bmi < BMI_RANGE[1] | bmi > BMI_RANGE[2]), bmi := NA]
a[, asa := suppressWarnings(as.integer(as.numeric(ASA_RATING_C)))]
a[asa == 6, asa := NA]
a[, egfr := ckd_epi_2021(base_cr, age, female == 1)]
a[, pn := toupper(PRIMARY_PROCEDURE_NM)]
a[, mis := as.integer(grepl("LAPAROSCOP|ROBOT", pn) & !grepl("LAPAROTOMY", pn))]
a[, emergent := as.integer(grepl("EMERGENT", pn))]
a[, year := as.integer(format(fifelse(is.na(surg_date), in_or, surg_date), "%Y"))]
a[, n_comorb := dx_htn + dx_dm + dx_ckd + dx_hf]

w("\n## 4. 协变量（分析队列，总体）")
w("BMI 不合理（<", BMI_RANGE[1], " 或 >", BMI_RANGE[2], "）设为缺失：", fmt_n(n_bmi_bad))
covs <- c(age = "年龄", female = "女性", bmi = "BMI", asa = "ASA 分级", egfr = "基线 eGFR",
          base_hb = "术前血红蛋白", dx_htn = "高血压", dx_dm = "糖尿病", dx_ckd = "慢性肾病",
          dx_hf = "心衰", dx_anemia = "贫血（诊断）", proc_group = "手术类型", mis = "腔镜/机器人", case_min = "手术时长",
          year = "手术年份", emergent = "急诊标记")
miss <- data.table(变量 = unname(covs),
                   缺失数 = sapply(names(covs), function(v) fmt_n(sum(is.na(a[[v]])))),
                   缺失率 = sapply(names(covs), function(v) fmt_pct(sum(is.na(a[[v]])), nrow(a))))
mr <- sapply(names(covs), function(v) mean(is.na(a[[v]])))
miss[, 处理 := fifelse(mr > 0.10, "覆盖率 <90%：不进入主模型",
               fifelse(mr >= 0.05, "5-10%：多重插补（m = 20）", "<5%：完整病例"))]
miss[names(covs) == "bmi", 处理 := "覆盖率 <90%：不进入主模型；敏感性分析中 mice 插补"]
miss[names(covs) %in% c("egfr", "base_hb"), 处理 := "覆盖率 <90%：改用诊断定义的慢性肾病/贫血"]
w("\n  -- 缺失率（合并症按「无记录 = 无」处理，因此不会缺失；规则见 deviations.md）")
w(table_text(miss))
any_cc <- a[, complete.cases(.SD), .SDcols = names(covs)]
w("全部协变量完整的病例：", fmt_n(sum(any_cc)), " / ", fmt_n(nrow(a)))

w("\n  -- 连续变量")
qs(a$age, "年龄（岁）")
qs(a$bmi, "BMI（kg/m²）")
qs(a$egfr, "基线 eGFR（mL/min/1.73m²）")
qs(a$base_hb, "术前血红蛋白（g/dL）")
qs(a$case_min, "手术时长（分钟）")
w("\n  -- 分类变量")
w("女性：", pct(a$female))
for (v in c("dx_htn", "dx_dm", "dx_ckd", "dx_hf", "dx_anemia", "mis", "emergent", "dx_visit_cancer")) {
  w(sprintf("  %-18s %s", v, pct(a[[v]])))
}
for (v in c("asa", "proc_group", "year", "bp_source", "n_comorb")) {
  w("\n  -- ", v)
  w(table_text(safe_freq(as.character(a[[v]]))))
}

w("\n  -- 手术入路判定核对（供学长检查）：判为腔镜/机器人的手术名称")
w(table_text(safe_freq(a[mis == 1]$PRIMARY_PROCEDURE_NM, top = 40)))
w("\n  -- 判为开腹的手术名称")
w(table_text(safe_freq(a[mis == 0]$PRIMARY_PROCEDURE_NM, top = 40)))

# ---------- 7. 保存分析数据（只留本机） ----------
keep <- c("LOG_ID", "proc_group", "site", "dx_visit_cancer", "emergent", "bp_source",
          "case_min", "n_readings", "monitored_min", "coverage",
          "min_below65", "min_below55", "auc65", "twa65", "map_median",
          "primary", "death", "post_los", "los_grp", "los_p75", "los_prolonged", "nonhome",
          "aki_eval", "aki", "aki_stage", "aki23", "base_cr", "max_cr48", "max_cr7", "n_post_cr",
          "age", "female", "bmi", "asa", "egfr", "base_hb",
          "dx_htn", "dx_dm", "dx_ckd", "dx_hf", "dx_anemia", "n_comorb", "mis", "year")
fwrite(a[, ..keep], file.path(LOCAL_DIR, "analysis_data.csv"))

w("\n完成。请把本文件发给 Claude。derived_local/ 只留本机。")
rep_$close()
message("\n完成！请把 ", file.path(OUT_DIR, "04_cohort_outcomes.txt"), " 发给 Claude。")
