# ============================================================
# 投稿前审查 阶段 2（post hoc 审计，不改变分析）：时间字段解析审计
# 目的：MOVER 的日期按患者随机平移，平移后年份可能落在 parse_dt() 的 2000–2030 评分范围外。
#       检查每个时间字段：parse_dt 选中的格式、解析后 NA 比例、年份分布（只报分位数），
#       以及「按任何格式都能解析、却被 parse_dt 解析成 NA」的记录数（= 因格式选择而丢失的记录）。
# 只输出汇总：output_safe/R2_date_parse_audit.txt
# ============================================================
source("config.R")
suppressPackageStartupMessages(library(arrow))
rep_ <- open_report(file.path(OUT_DIR, "R2_date_parse_audit.txt"))
w <- rep_$w
w("时间字段解析审计（post hoc，投稿前审查阶段 2）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

FMTS <- c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d",
          "%m/%d/%y %H:%M:%OS", "%m/%d/%y %H:%M", "%m/%d/%y",
          "%m/%d/%Y %H:%M:%OS", "%m/%d/%Y %H:%M", "%m/%d/%Y")

# 与 parse_dt 相同的格式选择逻辑，但返回选中的格式
chosen_fmt <- function(x) {
  s <- head(x[!is.na(x) & x != ""], 3000)
  score <- vapply(FMTS, function(f) {
    d <- as.POSIXct(s, format = f, tz = "UTC"); y <- as.integer(format(d, "%Y"))
    mean(!is.na(d) & y >= 2000 & y <= 2030)
  }, numeric(1))
  FMTS[which.max(score)]
}
# 不设年份限制：任一格式能解析即可（逐条取第一个成功的格式）
parse_any <- function(x) {
  out <- as.POSIXct(rep(NA_real_, length(x)), origin = "1970-01-01", tz = "UTC")
  for (f in FMTS) {
    i <- is.na(out) & !is.na(x) & x != ""
    if (!any(i)) break
    out[i] <- as.POSIXct(x[i], format = f, tz = "UTC")
  }
  out
}
q <- function(y) paste(sprintf("%s=%s", c("min", "P1", "P25", "P50", "P75", "P99", "max"),
                               quantile(y, c(0, .01, .25, .5, .75, .99, 1), na.rm = TRUE, type = 1)), collapse = " ")

RES <- list()
audit <- function(x, what, scope) {
  x <- as.character(x)
  n_raw <- sum(!is.na(x) & x != "")
  f <- chosen_fmt(x)
  d <- parse_dt(x, what)
  d_any <- parse_any(x)
  shape <- unique(gsub("[0-9]", "9", head(x[!is.na(x) & x != ""], 2000)))
  y <- as.integer(format(d, "%Y"))
  n_na <- sum(is.na(d) & !is.na(x) & x != "")
  n_lost <- sum(is.na(d) & !is.na(d_any))
  n_out <- sum(!is.na(y) & (y < 2000 | y > 2030))
  w("\n### ", what, "（", scope, "）")
  w("非空原始值：", format(n_raw, big.mark = ","), "；格式形状：", paste(head(shape, 4), collapse = " ; "),
    if (length(shape) > 4) sprintf("（共 %d 种形状）", length(shape)) else "")
  w("parse_dt 选中格式：", f)
  w("解析后 NA：", fmt_n(n_na), "（", sprintf("%.3f%%", 100 * n_na / max(n_raw, 1)), "）；",
    "其中按其他格式可解析（= 因格式选择丢失）：", fmt_n(n_lost))
  w("解析后年份（平移后，无日历含义）：", q(y))
  w("年份在 2000–2030 之外的记录：", fmt_n(n_out))
  RES[[length(RES) + 1]] <<- data.table(field = what, scope = scope, n_raw = n_raw, fmt = f,
                                         n_na = n_na, pct_na = 100 * n_na / max(n_raw, 1), n_lost = n_lost,
                                         n_year_out = n_out, year_min = min(y, na.rm = TRUE), year_max = max(y, na.rm = TRUE))
}

# ---- patient_information：全表 与 候选队列 ----
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")$LOG_ID)
an <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"), select = "LOG_ID")$LOG_ID
tf <- c("IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "AN_STOP_DATETIME", "SURGERY_DATE", "HOSP_ADMSN_TIME", "HOSP_DISCH_TIME")
info <- fread(find_file("patient_information"), select = c("LOG_ID", tf), colClasses = "character",
              na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")
w("\n## patient_information（按 LOG_ID 去重后 ", format(nrow(info), big.mark = ","), " 台手术）")
for (v in tf) audit(info[[v]], v, "全表")
w("\n## patient_information：候选队列 ", length(cand), " 台；分析队列 ", length(an), " 台")
for (v in tf) audit(info[LOG_ID %in% cand][[v]], v, "候选队列")
for (v in tf) audit(info[LOG_ID %in% an][[v]], v, "分析队列")

# ---- 缓存的化验、用药、血压、出血、导管 ----
w("\n## 化验 / 用药 / flowsheet / 导管（均为分析脚本实际读入的缓存，按脚本中的调用方式整列解析）")
audit(read_parquet(file.path(LOCAL_DIR, "labs_cr_hb.parquet"), col_select = "Collection Datetime")[[1]], "Collection Datetime", "04 肌酐/血红蛋白缓存")
audit(read_parquet(file.path(LOCAL_DIR, "labs_cohort_times.parquet"), col_select = "Collection Datetime")[[1]], "Collection Datetime", "04a 化验覆盖缓存")
audit(read_parquet(file.path(LOCAL_DIR, "meds_cohort_times.parquet"), col_select = "MED_ACTION_TIME")[[1]], "MED_ACTION_TIME", "04a 用药覆盖缓存")
audit(read_parquet(file.path(LOCAL_DIR, "meds_intraop_dose.parquet"), col_select = "MED_ACTION_TIME")[[1]], "MED_ACTION_TIME", "05 升压药缓存")
bpt <- unlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE),
                     function(f) read_parquet(f, col_select = "RECORDED_TIME")[[1]]))
audit(bpt, "RECORDED_TIME", "flow_bp_parts 全部 19 个文件"); rm(bpt)
blt <- unlist(lapply(list.files(file.path(LOCAL_DIR, "flow_blood_parts"), "\\.parquet$", full.names = TRUE),
                     function(f) read_parquet(f, col_select = "RECORDED_TIME")[[1]]))
audit(blt, "RECORDED_TIME", "flow_blood_parts"); rm(blt)
lda <- fread(find_file("patient_lda"), select = c("LOG_ID", "placement_instant"), colClasses = "character",
             na.strings = NA_STRINGS, showProgress = FALSE)
audit(lda$placement_instant, "placement_instant", "patient_lda 全表")

# ---- 同一患者多次手术：平移是否按患者一致（间接检查） ----
info2 <- fread(find_file("patient_information"), select = c("LOG_ID", "MRN", "IN_OR_DTTM"), colClasses = "character",
               na.strings = NA_STRINGS, showProgress = FALSE)
info2 <- unique(info2, by = "LOG_ID")
info2[, in_or := parse_dt(IN_OR_DTTM, "IN_OR_DTTM")]
yy <- info2[, .(span = as.numeric(diff(range(in_or, na.rm = TRUE)), units = "days"), n = .N), by = MRN][n > 1]
w("\n## 同一 MRN 多次手术的时间跨度（天）：患者数 ", format(nrow(yy), big.mark = ","), "；", q(round(yy$span)))
w("（MOVER 描述论文：平移按患者固定，同一患者内部间隔保留；跨度应 ≤ 真实采集期约 7 年，即 ≤ ~2,600 天）")

res <- rbindlist(RES)
safe <- res[, .(field, scope, n_raw = fmt_n(n_raw), fmt, n_na = fmt_n(n_na), pct_na = sprintf("%.3f", pct_na),
                n_lost = fmt_n(n_lost), n_year_out = fmt_n(n_year_out), year_min, year_max)]
w("\n## 汇总表"); w(table_text(safe))
fwrite(safe, file.path(OUT_DIR, "tables", "R2_date_parse_audit.csv"))
rep_$close()
