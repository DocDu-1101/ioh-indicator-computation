# ============================================================
# 第 4a 步：数据完整性审计
# 对象：候选队列中术中血压合格（adequate == TRUE）、≥18 岁、每名患者首次手术
# 内容：方案中每个结局和协变量的覆盖率（总体 + 按手术年份）；
#       化验表、用药表的术前/术中/术后覆盖率与年份范围；术前 MAP 覆盖率
# 只输出覆盖率，不输出任何结局取值或暴露-结局关系。
#
# 输出：output_safe/04a_data_audit.txt（可发给 Claude）
#       derived_local/labs_cohort_times.parquet、meds_cohort_times.parquet（只留本机）
# 首次运行需扫描化验表（3.4 GB）和用药表（7.4 GB），约 30-60 分钟；结果缓存，重跑很快
# ============================================================
source("config.R")
need_pkgs(c("arrow", "dplyr", "readr"))   # 2026-10-10：不再自动安装（见 config.R）
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
options(arrow.use_threads = FALSE)
arrow::set_cpu_count(2)
arrow::set_io_thread_count(2)

rep_ <- open_report(file.path(OUT_DIR, "04a_data_audit.txt"))
w <- rep_$w
w("数据完整性审计    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("说明：只报告覆盖率（有数据的比例）。计数 <", MIN_CELL, " 的格子不显示百分比；",
  "缺数据者 <", MIN_CELL, " 时显示为「≥x%」（下限）。")

COV_OK <- 0.90   # 覆盖率 <90% 的变量不进入主模型（方案调整第 3 条）

# 覆盖率格式化：有数据 <11 → "--"；缺数据 <11（含 0）→ 只给下限，避免反推小格子
fmt_cov <- function(n, d) {
  if (d < MIN_CELL || n < MIN_CELL) return("--")
  if (d - n < MIN_CELL) return(sprintf("≥%.0f%%", floor(100 * (d - (MIN_CELL - 1)) / d)))
  sprintf("%.1f%%", 100 * n / d)
}

# ---------- 1. 审计队列 ----------
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))
expo[, adequate := as.logical(adequate) %in% TRUE]
info <- fread(find_file("patient_information"), colClasses = "character",
              na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% cand$LOG_ID]
d <- merge(cand, info[, !"MRN"], by = "LOG_ID")
d <- merge(d, expo[, .(LOG_ID, adequate, case_min, bp_source)], by = "LOG_ID", all.x = TRUE)
d[, `:=`(in_or  = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"),
         out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"),
         disch  = parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME"),
         surg_date = parse_dt(SURGERY_DATE, "SURGERY_DATE"))]
d[, age := suppressWarnings(as.numeric(BIRTH_DATE))]
a <- d[adequate %in% TRUE & (age >= 18) %in% TRUE]
setorder(a, MRN, in_or)
a <- a[, .SD[1], by = MRN]
a[, year := format(fifelse(is.na(surg_date), in_or, surg_date), "%Y")]
w("\n## 1. 审计队列")
w("术中血压合格、≥18 岁、每名患者首次手术：", fmt_n(nrow(a)), " 台（", fmt_n(uniqueN(a$MRN)), " 人）")
w(table_text(safe_freq(a$year)))
mrns <- unique(a$MRN)

# ---------- 2. 扫描大表（只保留审计队列患者的少数几列，缓存） ----------
scan_big <- function(pattern, cache, keep, filter_fun_arrow, filter_fun_df) {
  if (file.exists(cache)) return(as.data.table(read_parquet(cache)))
  f <- find_file(pattern)
  message("正在扫描 ", basename(f), "（", round(file.size(f) / 1024^3, 1), " GB）……")
  types <- do.call(arrow::schema, lapply(unique(c("MRN", keep)), function(n) arrow::field(n, utf8())))
  res <- tryCatch({
    open_dataset(f, format = "csv",
                 read_options = csv_read_options(block_size = 4L * 1024L * 1024L),
                 convert_options = csv_convert_options(column_types = types)) |>
      filter_fun_arrow() |> select(all_of(keep)) |> collect()
  }, error = function(e) {
    message("    arrow 读取失败（", conditionMessage(e), "），改用备用方案……"); NULL
  })
  if (is.null(res)) {
    cb <- readr::DataFrameCallback$new(function(x, pos) filter_fun_df(x)[, keep])
    res <- readr::read_csv_chunked(f, cb, chunk_size = 500000, progress = FALSE,
                                   col_types = readr::cols(.default = readr::col_character()))
  }
  tmp <- paste0(cache, ".tmp"); write_parquet(as.data.frame(res), tmp); file.rename(tmp, cache)
  as.data.table(res)
}
labs <- scan_big("patient_labs", file.path(LOCAL_DIR, "labs_cohort_times.parquet"),
                 c("MRN", "Lab Name", "Observation Value", "Measurement Units", "Collection Datetime"),
                 function(ds) filter(ds, MRN %in% mrns),
                 function(x) x[x$MRN %in% mrns, ])
setnames(labs, c("MRN", "lab", "val_raw", "unit", "time_raw"))
meds <- scan_big("patient_medications", file.path(LOCAL_DIR, "meds_cohort_times.parquet"),
                 c("MRN", "MEDICATION_NM", "MAR_ACTION_NM", "MED_ACTION_TIME"),
                 function(ds) filter(ds, MRN %in% mrns),
                 function(x) x[x$MRN %in% mrns, ])
setnames(meds, c("MRN", "med", "action", "time_raw"))
labs[, t := parse_dt(time_raw, "Collection Datetime")]
meds[, t := parse_dt(time_raw, "MED_ACTION_TIME")]

# 每个事件相对本次手术的时间段（审计队列每名患者只有一台手术，按 MRN 一对一）
win <- a[, .(MRN, in_or, out_or)]
period <- function(x) {
  x <- merge(x, win, by = "MRN")
  x[, h_pre  := as.numeric(difftime(in_or, t, units = "hours"))]    # >0 = 入室前
  x[, h_post := as.numeric(difftime(t, out_or, units = "hours"))]   # >0 = 出室后
  x
}
labs <- period(labs[!is.na(t)])
meds <- period(meds[!is.na(t)])

# ---------- 3. 覆盖率指标 ----------
has_lab <- function(pat, from_h, to_h, side = c("pre", "post")) {
  side <- match.arg(side)
  x <- labs[grepl(pat, lab, ignore.case = TRUE)]
  x <- if (side == "pre") x[h_pre > from_h & h_pre <= to_h] else x[h_post > from_h & h_post <= to_h]
  a$MRN %in% x$MRN
}
cr_num <- function(x) suppressWarnings(as.numeric(gsub("[<>= ]", "", x)))
# 诊断记录是否存在
dx_v <- fread(find_file("patient_visit"), select = c("LOG_ID"), colClasses = "character", showProgress = FALSE)
dx_h <- fread(find_file("patient_history"), colClasses = "character", showProgress = FALSE)
setnames(dx_h, tolower(names(dx_h)))
# 术前 MAP（flowsheet PRE-OP 记录，入室前 24 小时内）
bp <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), pattern = "\\.parquet$", full.names = TRUE),
                       function(p) as.data.table(read_parquet(p))), fill = TRUE)
bp <- bp[RECORD_TYPE == "PRE-OP" & LOG_ID %in% a$LOG_ID]
bp[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
nm <- bp$FLO_DISPLAY_NAME; v <- bp$MEAS_VALUE
is_map  <- grepl("MAP", nm)
is_pair <- !is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)
sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v)))
dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
bp[, map := fifelse(is_map, suppressWarnings(as.numeric(v)),
                    fifelse(is_pair & grepl("/", v) & sys > dia, (sys + 2 * dia) / 3, NA_real_))]
bp <- merge(bp[!is.na(map) & map >= 20 & map <= 200], a[, .(LOG_ID, in_or)], by = "LOG_ID")
bp <- bp[t <= in_or & t >= in_or - 24 * 3600]
pre_map_n <- bp[, .N, by = LOG_ID]
n_premap <- pre_map_n$N[match(a$LOG_ID, pre_map_n$LOG_ID)]; n_premap[is.na(n_premap)] <- 0

ht_ok <- grepl("^\\s*[0-9.]+\\s*'", a$HEIGHT)
wt_ok <- !is.na(suppressWarnings(as.numeric(a$WEIGHT)))
post_los <- as.numeric(difftime(a$disch, a$out_or, units = "days"))
vaso <- "phenylephrine|norepinephrine|ephedrine|vasopressin|epinephrine"

items <- list(
  # ---- 结局 ----
  list("结局", "术后住院时间（出院 − 出手术室，≥0）", !is.na(post_los) & post_los >= 0),
  list("结局", "出院去向（院内死亡 / 非回家出院）", !is.na(a$DISCH_DISP)),
  list("结局", "AKI：术前 30 天内肌酐", has_lab("^creatinine$", 0, 24 * 30, "pre")),
  list("结局", "AKI：术前 365 天内肌酐", has_lab("^creatinine$", 0, 24 * 365, "pre")),
  list("结局", "AKI：术后 48 小时内肌酐", has_lab("^creatinine$", 0, 48, "post")),
  list("结局", "AKI：术后 7 天内肌酐", has_lab("^creatinine$", 0, 24 * 7, "post")),
  # ---- 协变量 ----
  list("协变量", "年龄", !is.na(a$age)),
  list("协变量", "性别", a$SEX %in% c("Male", "Female")),
  list("协变量", "身高", ht_ok),
  list("协变量", "体重", wt_ok),
  list("协变量", "BMI（身高与体重都有）", ht_ok & wt_ok),
  list("协变量", "ASA 分级", suppressWarnings(as.numeric(a$ASA_RATING_C)) %in% 1:5),
  list("协变量", "基线 eGFR（= 术前 30 天肌酐）", has_lab("^creatinine$", 0, 24 * 30, "pre")),
  list("协变量", "术前血红蛋白（30 天内）", has_lab("^hemoglobin$", 0, 24 * 30, "pre")),
  list("协变量", "诊断：本次就诊有任何诊断记录", a$LOG_ID %in% dx_v$LOG_ID),
  list("协变量", "诊断：既往史有任何记录", a$MRN %in% dx_h$mrn),
  list("协变量", "诊断：两者任一（合并症/贫血/CKD 编码可用）", a$LOG_ID %in% dx_v$LOG_ID | a$MRN %in% dx_h$mrn),
  list("协变量", "手术类型", !is.na(a$proc_group)),
  list("协变量", "手术入路（手术名称）", !is.na(a$PRIMARY_PROCEDURE_NM)),
  list("协变量", "手术时长", !is.na(a$case_min)),
  list("协变量", "手术年份", !is.na(a$year)),
  # ---- 规格曲线所需 ----
  list("规格曲线", "术前 MAP（入室前 24 小时 PRE-OP，≥1 个读数）", n_premap >= 1),
  list("规格曲线", "术前 MAP（≥3 个读数）", n_premap >= 3),
  list("规格曲线", "术中有创动脉血压（03 中选用有创）", a$bp_source %in% "有创动脉"),
  # ---- 化验表 / 用药表整体 ----
  list("化验表", "术前 30 天内有任何化验", a$MRN %in% labs[h_pre > 0 & h_pre <= 24 * 30]$MRN),
  list("化验表", "术前任何时间有化验", a$MRN %in% labs[h_pre > 0]$MRN),
  list("化验表", "术后 7 天内有任何化验", a$MRN %in% labs[h_post > 0 & h_post <= 24 * 7]$MRN),
  list("用药表", "术前 30 天内有任何用药记录", a$MRN %in% meds[h_pre > 0 & h_pre <= 24 * 30]$MRN),
  list("用药表", "术中有任何用药记录", a$MRN %in% meds[h_pre <= 0 & h_post <= 0]$MRN),
  list("用药表", "术中有升压药记录", a$MRN %in% meds[h_pre <= 0 & h_post <= 0 & grepl(vaso, med, ignore.case = TRUE)]$MRN),
  list("用药表", "术后 7 天内有任何用药记录", a$MRN %in% meds[h_post > 0 & h_post <= 24 * 7]$MRN)
)

years <- sort(unique(a$year))
tab <- rbindlist(lapply(items, function(it) {
  ok <- as.logical(it[[3]])
  row <- list(类别 = it[[1]], 项目 = it[[2]], 总体 = fmt_cov(sum(ok), length(ok)),
              达标90 = ifelse(mean(ok) >= COV_OK, "是", "否"))
  for (y in years) row[[y]] <- fmt_cov(sum(ok[a$year == y]), sum(a$year == y))
  as.data.table(row)
}))
w("\n## 2. 覆盖率（总体与按手术年份；「达标90」= 总体覆盖率 ≥90%）")
w("各年份手术数：", paste(sprintf("%s 年 %s", years, fmt_n(as.integer(table(a$year)[years]))), collapse = "；"))
w(table_text(tab))
w("注：术前 MAP 的「入室前 24 小时」时间窗只用于本次审计。合并症按「无记录 = 无」处理，",
  "所以这里报告的是「有没有诊断记录可查」，不是患病率。")

# ---------- 4. 化验表与用药表的年份范围 ----------
yr_range <- function(t) {
  y <- as.integer(format(t, "%Y")); tb <- table(y)
  paste(sprintf("%s：%s", names(tb), fmt_n(as.integer(tb))), collapse = "；")
}
w("\n## 3. 年份范围（审计队列患者的记录，按记录时间所在年份计行数）")
w("化验表（全部）：", yr_range(labs$t))
w("  术前（入室前）：", yr_range(labs[h_pre > 0]$t))
w("  术后（出室后）：", yr_range(labs[h_post > 0]$t))
w("用药表（全部）：", yr_range(meds$t))
w("  术前（入室前）：", yr_range(meds[h_pre > 0]$t))
w("  术后（出室后）：", yr_range(meds[h_post > 0]$t))

# ---------- 5. 术前 MAP 读数个数分布（规格曲线的相对阈值用） ----------
q <- quantile(n_premap, c(.1, .25, .5, .75, .9), names = FALSE)
w(sprintf("\n## 4. 每台手术入室前 24 小时 PRE-OP MAP 读数个数：P10=%.0f P25=%.0f 中位=%.0f P75=%.0f P90=%.0f",
          q[1], q[2], q[3], q[4], q[5]))

w("\n完成。请把本文件发给 Claude。derived_local/ 只留本机。")
rep_$close()
message("\n完成！请把 ", file.path(OUT_DIR, "04a_data_audit.txt"), " 发给 Claude。")
