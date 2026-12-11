# ============================================================
# 第 3 步：从 flowsheets 提取候选队列的术中血压，计算低血压暴露
# 前提：已经成功运行 02_feasibility.R（会生成 derived_local/cohort_candidates.csv）
#
# 为什么用 arrow：flowsheet_part1.csv 有 48GB，普通读法会内存不足。
# arrow 会"边读边筛"，只把候选队列手术的血压行留下来，内存占用很小。
# 运行时间：取决于硬盘速度，约 1 到 3 小时，期间别让电脑休眠。中断后重跑会接着上次的进度。
#
# 输出：output_safe/03_exposure_summary.txt（可发给 Claude）
#       derived_local/flow_bp_parts/      （筛出的血压原始行，只留本机）
#       derived_local/exposure_ioh.csv    （每台手术的暴露指标，只留本机）
# 注意：本脚本只描述暴露分布，不碰任何结局变量。
# ============================================================
source("config.R")
need_pkgs(c("arrow", "dplyr", "readr"))   # 2026-10-10：不再自动安装（见 config.R）
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
# Windows 上限制并行读取，避免「系统资源不足」(error 1450)
options(arrow.use_threads = FALSE)
arrow::set_cpu_count(2)
arrow::set_io_thread_count(2)

rep_ <- open_report(file.path(OUT_DIR, "03_exposure_summary.txt"))
w <- rep_$w
w("术中血压暴露：描述性报告    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

# ---------- 参数（写进论文方法部分，事先固定） ----------
MAP_THRESH   <- 65     # 主要阈值 mmHg
MAP_THRESH2  <- 55     # 敏感性分析阈值
CARRY_MAX    <- 15     # 每个读数最多向后延续 15 分钟（防止监测中断被当成正常/低血压）
ART_MIN_N    <- 10     # 有 ≥10 个动脉血压读数的手术，用有创血压；否则用无创血压
MAP_RANGE    <- c(20, 200)   # 视为伪差而剔除的范围之外
MIN_COVERAGE <- 0.5    # 血压记录覆盖手术时长 <50% 的手术标记为数据不足

# ---------- 1. 候选队列 ----------
cand_file <- file.path(LOCAL_DIR, "cohort_candidates.csv")
if (!file.exists(cand_file)) stop("找不到 ", cand_file, "，请先运行 02_feasibility.R")
cand <- fread(cand_file, colClasses = "character")
ids <- unique(cand$LOG_ID)
w("候选队列手术数：", fmt_n(length(ids)))

# ---------- 2. 检查 flowsheet 文件表头是否一致 ----------
fs <- list_data_files()
fs <- fs[grepl("flowsheet", basename(fs), ignore.case = TRUE)]
if (!length(fs)) stop("没有找到 flowsheet 文件，请检查解压情况")
hdrs <- lapply(fs, function(f) gsub('"', "", strsplit(readLines(f, n = 1, warn = FALSE), ",")[[1]]))
same <- vapply(hdrs, identical, logical(1), hdrs[[1]])
if (!all(same)) {
  for (i in seq_along(fs)) w(rel_path(fs[i]), "：", paste(hdrs[[i]], collapse = " | "))
  rep_$close(); stop("flowsheet 文件的列不一致，请把 03_exposure_summary.txt 发给 Claude")
}
cols <- hdrs[[1]]; cols[cols == ""] <- "V1"
w("flowsheet 文件数：", length(fs), "    列：", paste(cols, collapse = ", "))

# ---------- 3. 边读边筛（一次一个文件，可续跑） ----------
# 每个 flowsheet 文件单独扫描，结果存成一个小 parquet 文件。
# 中途中断后重新运行，已完成的文件会自动跳过。
parts_dir <- file.path(LOCAL_DIR, "flow_bp_parts")
dir.create(parts_dir, showWarnings = FALSE, recursive = TRUE)
keep_cols <- c("LOG_ID", "FLO_DISPLAY_NAME", "RECORD_TYPE", "RECORDED_TIME", "MEAS_VALUE")
need_types <- arrow::schema(LOG_ID = utf8(), MRN = utf8(), FLO_NAME = utf8(), FLO_DISPLAY_NAME = utf8(),
                            RECORD_TYPE = utf8(), RECORDED_TIME = utf8(), MEAS_VALUE = utf8(), UNITS = utf8())

scan_arrow <- function(f) {
  ds <- open_dataset(f, format = "csv",
                     read_options = csv_read_options(block_size = 4L * 1024L * 1024L),
                     convert_options = csv_convert_options(column_types = need_types))
  ds |>
    filter(LOG_ID %in% ids, grepl("MAP|BP", FLO_DISPLAY_NAME)) |>
    select(all_of(keep_cols)) |>
    collect()
}
# 备用方案：arrow 失败时用 readr 分块读取（慢，但几乎不占内存）
scan_readr <- function(f) {
  cb <- readr::DataFrameCallback$new(function(x, pos) {
    x[x$LOG_ID %in% ids & grepl("MAP|BP", x$FLO_DISPLAY_NAME), keep_cols]
  })
  readr::read_csv_chunked(f, cb, chunk_size = 500000, progress = FALSE,
                          col_types = readr::cols(.default = readr::col_character()))
}

# 先扫小文件，大文件（part1，48GB）放最后
fs <- fs[order(file.size(fs))]
for (i in seq_along(fs)) {
  f <- fs[i]
  out <- file.path(parts_dir, paste0(tools::file_path_sans_ext(basename(f)), ".parquet"))
  if (file.exists(out)) { message(sprintf("[%d/%d] 已完成，跳过：%s", i, length(fs), basename(f))); next }
  message(sprintf("[%d/%d] %s  正在扫描：%s（%.1f GB）", i, length(fs), format(Sys.time(), "%H:%M"),
                  basename(f), file.size(f) / 1024^3))
  res <- tryCatch(scan_arrow(f), error = function(e) {
    message("    arrow 读取失败（", conditionMessage(e), "），改用备用方案，会慢一些……")
    NULL
  })
  if (is.null(res)) res <- scan_readr(f)
  tmp <- paste0(out, ".tmp")
  write_parquet(as.data.frame(res), tmp)
  file.rename(tmp, out)                 # 写完才改名，中断不会留下半成品
  message(sprintf("    完成，筛出 %s 行", format(nrow(res), big.mark = ",")))
  rm(res); invisible(gc())
}
message("全部 flowsheet 扫描完成。")

bp <- rbindlist(lapply(list.files(parts_dir, pattern = "\\.parquet$", full.names = TRUE),
                       function(p) as.data.table(read_parquet(p))), fill = TRUE)
if (!nrow(bp)) {
  rep_$close()
  stop("在 flowsheets 里没有匹配到候选队列的血压记录，可能是 LOG_ID 格式不一致。请告诉 Claude。")
}
w("筛出的血压相关记录行数：", fmt_n(nrow(bp)), "    涉及手术数：", fmt_n(uniqueN(bp$LOG_ID)))
w("\n  -- 血压条目名称")
w(table_text(safe_freq(bp$FLO_DISPLAY_NAME, top = 50)))
w("\n  -- RECORD_TYPE")
w(table_text(safe_freq(bp$RECORD_TYPE)))

# ---------- 4. 时间解析 ----------
bp[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]

# 手术时间窗：入手术室到出手术室；缺失时用麻醉开始到结束
info <- fread(find_file("patient_information"), colClasses = "character",
              na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info[LOG_ID %in% ids], by = "LOG_ID")
info[, `:=`(in_or  = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"),
            out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"),
            an_s   = parse_dt(AN_START_DATETIME, "AN_START_DATETIME"),
            an_e   = parse_dt(AN_STOP_DATETIME, "AN_STOP_DATETIME"))]
info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
info[, win_end   := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
info[, win_src   := fifelse(!is.na(in_or) & !is.na(out_or), "手术室进出时间", "麻醉起止时间")]
info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]
w("\n## 手术时间窗")
w("有可用时间窗的手术：", fmt_n(sum(!is.na(info$win_start))), " / ", fmt_n(nrow(info)))
w(table_text(safe_freq(info[!is.na(win_start)]$win_src)))
info[, case_min := as.numeric(difftime(win_end, win_start, units = "mins"))]

# ---------- 5. 计算每个读数的 MAP ----------
nm <- bp$FLO_DISPLAY_NAME
bp[, is_map  := grepl("MAP", nm)]
bp[, is_pair := !is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)]
bp[, source  := fifelse(grepl("ART|A-line", nm, ignore.case = TRUE), "有创动脉", "无创袖带")]
bp <- bp[is_map | is_pair]

v <- bp$MEAS_VALUE
sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v)))
dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
bp[, map := fifelse(is_map, suppressWarnings(as.numeric(v)),
                    fifelse(grepl("/", v) & sys > dia, (sys + 2 * dia) / 3, NA_real_))]
w("\n## MAP 换算")
w("直接 MAP 读数：", fmt_n(sum(bp$is_map)), "    由收缩/舒张压换算：", fmt_n(sum(bp$is_pair & !is.na(bp$map))))
n0 <- sum(!is.na(bp$map))
bp <- bp[!is.na(map) & !is.na(t) & map >= MAP_RANGE[1] & map <= MAP_RANGE[2]]
w("剔除伪差（MAP <", MAP_RANGE[1], " 或 >", MAP_RANGE[2], "）的读数：", fmt_n(n0 - nrow(bp)))

# 只保留时间窗内的读数
bp <- merge(bp, info[!is.na(win_start), .(LOG_ID, win_start, win_end)], by = "LOG_ID")
bp <- bp[t >= win_start & t <= win_end]

# 每台手术选数据源：有足够有创读数用有创，否则用无创
src_n <- bp[, .(n_art = sum(source == "有创动脉")), by = LOG_ID]
bp <- merge(bp, src_n, by = "LOG_ID")
bp <- bp[(n_art >= ART_MIN_N & source == "有创动脉") | (n_art < ART_MIN_N & source == "无创袖带")]
# 同一时刻多个读数：直接 MAP 优先，再取中位数
bp[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
bp <- bp[keep == TRUE]
bp <- bp[, .(map = median(map), source = source[1]), by = .(LOG_ID, t, win_start, win_end)]

# ---------- 6. 计算暴露指标 ----------
setorder(bp, LOG_ID, t)
bp[, t_next := shift(t, type = "lead"), by = LOG_ID]
bp[, t_stop := pmin(fifelse(is.na(t_next), win_end, t_next), t + CARRY_MAX * 60, win_end)]
bp[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]

expo <- bp[, .(
  n_readings   = .N,
  bp_source    = source[1],
  monitored_min = sum(dur),
  min_below65  = sum(dur[map < MAP_THRESH]),
  min_below55  = sum(dur[map < MAP_THRESH2]),
  auc65        = sum(pmax(MAP_THRESH - map, 0) * dur),        # mmHg·min
  twa65        = sum(pmax(MAP_THRESH - map, 0) * dur) / sum(dur),  # 时间加权平均，mmHg
  map_median   = median(map)
), by = LOG_ID]
expo <- merge(info[, .(LOG_ID, case_min)], expo, by = "LOG_ID", all.x = TRUE)
expo[, coverage := monitored_min / case_min]
expo[, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= MIN_COVERAGE) %in% TRUE]
fwrite(expo, file.path(LOCAL_DIR, "exposure_ioh.csv"))

# ---------- 7. 汇总报告（只有分布，不含个人记录） ----------
w("\n## 暴露数据质量")
w("有时间窗内血压读数的手术：", fmt_n(sum(!is.na(expo$n_readings))), " / ", fmt_n(nrow(expo)))
w("满足质量标准（≥10 个读数且覆盖 ≥", 100 * MIN_COVERAGE, "% 手术时长）：", fmt_n(sum(expo$adequate)))
w(table_text(safe_freq(expo[adequate == TRUE]$bp_source)))

qs <- function(x, lab) {
  q <- quantile(x, c(.1, .25, .5, .75, .9), na.rm = TRUE, names = FALSE)
  w(sprintf("%-28s P10=%.1f  P25=%.1f  中位=%.1f  P75=%.1f  P90=%.1f", lab, q[1], q[2], q[3], q[4], q[5]))
}
e <- expo[adequate == TRUE]
w("\n## 暴露分布（仅质量合格的手术）")
qs(e$case_min,      "手术时长（分钟）")
qs(e$coverage * 100, "血压覆盖率（%）")
qs(e$n_readings,    "读数个数")
qs(e$map_median,    "术中 MAP 中位数（mmHg）")
qs(e$min_below65,   "MAP<65 累计分钟")
qs(e$min_below55,   "MAP<55 累计分钟")
qs(e$auc65,         "MAP<65 曲线下面积")
qs(e$twa65,         "TWA-MAP<65（mmHg）")
w("\n任何时刻 MAP<65 的手术占比：", round(100 * mean(e$min_below65 > 0), 1), "%")
cuts <- cut(e$min_below65, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0", "0-5", "5-15", "15-30", ">30"))
w("\n  -- MAP<65 累计分钟分组（初步，最终分组在分析计划中固定）")
w(table_text(safe_freq(as.character(cuts))))

w("\n完成。请把本文件发给 Claude。derived_local/ 只留本机。")
rep_$close()
message("\n完成！请把 ", file.path(OUT_DIR, "03_exposure_summary.txt"), " 发给 Claude。")
