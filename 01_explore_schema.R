# ============================================================
# 第 1 步：探查数据结构（只输出列名、类型、缺失率、分类频数，不输出任何患者记录）
# 运行时间：小表几秒；10G 级大表可能 5 到 20 分钟，请耐心等待
# 输出：output_safe/01_schema_summary.txt  —— 这个文件可以发给 Claude
# ============================================================
source("config.R")

rep_ <- open_report(file.path(OUT_DIR, "01_schema_summary.txt"))
w <- rep_$w

id_like   <- "MRN|LOG_ID|PAT_ID|CSN|^ENC|^ID$|_ID$"
text_like <- "NOTE|TEXT|COMMENT|NARRATIVE"
date_re   <- "^\\d{4}-\\d{1,2}-\\d{1,2}|^\\d{1,2}/\\d{1,2}/\\d{2,4}"

# 读样本：小文件读前 20 万行；大文件从 5 个位置各取 5 万行，避免只看到开头几个患者
read_sample <- function(f, n_rows) {
  if (is.na(n_rows) || n_rows <= 250000) {
    return(fread(f, nrows = 200000, colClasses = "character", na.strings = NA_STRINGS,
                 showProgress = FALSE))
  }
  hdr <- names(fread(f, nrows = 0))
  offsets <- floor(seq(0, n_rows - 50000, length.out = 5))
  parts <- lapply(offsets, function(k) tryCatch(
    fread(f, skip = k + 1, nrows = 50000, header = FALSE, col.names = hdr,
          colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE),
    error = function(e) NULL))
  rbindlist(parts[!vapply(parts, is.null, logical(1))], fill = TRUE)
}

files <- list_data_files()
w("MOVER 表结构探查    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("找到数据文件数：", length(files))
if (!length(files)) {
  w("没有找到 .csv/.txt 文件。请确认已经把 .tar.gz 解压（7-Zip 需要解压两次），并检查 config.R 里的 DATA_DIR。")
  rep_$close(); stop("没有数据文件")
}
for (f in files) w("  - ", rel_path(f), "  (", round(file.size(f) / 1024^2, 1), " MB)")

for (f in files) {
  w("\n", strrep("=", 70))
  w("文件：", rel_path(f), "    大小：", round(file.size(f) / 1024^2, 1), " MB")
  message("正在处理：", rel_path(f))
  n_rows <- tryCatch(count_lines(f) - 1, error = function(e) NA)
  w("约总行数（不含表头）：", format(n_rows, big.mark = ","))

  smp <- tryCatch(read_sample(f, n_rows), error = function(e) {
    w("  读取失败：", conditionMessage(e)); NULL })
  if (is.null(smp) || !nrow(smp)) next
  w("样本行数：", format(nrow(smp), big.mark = ","), "    列数：", ncol(smp))
  w(sprintf("%-38s %-8s %7s %9s  %s", "列名", "类型", "缺失%", "不同值数", "分布/说明"))

  freq_cols <- character()
  for (col in names(smp)) {
    x <- smp[[col]]
    miss <- round(100 * mean(is.na(x)), 1)
    xs <- x[!is.na(x)]
    nuniq <- length(unique(xs))
    num <- suppressWarnings(as.numeric(xs))
    is_num <- length(xs) > 0 && mean(!is.na(num)) > 0.95
    is_date <- length(xs) > 0 && mean(grepl(date_re, head(xs, 2000))) > 0.8
    type <- if (is_date) "日期" else if (is_num) "数值" else "文本"

    info <- ""
    if (grepl(id_like, col, ignore.case = TRUE)) {
      info <- "[ID 列，不展示取值]"
    } else if (grepl(text_like, col, ignore.case = TRUE)) {
      info <- "[自由文本，不展示]"
    } else if (is_date) {
      yrs <- suppressWarnings(as.integer(regmatches(head(xs, 50000), regexpr("\\d{4}", head(xs, 50000)))))
      info <- if (length(yrs)) sprintf("年份范围 %d-%d", min(yrs), max(yrs)) else ""
    } else if (is_num && nuniq > 20) {
      q <- quantile(num, c(.01, .25, .5, .75, .99), na.rm = TRUE, names = FALSE)
      info <- sprintf("P1=%.4g P25=%.4g 中位=%.4g P75=%.4g P99=%.4g", q[1], q[2], q[3], q[4], q[5])
    } else if (length(xs) && mean(nchar(head(xs, 2000))) > 60) {
      info <- "[长文本，不展示]"
    } else if (nuniq <= 5000) {
      info <- "[分类变量，见下方频数表]"
      freq_cols <- c(freq_cols, col)
    } else {
      info <- "[取值过多，不展示]"
    }
    w(sprintf("%-38s %-8s %7.1f %9s  %s", col, type, miss, format(nuniq, big.mark = ","), info))
  }

  for (col in freq_cols) {
    top <- if (grepl("NAME|_NM|DESC|ELEMENT|COMPONENT|MEAS|FLO|DISP|TYPE|ROUTE|UNIT", col, ignore.case = TRUE)) 300 else 40
    w("\n  -- 频数：", col, "（样本内，计数 <", MIN_CELL, " 的类别已合并）")
    w(table_text(safe_freq(smp[[col]], top = top)))
  }
  rm(smp); invisible(gc())
}

w("\n完成。请把本文件发给 Claude。")
rep_$close()
message("\n完成！请把 ", file.path(OUT_DIR, "01_schema_summary.txt"), " 发给 Claude。")
