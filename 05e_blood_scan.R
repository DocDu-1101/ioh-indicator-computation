# ============================================================
# 第 5e 步（事后分析，冻结后决定）：从 flowsheets 提取候选队列的术中出血（QBL/EBL）与输血记录
# 逐文件扫描、结果存 derived_local/flow_blood_parts/*.parquet，可断点续跑
# 进度写入 output_safe/_blood_scan_progress.txt（只有文件名和行数）
# ============================================================
source("config.R")
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
options(arrow.use_threads = FALSE)
arrow::set_cpu_count(2)
arrow::set_io_thread_count(2)

prog <- file.path(OUT_DIR, "_blood_scan_progress.txt")
logp <- function(...) cat(format(Sys.time(), "%H:%M:%S"), " ", ..., "\n", sep = "", file = prog, append = TRUE)
ids <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")$LOG_ID)
fs <- list_data_files()
fs <- fs[grepl("flowsheet", basename(fs), ignore.case = TRUE)]
fs <- fs[order(file.size(fs))]
parts <- file.path(LOCAL_DIR, "flow_blood_parts")
dir.create(parts, showWarnings = FALSE, recursive = TRUE)
keep <- c("LOG_ID", "FLO_NAME", "FLO_DISPLAY_NAME", "RECORD_TYPE", "RECORDED_TIME", "MEAS_VALUE", "UNITS")
types <- do.call(arrow::schema, lapply(keep, function(n) arrow::field(n, utf8())))
PAT <- "QBL|EBL|[Bb]lood [Ll]oss|Blood Administration|[Tt]ransfus"

logp("开始：", length(fs), " 个文件")
for (i in seq_along(fs)) {
  f <- fs[i]
  out <- file.path(parts, paste0(tools::file_path_sans_ext(basename(f)), ".parquet"))
  if (file.exists(out)) { logp(sprintf("[%d/%d] 已完成，跳过 %s", i, length(fs), basename(f))); next }
  logp(sprintf("[%d/%d] 扫描 %s（%.1f GB）", i, length(fs), basename(f), file.size(f) / 1024^3))
  # 第一列列名为空，arrow 不接受；自己提供列名（空名改为 V1）并跳过表头行
  hdr <- gsub('"', "", strsplit(readLines(f, n = 1, warn = FALSE), ",")[[1]]); hdr[hdr == ""] <- "V1"
  res <- tryCatch(
    open_dataset(f, format = "csv",
                 read_options = csv_read_options(block_size = 4L * 1024L * 1024L, column_names = hdr, skip_rows = 1),
                 convert_options = csv_convert_options(col_types = types)) |>
      filter(LOG_ID %in% ids, grepl(PAT, FLO_DISPLAY_NAME) | grepl(PAT, FLO_NAME)) |>
      select(all_of(keep)) |> collect(),
    error = function(e) { logp("    arrow 失败：", conditionMessage(e), "；改用 readr"); NULL })
  if (is.null(res)) {
    cb <- readr::DataFrameCallback$new(function(x, pos)
      x[x$LOG_ID %in% ids & (grepl(PAT, x$FLO_DISPLAY_NAME) | grepl(PAT, x$FLO_NAME)), keep])
    res <- readr::read_csv_chunked(f, cb, chunk_size = 500000, progress = FALSE,
                                   col_types = readr::cols(.default = readr::col_character()))
  }
  tmp <- paste0(out, ".tmp"); write_parquet(as.data.frame(res), tmp); file.rename(tmp, out)
  logp(sprintf("    完成，%s 行", format(nrow(res), big.mark = ",")))
  rm(res); invisible(gc())
}
logp("全部完成")
