# ============================================================
# T8a（v2.1）MOVER：逐个文件重新扫描全部 flowsheet，提取血压记录（只用暴露数据）
# 筛选与 R0（03_intraop_bp_exposure.R）相同的记录类型：名称含 MAP 的读数，以及收缩/舒张压成对记录（^BP$、^NIBP$、BP (ART)、BP-ART），
# 即 prep_bp_rows() 会保留的全部名称；R0 先按「MAP|BP」粗筛再由 prep_bp_rows() 细筛，这里直接按细筛条件扫描，结果相同。
# 不按 LOG_ID 限制（全部 EPIC 手术）。逐文件流式写出（arrow write_dataset，不把整个文件读入内存），按 LOG_ID 末两位分 100 桶，
# 存 derived_local/U9b_flow/<文件名>/bucket=xx/；每个文件完成后写完成标记，重新运行时跳过已完成的文件（断点续跑）。
# 只保留列：LOG_ID, FLO_DISPLAY_NAME, RECORD_TYPE, RECORDED_TIME, MEAS_VALUE
# 输出摘要：output_safe/U9_tables/U9b_T8a_mover_extract.txt（只含文件名、行数、用时）
# ============================================================
source("config.R")
need_pkgs(c("arrow", "dplyr"))
suppressPackageStartupMessages({ library(arrow); library(dplyr, warn.conflicts = FALSE) })
OUTD <- file.path(LOCAL_DIR, "U9b_flow"); dir.create(OUTD, showWarnings = FALSE, recursive = TRUE)
SUM <- file.path(OUT_DIR, "U9_tables", "U9b_T8a_mover_extract.txt"); dir.create(dirname(SUM), showWarnings = FALSE)
fs <- list_data_files(); fs <- fs[grepl("flowsheet", basename(fs))]
fs <- fs[order(file.size(fs))]                       # 先小后大（part1 约 52 GB 最后）
SCH <- arrow::schema(V1 = utf8(), LOG_ID = utf8(), MRN = utf8(), FLO_NAME = utf8(), FLO_DISPLAY_NAME = utf8(),
                     RECORD_TYPE = utf8(), RECORDED_TIME = utf8(), MEAS_VALUE = utf8(), UNITS = utf8())
NAME_RE <- "MAP|^BP$|^NIBP$|BP \\(ART\\)|BP-ART"     # = prep_bp_rows() 中 is_map | is_pair 的条件
for (f in fs) {
  stem <- tools::file_path_sans_ext(basename(f)); od <- file.path(OUTD, stem); done <- file.path(OUTD, paste0("_done_", stem, ".txt"))
  if (file.exists(done)) { message("已完成，跳过：", stem); next }
  # 表头检查只读第一行（fread 即使 nrows = 0 也要映射整个文件，48 GB 的 part1 会失败）；首列表头为空，对应 V1
  h <- gsub('^"|"$', "", strsplit(readLines(f, n = 1L, warn = FALSE), ",", fixed = TRUE)[[1]]); h[h == ""] <- "V1"
  stopifnot(identical(h, names(SCH)))
  unlink(od, recursive = TRUE)                       # 清除上次中断留下的部分输出
  t0 <- Sys.time(); message(format(t0, "%H:%M:%S"), " 扫描 ", stem, sprintf("（%.1f GB）", file.size(f) / 1e9))
  ds <- open_dataset(f, format = "csv", schema = SCH,
                     read_options = csv_read_options(block_size = 8L * 1024L * 1024L, skip_rows = 1L, column_names = names(SCH)))
  q <- ds |> filter(grepl(NAME_RE, FLO_DISPLAY_NAME)) |>
    select(LOG_ID, FLO_DISPLAY_NAME, RECORD_TYPE, RECORDED_TIME, MEAS_VALUE) |>
    mutate(bucket = stringr::str_sub(LOG_ID, -2L, -1L))     # LOG_ID 末两位（arrow 的 substr 不支持随行变化的起点）
  write_dataset(q, od, format = "parquet", partitioning = "bucket", max_rows_per_file = 5e6)
  n <- if (dir.exists(od)) open_dataset(od) |> summarise(n = n()) |> collect() else data.frame(n = 0L)   # 没有血压记录的文件（如 part3）不写出目录
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  writeLines(sprintf("%s\t%.2f GB\t%d 行\t%.0f 秒", stem, file.size(f) / 1e9, n$n, secs), done)
  message(sprintf("    完成：%s 行，%.0f 秒", format(n$n, big.mark = ","), secs)); invisible(gc())
}
d <- rbindlist(lapply(list.files(OUTD, "^_done_", full.names = TRUE), function(x) fread(x, header = FALSE, sep = "\t")))
writeLines(c(sprintf("MOVER flowsheet 全库扫描摘要    %s", format(Sys.time(), "%Y-%m-%d %H:%M")),
             sprintf("文件 %d / %d 个完成；合计 %s 行", nrow(d), length(fs), format(sum(as.numeric(gsub("[^0-9]", "", d$V3))), big.mark = ",")),
             paste(d$V1, d$V2, d$V3, d$V4, sep = "  ")), SUM)
