# 阶段 14：flow_bp_parts（保留未重跑）的抽查——从原始 flowsheet 重新抽取两个文件，与已保存的 parquet 逐行比对
# 03 的 arrow 路径因 csv_convert_options(column_types=) 在 arrow 25 下无效而报错，实际走 readr 备用路径；这里用同一路径
# 只输出计数，不输出记录
source("config.R")
need_pkgs(c("readr", "arrow"))
suppressPackageStartupMessages(library(arrow))
ids <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")$LOG_ID)
keep_cols <- c("LOG_ID", "FLO_DISPLAY_NAME", "RECORD_TYPE", "RECORDED_TIME", "MEAS_VALUE")
fs <- list_data_files(); fs <- fs[grepl("flowsheet", basename(fs), ignore.case = TRUE)]
con <- file(file.path(OUT_DIR, "R14_bp_parts_check.txt"), "wt", encoding = "UTF-8")
for (nm in c("flowsheet_part3", "flowsheet_part2")) {
  f <- fs[tools::file_path_sans_ext(basename(fs)) == nm]
  cb <- readr::DataFrameCallback$new(function(x, pos) x[x$LOG_ID %in% ids & grepl("MAP|BP", x$FLO_DISPLAY_NAME), keep_cols])
  fresh <- as.data.table(readr::read_csv_chunked(f, cb, chunk_size = 500000, progress = FALSE, col_types = readr::cols(.default = readr::col_character())))
  saved <- as.data.table(read_parquet(file.path(LOCAL_DIR, "flow_bp_parts", paste0(nm, ".parquet"))))
  same_n <- nrow(fresh) == nrow(saved)
  nd <- if (same_n) sapply(keep_cols, function(v) sum(!(fresh[[v]] == saved[[v]] | (is.na(fresh[[v]]) & is.na(saved[[v]]))), na.rm = TRUE) +
                             sum(xor(is.na(fresh[[v]]), is.na(saved[[v]])))) else NA
  cat(sprintf("%s（%.1f GB）：重新抽取 %d 行，已保存 %d 行；按行比较不同的单元格：%s\n", nm, file.size(f) / 1024^3, nrow(fresh), nrow(saved),
              if (same_n) paste(sprintf("%s %d", keep_cols, nd), collapse = "；") else "行数不同"), file = con)
}
close(con)
cat(readLines(file.path(OUT_DIR, "R14_bp_parts_check.txt"), encoding = "UTF-8"), sep = "\n")
