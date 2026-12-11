# 阶段 14：用药缓存两次运行 MD5 不同的原因排查——parquet 写入/读回是否改变了含非法 UTF-8 的字符串
# 只输出计数，不输出记录内容
source("config.R")
need_pkgs(c("readr", "arrow"))
suppressPackageStartupMessages(library(arrow))
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
mrns <- unique(cand$MRN)
keep <- c("MRN", "MEDICATION_NM", "MAR_ACTION_NM", "MED_ACTION_TIME")
cb <- readr::DataFrameCallback$new(function(x, pos) x[x$MRN %in% mrns, keep])
r <- as.data.table(readr::read_csv_chunked(find_file("patient_medications"), cb, chunk_size = 500000, progress = FALSE,
                                           col_types = readr::cols(.default = readr::col_character())))
con <- file(file.path(OUT_DIR, "R14_parquet_roundtrip.txt"), "wt", encoding = "UTF-8")
cat(sprintf("读取行数 %d\n", nrow(r)), file = con)
for (v in keep) cat(sprintf("  %s：非法 UTF-8 字符串 %d；含非 ASCII 字符的字符串 %d\n", v, sum(!validUTF8(r[[v]]), na.rm = TRUE),
                            sum(grepl("[^\\x01-\\x7F]", r[[v]], useBytes = TRUE), na.rm = TRUE)), file = con)
f1 <- tempfile(fileext = ".parquet"); f2 <- tempfile(fileext = ".parquet")
write_parquet(as.data.frame(r), f1); write_parquet(as.data.frame(r), f2)
cat(sprintf("同一数据写两次 parquet：文件 MD5 相同 %s\n", unname(tools::md5sum(f1) == tools::md5sum(f2))), file = con)
b1 <- as.data.table(read_parquet(f1)); b2 <- as.data.table(read_parquet(f2))
for (v in keep) cat(sprintf("  %s：写入读回后与原值不同 %d（第一份）/ %d（第二份）；两份读回之间不同 %d\n", v,
                            sum(b1[[v]] != r[[v]], na.rm = TRUE), sum(b2[[v]] != r[[v]], na.rm = TRUE), sum(b1[[v]] != b2[[v]], na.rm = TRUE)), file = con)
bad <- which(!validUTF8(r$MEDICATION_NM) | !validUTF8(r$MED_ACTION_TIME))
cat(sprintf("非法 UTF-8 所在行中，读回后改变的行数：%d / %d\n", sum(b1$MEDICATION_NM[bad] != r$MEDICATION_NM[bad] | b1$MED_ACTION_TIME[bad] != r$MED_ACTION_TIME[bad], na.rm = TRUE), length(bad)), file = con)
close(con)
cat(readLines(file.path(OUT_DIR, "R14_parquet_roundtrip.txt"), encoding = "UTF-8"), sep = "\n")
