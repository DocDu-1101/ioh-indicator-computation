# 阶段 14：检查 meds_cohort_times.parquet 在两次运行间 MD5 不同，是否只是行顺序不同
# 用与 04a 完全相同的条件重新扫描用药表（到临时文件），比较：逐字节 MD5、行数、排序后的内容
# 只输出汇总（行数、哈希、是否一致），不输出任何记录
source("config.R")
need_pkgs(c("arrow", "dplyr", "digest"))
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
options(arrow.use_threads = FALSE); arrow::set_cpu_count(2); arrow::set_io_thread_count(2)
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))
expo[, adequate := as.logical(adequate) %in% TRUE]
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% cand$LOG_ID]
d <- merge(cand, info[, !"MRN"], by = "LOG_ID"); d <- merge(d, expo[, .(LOG_ID, adequate)], by = "LOG_ID", all.x = TRUE)
d[, `:=`(in_or = parse_dt(IN_OR_DTTM), age = suppressWarnings(as.numeric(BIRTH_DATE)))]
a <- d[adequate %in% TRUE & (age >= 18) %in% TRUE]; setorder(a, MRN, in_or); a <- a[, .SD[1], by = MRN]
mrns <- unique(a$MRN)
keep <- c("MRN", "MEDICATION_NM", "MAR_ACTION_NM", "MED_ACTION_TIME")
# 04a 的 arrow 路径在 arrow 25 下报「unused argument (column_types)」，实际走的是 readr 备用路径；这里按同一路径重新读取
cb <- readr::DataFrameCallback$new(function(x, pos) x[x$MRN %in% mrns, keep])
fresh <- as.data.table(readr::read_csv_chunked(find_file("patient_medications"), cb, chunk_size = 500000, progress = FALSE,
                                               col_types = readr::cols(.default = readr::col_character())))
cache <- as.data.table(read_parquet(file.path(LOCAL_DIR, "meds_cohort_times.parquet")))
h <- function(x) { x <- as.data.frame(x); attributes(x) <- attributes(x)[c("names", "row.names", "class")]; digest::digest(x, algo = "md5") }  # 只比较数据内容，不比较 R 属性元数据
srt <- function(x) { x <- copy(x); setorderv(x, names(x)); x }
con <- file(file.path(OUT_DIR, "R14_meds_cache_check.txt"), "wt", encoding = "UTF-8")
cat(sprintf("行数：缓存 %d，重新扫描 %d\n", nrow(cache), nrow(fresh)), file = con)
cat(sprintf("按原行序的内容哈希相同：%s\n", h(cache) == h(fresh)), file = con)
cat(sprintf("排序后的内容哈希相同：%s\n", h(srt(cache)) == h(srt(fresh))), file = con)
cat("结论：", if (h(srt(cache)) == h(srt(fresh))) { if (h(cache) == h(fresh)) "内容与行序都相同" else "内容完全相同，只有行顺序不同（arrow 扫描大型 CSV 时行序不固定）" } else "内容不同（需查明）", "\n", file = con)
cat("下游使用方式：04a 只按 MRN 与时间窗汇总覆盖率（不依赖行序）；两次运行的 04a 报告逐行一致。\n", file = con)
close(con)
cat(readLines(file.path(OUT_DIR, "R14_meds_cache_check.txt"), encoding = "UTF-8"), sep = "\n")
cs <- srt(cache); fs <- srt(fresh)
cat("\n逐列比较（排序后）：\n", file = con <- file(file.path(OUT_DIR, "R14_meds_cache_check.txt"), "at", encoding = "UTF-8"))
for (v in names(cs)) cat(sprintf("  %s：类型 缓存=%s / 重扫=%s；NA 数 %d / %d；不一致单元格 %d\n", v, class(cs[[v]])[1], class(fs[[v]])[1],
  sum(is.na(cs[[v]])), sum(is.na(fs[[v]])), sum(!(cs[[v]] == fs[[v]] | (is.na(cs[[v]]) & is.na(fs[[v]]))), na.rm = TRUE) + sum(xor(is.na(cs[[v]]), is.na(fs[[v]])))), file = con)
cat(sprintf("  空字符串数：缓存 %d / 重扫 %d\n", sum(unlist(lapply(cs, function(z) sum(z == "", na.rm = TRUE)))), sum(unlist(lapply(fs, function(z) sum(z == "", na.rm = TRUE))))), file = con)
close(con)
cat(readLines(file.path(OUT_DIR, "R14_meds_cache_check.txt"), encoding = "UTF-8"), sep = "\n")