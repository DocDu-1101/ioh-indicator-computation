# 阶段 14：运行 B 的用药缓存与重新读取结果的逐格差异「形态」（只输出计数与字节差个数，不输出内容）
source("config.R")
need_pkgs(c("readr", "arrow"))
suppressPackageStartupMessages(library(arrow))
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID")); expo[, adequate := as.logical(adequate) %in% TRUE]
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% cand$LOG_ID]
d <- merge(cand, info[, !"MRN"], by = "LOG_ID"); d <- merge(d, expo[, .(LOG_ID, adequate)], by = "LOG_ID", all.x = TRUE)
d[, `:=`(in_or = parse_dt(IN_OR_DTTM), age = suppressWarnings(as.numeric(BIRTH_DATE)))]
a <- d[adequate %in% TRUE & (age >= 18) %in% TRUE]; setorder(a, MRN, in_or); a <- a[, .SD[1], by = MRN]; mrns <- unique(a$MRN)
keep <- c("MRN", "MEDICATION_NM", "MAR_ACTION_NM", "MED_ACTION_TIME")
cb <- readr::DataFrameCallback$new(function(x, pos) x[x$MRN %in% mrns, keep])
fresh <- as.data.table(readr::read_csv_chunked(find_file("patient_medications"), cb, chunk_size = 500000, progress = FALSE,
                                               col_types = readr::cols(.default = readr::col_character())))
cache <- as.data.table(read_parquet(file.path(LOCAL_DIR, "meds_cohort_times.parquet")))
con <- file(file.path(OUT_DIR, "R14_meds_diff_shape.txt"), "wt", encoding = "UTF-8")
cat(sprintf("行数 缓存 %d / 重读 %d\n", nrow(cache), nrow(fresh)), file = con)
nbyte_diff <- function(x, y) mapply(function(a, b) { ra <- charToRaw(a); rb <- charToRaw(b); if (length(ra) != length(rb)) NA_integer_ else sum(ra != rb) }, x, y, USE.NAMES = FALSE)
nbit_diff <- function(x, y) mapply(function(a, b) { ra <- as.integer(charToRaw(a)); rb <- as.integer(charToRaw(b)); if (length(ra) != length(rb)) NA_integer_ else
  sum(sapply(bitwXor(ra, rb), function(z) sum(as.integer(intToBits(z))))) }, x, y, USE.NAMES = FALSE)
rows_diff <- integer()
for (v in keep) {
  dd <- which(cache[[v]] != fresh[[v]])
  rows_diff <- union(rows_diff, dd)
  cat(sprintf("  %s：按原行序不同的单元格 %d", v, length(dd)), file = con)
  if (length(dd)) cat(sprintf("；长度相同的 %d 个；不同字节数 %s；不同比特数 %s", sum(nchar(cache[[v]][dd], "bytes") == nchar(fresh[[v]][dd], "bytes")),
                              paste(nbyte_diff(cache[[v]][dd], fresh[[v]][dd]), collapse = ","), paste(nbit_diff(cache[[v]][dd], fresh[[v]][dd]), collapse = ",")), file = con)
  cat("\n", file = con)
}
cat(sprintf("不同的行共 %d 行（占 %.5f%%）\n", length(rows_diff), 100 * length(rows_diff) / nrow(fresh)), file = con)
cat("解读：若差异是同长度字符串中 1 个字节内 1 个比特不同，则是典型的内存单比特错误（硬件），不是程序逻辑问题。\n", file = con)
close(con)
cat(readLines(file.path(OUT_DIR, "R14_meds_diff_shape.txt"), encoding = "UTF-8"), sep = "\n")
dd <- which(cache$MEDICATION_NM != fresh$MEDICATION_NM)
con <- file(file.path(OUT_DIR, "R14_meds_diff_shape.txt"), "at", encoding = "UTF-8")
for (i in dd) { a <- cache$MEDICATION_NM[i]; b <- fresh$MEDICATION_NM[i]
  cat(sprintf("  第 %d 行：长度 缓存 %d / 重读 %d；缓存是重读的前缀 %s；重读是缓存的前缀 %s；含引号 %s/%s；含换行 %s/%s；行内其余列相同 %s；该行相邻行号的药名相同 %s\n",
              i, nchar(a), nchar(b), startsWith(b, a), startsWith(a, b), grepl('"', a), grepl('"', b), grepl("[\r\n]", a), grepl("[\r\n]", b),
              all(cache[i, -"MEDICATION_NM"] == fresh[i, -"MEDICATION_NM"]), fresh$MEDICATION_NM[i] == fresh$MEDICATION_NM[pmax(i - 1, 1)]), file = con) }
cat(sprintf("缓存中这两个药名在全表出现的次数：%s；重读中对应药名出现次数：%s\n",
            paste(sapply(dd, function(i) sum(cache$MEDICATION_NM == cache$MEDICATION_NM[i])), collapse = ","),
            paste(sapply(dd, function(i) sum(fresh$MEDICATION_NM == fresh$MEDICATION_NM[i])), collapse = ",")), file = con)
close(con)
cat(readLines(file.path(OUT_DIR, "R14_meds_diff_shape.txt"), encoding = "UTF-8"), sep = "\n")