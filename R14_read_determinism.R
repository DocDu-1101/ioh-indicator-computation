# 阶段 14：同一个 CSV 读两次，结果是否完全相同？（检测读取过程中的静默错误）
# 只输出计数（不同的行数、所在列、字符长度差），不输出任何记录内容
source("config.R")
need_pkgs(c("readr", "digest"))
mr <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = "LOG_ID", colClasses = "character")
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
mrns <- unique(cand[LOG_ID %in% mr$LOG_ID]$MRN)
keep <- c("MRN", "MEDICATION_NM", "MAR_ACTION_NM", "MED_ACTION_TIME")
rd <- function() { cb <- readr::DataFrameCallback$new(function(x, pos) x[x$MRN %in% mrns, keep])
  as.data.table(readr::read_csv_chunked(find_file("patient_medications"), cb, chunk_size = 500000, progress = FALSE,
                                        col_types = readr::cols(.default = readr::col_character()))) }
r1 <- rd(); r2 <- rd()
con <- file(file.path(OUT_DIR, "R14_read_determinism.txt"), "wt", encoding = "UTF-8")
cat(sprintf("读取 1：%d 行；读取 2：%d 行\n", nrow(r1), nrow(r2)), file = con)
if (nrow(r1) == nrow(r2)) {
  for (v in keep) { d <- which(r1[[v]] != r2[[v]] | xor(is.na(r1[[v]]), is.na(r2[[v]])))
    cat(sprintf("  %s：按原行序不同的单元格 %d%s\n", v, length(d),
                if (length(d)) sprintf("；字符数差（读取2−读取1）：%s；字节数差：%s", paste(head(nchar(r2[[v]][d]) - nchar(r1[[v]][d]), 10), collapse = ","),
                                       paste(head(nchar(r2[[v]][d], type = "bytes") - nchar(r1[[v]][d], type = "bytes"), 10), collapse = ",")) else ""), file = con) }
}
same <- isTRUE(all.equal(r1, r2, check.attributes = FALSE))
cat("结论：", if (same) "两次读取完全相同（读取是确定的）" else "两次读取不同：同一文件读两次得到不同内容，提示读取过程中存在静默错误（本机运行不稳定）", "\n", file = con)
close(con)
cat(readLines(file.path(OUT_DIR, "R14_read_determinism.txt"), encoding = "UTF-8"), sep = "\n")
