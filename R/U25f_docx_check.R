# ============================================================
# U25f 第 6 项：Word 文档核对（v6）。读入 R/U25e_docx_check.R（不改；它本身包装 R/U25b_docx_check.R），只替换：
#   文件名 v5 → v6、Word 报告 U25f_docx_word_*、for_review 副本日期 20261025；在线档案的节 A1–A7 → A1–A11；报告标题注明 U25f、稿件 v6
#   报告仍写到 output_safe/U25b_docx_check.txt（V12f）与 output_safe/U25e_docx_check_archive.txt（V12g）
#   运行：Rscript --vanilla R/U25f_docx_check.R（先把三份 docx 复制为 for_review 中带日期的副本）
# ============================================================
x <- readLines("R/U25e_docx_check.R", encoding = "UTF-8", warn = FALSE)
r1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
x <- r1(x, "src <- rep1(src, 'DT <- \"20261023\"', 'DT <- \"20261024\"')", "src <- rep1(src, 'DT <- \"20261023\"', 'DT <- \"20261025\"')")
for (a in c("manuscript_v5", "supplement_v5", "online_archive_v5")) x <- gsub(a, sub("5$", "6", a), x, fixed = TRUE)
x <- gsub("U25e_docx_word_", "U25f_docx_word_", x, fixed = TRUE)
x <- r1(x, 'all(vapply(paste0("A", 1:7, ". ")', 'all(vapply(paste0("A", 1:11, ". ")'); x <- r1(x, '"在线档案：标题与 A1–A7 各节都在"', '"在线档案：标题与 A1–A11 各节都在"')
x <- r1(x, '（U25e，稿件 v5；R15 的方法，经 R/U25e_docx_check.R）', '（U25f，稿件 v6；R15 的方法，经 R/U25f_docx_check.R 与 R/U25e_docx_check.R）')
x <- r1(x, '"在线档案 Word 文档核对（U25e；R/U25e_docx_check.R）', '"在线档案 Word 文档核对（U25f，稿件 v6；R/U25f_docx_check.R）')
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v5", x)))
eval(parse(text = x, encoding = "UTF-8"))
