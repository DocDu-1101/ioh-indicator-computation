# ============================================================
# U25g 第 5 项：Word 文档核对（v7）。读入 R/U25f_docx_check.R（不改；它包装 R/U25e_docx_check.R 与 R/U25b_docx_check.R），只把它的替换改为 v7：
#   文件名 v5 → v7（U25f 为 v6）、Word 报告 U25g_docx_word_*、for_review 副本日期 20261025（同 U25f）；报告标题注明 U25g、稿件 v7
#   报告仍写到 output_safe/U25b_docx_check.txt（V12f）与 output_safe/U25e_docx_check_archive.txt（V12g）
#   运行：Rscript --vanilla R/U25g_docx_check.R（先把三份 docx 复制为 for_review 中带日期的副本）
# ============================================================
y <- readLines("R/U25f_docx_check.R", encoding = "UTF-8", warn = FALSE)
s1 <- function(y, a, b) { i <- grep(a, y, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); y[i] <- sub(a, b, y[i], fixed = TRUE); y }
y <- s1(y, 'x <- gsub(a, sub("5$", "6", a), x, fixed = TRUE)', 'x <- gsub(a, sub("5$", "7", a), x, fixed = TRUE)')
y <- s1(y, 'x <- gsub("U25e_docx_word_", "U25f_docx_word_", x, fixed = TRUE)', 'x <- gsub("U25e_docx_word_", "U25g_docx_word_", x, fixed = TRUE)')
y <- s1(y, "'（U25f，稿件 v6；R15 的方法，经 R/U25f_docx_check.R 与 R/U25e_docx_check.R）'", "'（U25g，稿件 v7；R15 的方法，经 R/U25g_docx_check.R、R/U25f_docx_check.R 与 R/U25e_docx_check.R）'")
y <- s1(y, "'\"在线档案 Word 文档核对（U25f，稿件 v6；R/U25f_docx_check.R）'", "'\"在线档案 Word 文档核对（U25g，稿件 v7；R/U25g_docx_check.R）'")
eval(parse(text = y, encoding = "UTF-8"))
