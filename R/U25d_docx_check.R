# ============================================================
# U25d：Word 文档核对。读入 R/U25b_docx_check.R（不改），替换同 R/U25c_docx_check.R（段内换行 <w:br/> 按空格取字），
#   只把 for_review 副本的日期改为 20261024b，报告第一行注明 U25d 重跑。报告仍写到 output_safe/U25b_docx_check.txt（99_verify 的 V12f 读这个文件）
#   运行：Rscript --vanilla R/U25d_docx_check.R（只用 base R）
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_docx_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'DT <- "20261023"', 'DT <- "20261024b"')
src <- rep1(src, 'ptext <- function(s) { t <- regmatches(s,', 'ptext <- function(s) { s <- gsub("<w:br[^>]*/>", "<w:t> </w:t>", s, perl = TRUE); t <- regmatches(s,')
src <- rep1(src, 'writeLines(enc2utf8(L), file.path(OUT, "U25b_docx_check.txt"), useBytes = TRUE)',
            'writeLines(enc2utf8(c("（U25d 重跑：for_review 副本日期 20261024b；段内换行按空格取字；经 R/U25d_docx_check.R）", L)), file.path(OUT, "U25b_docx_check.txt"), useBytes = TRUE)')
eval(parse(text = src, encoding = "UTF-8"))
