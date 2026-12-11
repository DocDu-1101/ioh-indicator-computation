# ============================================================
# U25c 第 4 项：Word 文档核对。读入 R/U25b_docx_check.R（不改），只替换后原样执行：
#   1. for_review 副本的日期改为 20261024；
#   2. 取段落文字时把换行 <w:br/> 当作一个空格（代码块的各行在 docx 中是同一段落内的换行；原写法把相邻两行直接相连，
#      U25b 时代码注释是中文、与下一行之间本来就会断开，翻成英文后出现「codes」+「dx」→「codesdx」这类误报）；
#   3. 报告第一行注明 U25c 重跑。报告仍写到 output_safe/U25b_docx_check.txt（99_verify 的 V12f 读这个文件；U25b 版已在 git 中）。
#   运行：Rscript --vanilla R/U25c_docx_check.R（只用 base R）
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_docx_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'DT <- "20261023"', 'DT <- "20261024"')
src <- rep1(src, 'ptext <- function(s) { t <- regmatches(s,', 'ptext <- function(s) { s <- gsub("<w:br[^>]*/>", "<w:t> </w:t>", s, perl = TRUE); t <- regmatches(s,')
src <- rep1(src, 'writeLines(enc2utf8(L), file.path(OUT, "U25b_docx_check.txt"), useBytes = TRUE)',
            'writeLines(enc2utf8(c("（U25c 重跑：for_review 副本日期 20261024；段内换行按空格取字；经 R/U25c_docx_check.R）", L)), file.path(OUT, "U25b_docx_check.txt"), useBytes = TRUE)')
eval(parse(text = src, encoding = "UTF-8"))
