# ============================================================
# U36 第 4 项：Word 文档核对（v8）。读入 R/U25g_docx_check.R（不改；它包装 R/U25f、R/U25e 与 R/U25b 的核对脚本），把它的替换改为 v8：
#   文件名 v7 → v8、Word 报告 U36_docx_word_*、for_review 副本日期 20261026；报告标题注明 U36、稿件 v8
#   再在 R/U25b_docx_check.R 的源代码上加 U36 的改动（运行前插入）：
#   1. 正文不加行号（A&A 作者须知 v8.1 第 7 节）：m.format 要求 document.xml 中没有 lnNumType，m.word 要求 Word 中测得「line numbering=0」
#   2. 补充材料的图 16 张（加 S11.1a、S11.6a、S12.1a）；正文的图文件在 manuscript/figures_v8
#   3. 新增 m.tpages：正文每张表另起一页、单表不超过两页（Word 报告中从表的标题到下一个标题的页数）
#   补充材料与在线档案的格式（1.5 倍行距、行号）照旧。报告仍写到 output_safe/U25b_docx_check.txt（V12f）与 output_safe/U25e_docx_check_archive.txt（V12g）
#   运行：Rscript --vanilla R/U36_docx_check.R（先把三份 docx 复制为 for_review 中带日期的副本）
# ============================================================
g <- readLines("R/U25g_docx_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = y", g[length(g)])); eval(parse(text = g[-length(g)], encoding = "UTF-8"))   # 得到 U25g 替换之后的 y（U25f 的代码，不运行）
s1 <- function(y, a, b) { i <- grep(a, y, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); y[i] <- sub(a, b, y[i], fixed = TRUE); y }
y <- s1(y, 'x <- gsub(a, sub("5$", "7", a), x, fixed = TRUE)', 'x <- gsub(a, sub("5$", "8", a), x, fixed = TRUE)')
y <- s1(y, 'x <- gsub("U25e_docx_word_", "U25g_docx_word_", x, fixed = TRUE)', 'x <- gsub("U25e_docx_word_", "U36_docx_word_", x, fixed = TRUE)')
y <- s1(y, "'DT <- \\\"20261025\\\"')", "'DT <- \\\"20261026\\\"')")
y <- s1(y, "'（U25g，稿件 v7；R15 的方法，经 R/U25g_docx_check.R、R/U25f_docx_check.R 与 R/U25e_docx_check.R）'", "'（U36，稿件 v8；R15 的方法，经 R/U36_docx_check.R、R/U25g_docx_check.R、R/U25f_docx_check.R 与 R/U25e_docx_check.R）'")
y <- s1(y, "'\"在线档案 Word 文档核对（U25g，稿件 v7；R/U25g_docx_check.R）'", "'\"在线档案 Word 文档核对（U36，稿件 v8；R/U36_docx_check.R）'")
U36X <- c(
  'src <- gsub("figures_v5", "figures_v8", src, fixed = TRUE)',
  'src <- rep1(src, "正文：Times New Roman 12 pt、双倍行距（line 480）、连续行号、页码、标题黑色（styles.xml、document.xml、页脚）", "正文：Times New Roman 12 pt、双倍行距（line 480）、无行号（A&A 作者须知 v8.1 第 7 节）、页码、标题黑色（styles.xml、document.xml、页脚）")',
  "src <- rep1(src, '   all(so) && grepl(\"<w:lnNumType\", x, fixed = TRUE) && foot_page(DOC[[nm]]), paste(', '   all(so) && !grepl(\"<w:lnNumType\", x, fixed = TRUE) && foot_page(DOC[[nm]]), paste(')",
  'src <- rep1(src, "正文：Word 中测得双倍行距（24 pt）、行号开启、", "正文：Word 中测得双倍行距（24 pt）、无行号、")',
  "src <- rep1(src, 'any(grepl(\"line numbering=-1; body font=Times New Roman 12pt; line spacing=24pt (rule 2); tables=2; inline shapes=0; page numbers=1\"', 'any(grepl(\"line numbering=0; body font=Times New Roman 12pt; line spacing=24pt (rule 2); tables=2; inline shapes=0; page numbers=1\"')",
  "src <- rep1(src, 'ok(\"s.nimg\", \"补充材料：图片 13 张（S3.7a–i、S4.6a–c、S10.5a）\", sum(P$img) == 13 && length(caps) == 13,', 'ok(\"s.nimg\", \"补充材料：图片 16 张（S3.7a–i、S4.6a–c、S10.5a、S11.1a、S11.6a、S12.1a）\", sum(P$img) == 16 && length(caps) == 16,')",
  'src <- rep1(src, "图注与 md 逐字一致（Figure S3.7a–i、S4.6a–c、S10.5a）", "图注与 md 逐字一致（Figure S3.7a–i、S4.6a–c、S10.5a、S11.1a、S11.6a、S12.1a）")',
  "src <- rep1(src, '# 副本与汇总', paste(c('# U36：正文每张表另起一页、不超过两页（Word 报告）', 'wrm <- word_rep(\"manuscript_v8\"); tpl <- grep(\"^table pages: \", wrm, value = TRUE)', 'ok(\"m.tpages\", \"正文：每张表另起一页，单表不超过两页（A&A；Word 中从表的标题到下一个标题的页数）\", length(tpl) == 1 && grepl(\"at most two pages each=True\", tpl, fixed = TRUE), if (length(tpl)) tpl else \"缺少 Word 报告\")', '# 副本与汇总'), collapse = '\\n'))")
y <- s1(y, 'eval(parse(text = x, encoding = "UTF-8"))', 'k36 <- grep("^eval[(]parse[(]text = src", x); stopifnot(length(k36) == 1); x <- append(x, U36X, after = k36 - 1); eval(parse(text = x, encoding = "UTF-8"))')
eval(parse(text = y, encoding = "UTF-8"))
