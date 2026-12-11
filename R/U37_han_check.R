# ============================================================
# U37 第 4 项：汉字核对（v8b）。读入 R/U36_han_check.R 拼出的源代码（都不改），只把补充材料与在线档案换成 v8b，并加入导读的部分文件
#   （摘要的部分文件 U37_summaries.md 开头有中文说明注释，不进入稿件；它生成的 supplement_v8b.md 本身在核对范围内）
#   报告仍写到 output_safe/U25e_han_check.txt（99_verify 的 V8f 读这个文件）。运行：Rscript --vanilla R/U37_han_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
g <- readLines("R/U36_han_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", g[length(g)])); eval(parse(text = g[-length(g)], encoding = "UTF-8"))   # 得到 U36 替换之后的 src（不运行）
for (a in c("supplement_v8.md", "online_archive_v8.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("_v8", "_v8b", a), src, fixed = TRUE) }
src <- rep1(src, '"manuscript/_supp_parts/U36_S7_table1_footnote.md",', '"manuscript/_supp_parts/U36_S7_table1_footnote.md", "manuscript/_supp_parts/U37_guide.md",')
src <- rep1(src, 'sprintf("U36 汉字核对（%s；R/U36_han_check.R，包装', 'sprintf("U37 汉字核对（%s；R/U37_han_check.R，包装 R/U36_han_check.R、')
eval(parse(text = src, encoding = "UTF-8"))
