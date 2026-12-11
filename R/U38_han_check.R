# ============================================================
# U38a 第 1.3 节：汉字核对（v8c）。读入 R/U37_han_check.R 拼出的源代码（都不改），只把正文、补充材料、在线档案与 Table 1 换成 v8c
#   （U38_additions.md 开头有中文说明注释，不进入稿件；它生成的 supplement_v8c.md 在核对范围内）。报告仍写到 output_safe/U25e_han_check.txt。运行：Rscript --vanilla R/U38_han_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
g <- readLines("R/U37_han_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", g[length(g)])); eval(parse(text = g[-length(g)], encoding = "UTF-8"))
for (a in c("supplement_v8b.md", "online_archive_v8b.md", "manuscript_v8.md", "tables_v8/Table1.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8b?([./])", "v8c\\1", a), src, fixed = TRUE) }
stopifnot(sum(readLines("manuscript/manuscript_v8c.md", encoding = "UTF-8", warn = FALSE) == KPNOTE) == 1)
src <- rep1(src, 'sprintf("U37 汉字核对（%s；R/U37_han_check.R，包装', 'sprintf("U38 汉字核对（%s；R/U38_han_check.R，包装 R/U37_han_check.R、')
eval(parse(text = src, encoding = "UTF-8"))
