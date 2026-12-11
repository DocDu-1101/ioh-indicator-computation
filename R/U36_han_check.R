# ============================================================
# U36 第 4 项：汉字核对（v8）。读入 R/U25g_han_check.R 拼出的源代码（R/U25e_han_check.R + U25f、U25g 的替换；都不改），只把核对对象改为 v8：
#   正文、补充材料、在线档案、Table 1（tables_v8）、清单（STROBE v8 的 md、S1 v8），并加入 v8 的新部分文件（S7 中 Table 1 的原脚注）
#   正文中汉字只允许出现在作者占位「[待…]」与 Key Points 的中文说明行中（照 r13 保留）
#   报告仍写到 output_safe/U25e_han_check.txt（99_verify 的 V8f 读这个文件）。运行：Rscript --vanilla R/U36_han_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
g <- readLines("R/U25g_han_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", g[length(g)])); eval(parse(text = g[-length(g)], encoding = "UTF-8"))   # 得到 U25g 替换之后的 src（不运行）
stopifnot(sum(readLines("manuscript/manuscript_v8.md", encoding = "UTF-8", warn = FALSE) == KPNOTE) == 1)
for (a in c("manuscript_v7.md", "supplement_v7.md", "online_archive_v7.md", "tables_v7/Table1.md", "STROBE_cohort_v7_completed.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("_v7", "_v8", a), src, fixed = TRUE) }
src <- gsub("U25g_S1_checklist.md", "U36_S1_checklist.md", src, fixed = TRUE)
src <- rep1(src, '"manuscript/_supp_parts/U36_S1_checklist.md",', '"manuscript/_supp_parts/U36_S1_checklist.md", "manuscript/_supp_parts/U36_S7_table1_footnote.md",')
src <- rep1(src, 'sprintf("U25g 汉字核对（%s；R/U25g_han_check.R，包装 R/U25f_han_check.R 与 R/U25e_han_check.R）"', 'sprintf("U36 汉字核对（%s；R/U36_han_check.R，包装 R/U25g_han_check.R、R/U25f_han_check.R 与 R/U25e_han_check.R）"')
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7[.]md|tables_v7", src[!grepl("^#", src)])))
eval(parse(text = src, encoding = "UTF-8"))
