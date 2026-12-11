# ============================================================
# U46（R18 指令第 6 节第 2 项）：汉字核对（v9）。读入 R/U38_han_check.R（不改）拼出的源代码，只把核对对象 v8c 换成 v9（正文、补充材料、在线档案；Table 1 仍为 tables_v8c）
#   报告照 v8c 写到 output_safe/U25e_han_check.txt；v8c 的报告先另存为 output_safe/U25e_han_check_v8c.txt（只在还没有另存时）。运行：Rscript --vanilla R/U46_han_check.R
# ============================================================
if (!file.exists("output_safe/U25e_han_check_v8c.txt")) stopifnot(file.copy("output_safe/U25e_han_check.txt", "output_safe/U25e_han_check_v8c.txt"))
h <- readLines("R/U38_han_check.R", encoding = "UTF-8", warn = FALSE); k <- grep("^eval\\(parse\\(text = src", h); stopifnot(length(k) == 1, k == length(h))
r1h <- function(a, b) { i <- grep(a, h, fixed = TRUE); stopifnot(length(i) == 1); h[i] <<- sub(a, b, h[i], fixed = TRUE) }
r1h('src <- gsub(a, sub("v8b?([./])", "v8c\\\\1", a), src, fixed = TRUE) }', 'src <- gsub(a, sub("v8b?([./])", "v8c\\\\1", a), src, fixed = TRUE) }; for (a in c("supplement_v8c.md", "online_archive_v8c.md", "manuscript_v8c.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8c", "v9", a), src, fixed = TRUE) }')
r1h('readLines("manuscript/manuscript_v8c.md"', 'readLines("manuscript/manuscript_v9.md"')
r1h("sprintf(\"U38 汉字核对（%s；R/U38_han_check.R，包装 R/U37_han_check.R、", "sprintf(\"U46 汉字核对（%s；R/U46_han_check.R，包装 R/U38_han_check.R、 R/U37_han_check.R、")
eval(parse(text = h, encoding = "UTF-8"))
