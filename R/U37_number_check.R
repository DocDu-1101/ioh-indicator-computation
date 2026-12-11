# ============================================================
# U37 第 4 项：V8c（正文 v8 不变；补充材料改为 supplement_v8b.md）。读入 R/U36_number_check.R 拼出的源代码（都不改），只把补充材料换成 v8b
#   （V8c 核对的补充材料部分——S3–S5 的引言段与 Box S1——都留在核心中）。报告仍写到 output_safe/U25b_number_check.*。运行：Rscript R/U37_number_check.R
# ============================================================
u <- readLines("R/U36_number_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U36 替换与清单之后的 src（不运行）
stopifnot(sum(grepl("supplement_v8.md", src, fixed = TRUE)) >= 1); src <- gsub("supplement_v8.md", "supplement_v8b.md", src, fixed = TRUE)
eval(parse(text = src, encoding = "UTF-8"))
