# ============================================================
# U38a 第 1.3 节：V8c（正文 v8c，r14）。读入 R/U36_number_check.R 拼出的源代码（都不改），核对对象换成 manuscript_v8c.md、tables_v8c/Table1.csv 与 supplement_v8c.md，
#   再把 R/U38_number_check_list.R 插入到 U36 清单之后、「运行核对」之前（r14 改写的相容性比值一句按 r14 重写）
#   报告仍写到 output_safe/U25b_number_check.*（99_verify 的 V8c 读这些文件）。运行：Rscript R/U38_number_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
u <- readLines("R/U36_number_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U36 替换与清单之后的 src（不运行）
for (a in c("manuscript_v8.md", "\"tables_v8\"", "supplement_v8.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8", "v8c", a), src, fixed = TRUE) }
src <- rep1(src, "# ---------- 运行核对 ----------", paste(readLines("R/U38_number_check_list.R", encoding = "UTF-8", warn = FALSE), collapse = "\n"))
eval(parse(text = src, encoding = "UTF-8"))
