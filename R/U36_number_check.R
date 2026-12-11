# ============================================================
# U36 第 4 项：V8c（正文 v8，r13）。读入 R/U25h_number_check.R 拼出的源代码（U25b 原脚本 + U25d–U25h 的替换与清单；都不改），
#   核对对象改为 manuscript_v8.md、tables_v8/Table1.csv 与 supplement_v8.md，再把 R/U36_number_check_list.R 插入到 U25h 清单之后、「运行核对」之前
#   （r13 改写的预设按 r13 重写，数值与来源不变；新增 24.8% 与 51.8% → 45.3%）
#   报告仍写到 output_safe/U25b_number_check.*（99_verify 的 V8c 读这些文件）。运行：Rscript R/U36_number_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
u <- readLines("R/U25h_number_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U25h 替换与清单之后的 src（不运行）
for (a in c("manuscript_v7.md", "\"tables_v7\"", "supplement_v7.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("7", "8", a), src, fixed = TRUE) }
stopifnot(!any(grepl("manuscript_v7[.]md|\"tables_v7\"|supplement_v7[.]md", src)))
src <- rep1(src, "# ---------- 运行核对 ----------", paste(readLines("R/U36_number_check_list.R", encoding = "UTF-8", warn = FALSE), collapse = "\n"))
eval(parse(text = src, encoding = "UTF-8"))
