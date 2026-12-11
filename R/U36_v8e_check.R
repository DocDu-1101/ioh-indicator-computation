# ============================================================
# U36 第 4 项：V8e（稿件 v8，r13）→ output_safe/U25b_v8e_check.txt（99_verify 的 V8e 读这个文件）
#   读入 R/U25h_v8e_check.R 拼出的源代码（U25e + U25f、U25g、U25h 的替换；都不改），核对对象改为 manuscript_v8.md、supplement_v8.md、online_archive_v8.md
#   与 checklist_locations_v8.csv，在 U25h 的预设增改之后再读入 R/U36_v8e_exp.R（r13 改写的提示语与新的图表引用）
#   E1–E9 同 U25g。运行：Rscript --vanilla R/U36_v8e_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U25h_v8e_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U25h 替换之后的 src（不运行）
for (a in c("manuscript_v7.md", "supplement_v7.md", "online_archive_v7.md", "checklist_locations_v7.csv")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("_v7", "_v8", a), src, fixed = TRUE) }
src <- rep1(src, 'source("R/U25h_v8e_exp.R", local = TRUE, encoding = "UTF-8")', 'source("R/U25h_v8e_exp.R", local = TRUE, encoding = "UTF-8"); source("R/U36_v8e_exp.R", local = TRUE, encoding = "UTF-8")')
src <- rep1(src, '在 v7 正文或补充材料中都确实存在', '在 v8 正文或补充材料中都确实存在')
src <- rep1(src, 'U25h，稿件 v7（r12）：R/U25h_v8e_check.R，包装 R/U25g_v8e_check.R、R/U25f_v8e_check.R 与 R/U25e_v8e_check.R', 'U36，稿件 v8（r13）：R/U36_v8e_check.R，包装 R/U25h_v8e_check.R、R/U25g_v8e_check.R、R/U25f_v8e_check.R 与 R/U25e_v8e_check.R')
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7[.]md|locations_v7", src)))
eval(parse(text = src, encoding = "UTF-8"))
