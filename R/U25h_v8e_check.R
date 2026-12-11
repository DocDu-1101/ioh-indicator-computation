# ============================================================
# U25h 第 2 项：V8e（稿件 v7，r12）→ output_safe/U25b_v8e_check.txt（99_verify 的 V8e 读这个文件）
#   读入 R/U25g_v8e_check.R 拼出的源代码（U25e + U25f、U25g 的替换；都不改），在 U25g 的预设增改之后再读入 R/U25h_v8e_exp.R（r12 改写的一处提示语）
#   E1–E9 与核对对象同 U25g。运行：Rscript --vanilla R/U25h_v8e_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U25g_v8e_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U25g 替换之后的 src（不运行）
src <- rep1(src, 'source("R/U25g_v8e_exp.R", local = TRUE, encoding = "UTF-8")', 'source("R/U25g_v8e_exp.R", local = TRUE, encoding = "UTF-8"); source("R/U25h_v8e_exp.R", local = TRUE, encoding = "UTF-8")')
src <- rep1(src, 'U25g，稿件 v7：R/U25g_v8e_check.R，包装 R/U25f_v8e_check.R 与 R/U25e_v8e_check.R', 'U25h，稿件 v7（r12）：R/U25h_v8e_check.R，包装 R/U25g_v8e_check.R、R/U25f_v8e_check.R 与 R/U25e_v8e_check.R')
eval(parse(text = src, encoding = "UTF-8"))
