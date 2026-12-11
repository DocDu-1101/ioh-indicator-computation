# ============================================================
# U37 第 4 项：V8e（正文 v8 不变；核对对象改为核心补充材料 supplement_v8b.md 与在线档案 online_archive_v8b.md）→ output_safe/U25b_v8e_check.txt
#   读入 R/U36_v8e_check.R 拼出的源代码（都不改），只换文件名，并在 U36 的预设增改之后读入 R/U37_v8e_exp.R：
#   正文对 S1–S12 的每一处引用，都要在核心补充材料中找到对应内容；关键语句原在被移走小节中的，改为核对核心中的摘要（指令第 4 节）
#   运行：Rscript --vanilla R/U37_v8e_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U36_v8e_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U36 替换之后的 src（不运行）
for (a in c("supplement_v8.md", "online_archive_v8.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("_v8", "_v8b", a), src, fixed = TRUE) }
src <- rep1(src, 'source("R/U36_v8e_exp.R", local = TRUE, encoding = "UTF-8")', 'source("R/U36_v8e_exp.R", local = TRUE, encoding = "UTF-8"); source("R/U37_v8e_exp.R", local = TRUE, encoding = "UTF-8")')
src <- rep1(src, 'U36，稿件 v8（r13）：R/U36_v8e_check.R，包装 R/U25h_v8e_check.R', 'U37，稿件 v8b（正文同 v8；核心补充材料 v8b）：R/U37_v8e_check.R，包装 R/U36_v8e_check.R、R/U25h_v8e_check.R')
eval(parse(text = src, encoding = "UTF-8"))
