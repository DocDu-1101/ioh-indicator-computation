# ============================================================
# U38a 第 1.3 节：V8e（稿件 v8c）→ output_safe/U25b_v8e_check.txt。读入 R/U37_v8e_check.R 拼出的源代码（都不改），核对对象换成 manuscript_v8c.md、
#   supplement_v8c.md、online_archive_v8c.md，并在 U37 的预设增改之后读入 R/U38_v8e_exp.R（r14 改写的 BP-02 一句、S11.5 的新节标题、Table 1 脚注新加的 S7 引用）
#   运行：Rscript --vanilla R/U38_v8e_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U37_v8e_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))
for (a in c("supplement_v8b.md", "online_archive_v8b.md", "manuscript_v8.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("_v8b?[.]md$", "_v8c.md", a), src, fixed = TRUE) }
src <- rep1(src, 'source("R/U37_v8e_exp.R", local = TRUE, encoding = "UTF-8")', 'source("R/U37_v8e_exp.R", local = TRUE, encoding = "UTF-8"); source("R/U38_v8e_exp.R", local = TRUE, encoding = "UTF-8")')
src <- rep1(src, 'U37，稿件 v8b（正文同 v8；核心补充材料 v8b）：R/U37_v8e_check.R，', 'U38，稿件 v8c（r14）：R/U38_v8e_check.R，包装 R/U37_v8e_check.R、')
eval(parse(text = src, encoding = "UTF-8"))
