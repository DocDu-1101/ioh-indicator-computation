# ---------- U59（R21 第 4 节）：V8g 按 r21 更新（由 R/U59_check_wrap.R v8g 在 R/U48、U49、U50_consistency_fix.R 之后读入，作用于拼好的代码 y；判断规则不变） ----------
# 只为 r21 改写的句子换查找：按 U50 的查找在 r21 上先跑一次（12:06），只有第 2 节「事后分析应标 post hoc：U30（Discussion）」一项因句子改写而找不到（替换表 D2：句首改为大写的 Keeping）；
# 查找换成 r21 的句子，该句仍须标 post hoc（规则不变）。摘要与引言中「time without a valid reading」带限定的要求（第 4 节）不变，r21 的摘要与引言中这两句没有改
CH59 <- character()
g59 <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH59 <<- c(CH59, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
# 第 2 节：post hoc 标签（D2）
g59('"keeping one reading every 5 minutes changed the flagged proportion far less"', '"Keeping one reading every 5 minutes changed the flagged proportion far less"')
writeLines(c("# U59：V8g 按 r21 更新的查找（R/U59_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH59), file.path("output_safe", "U59_consistency_changes.md"), useBytes = TRUE)
