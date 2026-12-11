# ---------- U49（R19）：V8g 按 r19 更新（由 R/U49_check_wrap.R v8g 在 R/U48_consistency_fix.R 之后读入，作用于拼好的代码 y） ----------
# 1. r19 的 P4 改写了 U29d 的一句（数字与定义不变）：查找的文字换成 r19 的句子
# 2. 第 4 节的措辞规则：R18 补充 03 第 1 条由作者定的写法是「under the rules used」，原查找只认「under the (specified) processing rules」。
#    规则的要求（摘要第一次提到 time without a valid reading 时说明它是规则条件下的量）不变，查找另认作者的写法；这是 Claude 的判断，见 R19_待决定.md（撤回：删去下面第 2 处的两行）
CH49 <- character()
g49 <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH49 <<- c(CH49, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
g49('c("U29d（Results Q2）", "Resampling that kept every patient moved these interval limits")', 'c("U29d（Results Q2）", "resampling that kept every patient moved these limits")')
g49('grepl("^time without a valid reading under the (specified )?processing rules", f)', 'grepl("^time without a valid reading under the ((specified )?processing rules|rules used)", f)')
g49('中第一次出现时带有「under the (specified) processing rules」"', '中第一次出现时带有「under the (specified) processing rules」或作者定的「under the rules used」（R18 补充 03 第 1 条）"')
writeLines(c("# U49：V8g 按 r19 更新的查找（R/U49_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH49), file.path("output_safe", "U49_consistency_changes.md"), useBytes = TRUE)
