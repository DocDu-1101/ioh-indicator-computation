# ---------- U50（R20，J4 第 4 条）：V8g 按 r20 更新（由 R/U50_check_wrap.R v8g 在 R/U48_consistency_fix.R、R/U49_consistency_fix.R 之后读入，作用于拼好的代码 y；判断规则不变） ----------
# 1. r20 改写的句子：数字与定义不变的，查找的文字换成 r20 的句子
# 2. r20 删去的「2020 public artifact rule」一句（2.1–3.1）：删去其查找（J4 第 4 条）
CH50 <- character()
g50 <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH50 <<- c(CH50, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
# 第 1 节：kappa（正文）
g50('P("正文", M, sprintf("agreed closely in all three cohorts (kappa %s–%s", f3(min(k1)), f3(max(k1))))', 'P("正文", M, sprintf("agreed closely (kappa %s–%s in all three cohorts", f3(min(k1)), f3(max(k1))))')
# 第 2 节：post hoc 标签
g50('c("U33（Results Q1）", "the 2020 public artifact rule lowered the specification\'s flagged proportion"), ', '')
g50('"post hoc applied those of the 2020 public version"', '"post hoc we applied those of the 2020 public version"')
g50('"The pattern differed in the post hoc cohorts"', '"In the post hoc cohorts, concordantly flagged and unflagged patients had similar risks"')
g50('"In the case pools (post hoc), implementations differed from the specification approximation"', '"In the case pools (post hoc), the implementations differed from the specification approximation"')
g50('"cut the case pools\' indeterminate share"', '"cut the indeterminate share of the case pools"')
g50('"retaining one reading every 5 minutes changed the flagged proportion much less"', '"keeping one reading every 5 minutes changed the flagged proportion far less"')
g50('"The specification and the engine agreed closely in all three cohorts"', '"The specification and the engine agreed closely (kappa"')
g50('"In arterial-line cases, five-minute median aggregation, which the specification does not address"', '"In arterial-line cases, five-minute median aggregation agreed less with full resolution"')
g50('"The 65 arterial-line patients flagged at full resolution"', '"the 65 arterial-line patients flagged at full resolution"')
writeLines(c("# U50：V8g 按 r20 更新的查找（R/U50_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH50), file.path("output_safe", "U50_consistency_changes.md"), useBytes = TRUE)
