# ---------- U62（R23 指令第 7 步）：V8g 按 v14（r23）更新（由 R/U62_check_wrap.R v8g 在 R/U48、U49、U50、U59、U60_consistency_fix.R 之后读入，作用于拼好的代码 y；判断规则不变） ----------
# 按 U60 为止的查找在 v14 上先跑一次（23:23，manuscript/_v14_build/U62_v8g_firstrun_without_fix.md）：1 项只因 r23 改写了句子而找不到（第 1 节：摘要中 CH2 的 P 值）。
#   r23（替换表 A4，CS19-04）在摘要的 P 值之后加了排除 33 名已筛查患者时的 P 值："(P = 0.036; 0.071 excluding 33 previously screened patients)"。
#   查找换成同一个 P 值后接分号的写法；数字的来源（C1_estimates.csv｜CH2｜p）与规则不变（0.071 与 33 由 V8c 的 abs_ch2_r23 核对）。「有疑问」的 3 项与 v13 相同
CH62 <- character()
g62 <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH62 <<- c(CH62, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
# 第 1 节：数字一致（正文的写法）
g62('P("摘要", M, sprintf("(P = %s)", f3(es("CH2", "p"))))', 'P("摘要", M, sprintf("(P = %s; ", f3(es("CH2", "p"))))')            # 摘要：CH2 的 P 值（其后接排除 33 人时的 P 值）
writeLines(c("# U62：V8g 按 v14 更新的查找（R/U62_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH62), file.path("output_safe", "U62_consistency_changes.md"), useBytes = TRUE)
