# ---------- U69（R26 指令第 7 步）：V8g 按 v17（r26b）更新（由 R/U69_check_wrap.R v8g 在 R/U48、U49、U50、U59、U60、U62、U64、U66_consistency_fix.R 之后读入，作用于拼好的代码 y；判断规则不变） ----------
# 按 U66 为止的查找在 v17 上先跑一次（22:58，manuscript/_v17_build/U69_v8g_firstrun_without_fix.md）：7 项不通过。其中 6 项只因 r26b 改写了句子（方法、讨论整节 MD、DD，结果 G3）或补充 01 第 7 节改写了 Box S1 而找不到，
#   查找换成 v17 中同一结果的句子；数字的来源与算法、「事后分析应标 post hoc」「登记分析不应标 post hoc」的规则都不变。第 7 项照 R26 指令第 6 步改查代码包 r7（同 U66 对 r6 的写法）
CH69 <- character()
g69 <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH69 <<- c(CH69, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
# 第 1 节：U35 两库之差。Box S1 按补充 01 第 7 节改为两位小数（3.07 to 8.75，与 S11.6 的表一致），按两位小数核对；r26b 的讨论（DD）删去了「and the databases by 3.1–8.7 points」一句，正文不再写这一范围，去掉这一处（其余三处照旧）
g69('chk_str("1", "U35：两库之差的范围（正文一位小数，S11.6 与在线档案两位小数）"', 'chk_str("1", "U35：两库之差的范围（Box S1、S11.6 与在线档案两位小数；r26b 的正文不再写这一范围）"')
g69('P("Box S1", BOX, sprintf("ranged from %s to %s points with the implementation alone", f1(100 * bt[1]), f1(100 * bt[2]))), P("正文 Discussion", M, sprintf("and the databases by %s–%s points across implementations", f1(100 * bt[1]), f1(100 * bt[2]))),',
    'P("Box S1", BOX, sprintf("ranged from %s to %s points with the implementation alone", f2(100 * bt[1]), f2(100 * bt[2]))),')
# 第 2 节：事后分析应标 post hoc
g69('"In the case pools (post hoc), implementations differed from the specification by up to"', '"in the case pools (post hoc) implementations differed from the specification by up to"')     # 讨论 DD：U35（句中有 post hoc）
g69('"cut the indeterminate proportion of the case pools"', '"a 15-minute carry-forward limit removed most indeterminate classifications"')                            # 讨论 DD：U35 第 6 种（句中有 post hoc）
g69('"Keeping one reading every 5 minutes changed the flagged proportion far less"', '"keeping one reading every 5 minutes changed the flagged proportion far less"')     # 讨论 DD：U30（句首改为 Sparser sampling alone …:）
# 第 2 节：登记分析不应标 post hoc
g69('"CH1 was confirmed"', '"CH1 was confirmed: each additional 10 minutes"')                                                                                         # 结果 Q3：方法 MD 新加了「If CH1 was confirmed, …」，查找只取结果 Q3 的一句
g69('"Their standardized risk was"', '"The standardized risk of O1 for the group that lost the flag"')                                                                # 结果 Q2：模块 L 次要对比（G3 改写句首）
# 第 7 节（R26 指令第 6 步）：公开代码包 r7（R/U69_release_draft.R，tag u69-release-r7，C:/mover/release/public_release_r7，只在本机）；判断规则（补充材料中写成「public code repository: <path>」的每个文件都在草稿中，
#   且草稿有 README_draft.md）不变，只把草稿目录由 r6 换成 r7
g69('DR <- "C:/mover/release/public_release_r6"', 'DR <- "C:/mover/release/public_release_r7"')
writeLines(c("# U69：V8g 按 v17 更新的查找（R/U69_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH69), file.path("output_safe", "U69_consistency_changes.md"), useBytes = TRUE)
