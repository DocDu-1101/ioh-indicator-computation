# ---------- U60（R22b 指令第 3 步）：V8g 按 v13（r22b）更新（由 R/U60_check_wrap.R v8g 在 R/U48、U49、U50、U59_consistency_fix.R 之后读入，作用于拼好的代码 y；判断规则不变） ----------
# 按 U59 为止的查找在 v13 上先跑一次（17:47，manuscript/_v13_build/U60_v8g_firstrun_without_fix.md）：11 项只因 r22 / r22b 改写了句子而找不到。查找换成 v13 中同一结果的句子；
# 数字的来源与算法、「事后分析应标 post hoc」「登记分析不应标 post hoc」的规则都不变。摘要与引言中「time without a valid reading」带限定的要求（第 4 节）不变，两句在 v13 中没有改
CH60 <- character()
g60 <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH60 <<- c(CH60, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
# 第 1 节：数字一致（正文的写法）
g60('"ranged from %s to %s points by implementation"', '"the two databases differed by %s–%s points across implementations"')          # 讨论第 2 段：U35 两库之差
g60('"left %s%% of arterial-line cases indeterminate, against %s%%"', '"left %s%% indeterminate, against %s%%"')                         # 结果 Q1：44.2 / 1.1（句首已写 confirmation-cohort arterial-line cases）
g60('"agreed closely (kappa %s–%s in all three cohorts"', '"agreed closely (kappa %s–%s across the three cohorts"')                       # 结果 Q1：规格与引擎的 kappa
g60('"against %s and %s in MOVER arterial-line cases"', '"(%s and %s in MOVER)"')                                                        # 结果 Q1：动脉线病例中规格与引擎的 kappa（句首已写 In arterial-line cases）
# 第 2 节：事后分析应标 post hoc
g60('"Post hoc, we repeated the six main implementations"', '"Post hoc, in broader case pools"')                                          # 方法 Q1：U35
g60('"post hoc we applied those of the 2020 public version"', '"post hoc, we applied the 2020 public version\'s definitions"')            # 方法 Q1：U33
g60('"82%–89% of the hypotensive minutes lost on aggregation"', '"82%–89% of hypotensive minutes lost on aggregation"')                   # 结果 Q1：U30
g60('"In the case pools (post hoc), the implementations differed from the specification approximation"', '"In the case pools (post hoc), implementations differed from the specification approximation"')   # 讨论：U35
g60('"cut the indeterminate share of the case pools"', '"cut the indeterminate proportion of the case pools"')                            # 讨论：U35
# 第 2 节：登记分析不应标 post hoc
g60('"The specification and the engine agreed closely (kappa"', '"The specification approximation and the engine agreed closely (kappa"')   # 结果 Q1：模块 M 第 1 项
g60('"In arterial-line cases, five-minute median aggregation agreed less with full resolution"', '"In arterial-line cases, aggregation changed the flagged proportion most in the factorial analysis"')   # 结果 Q1：模块 M 第 2 项（含 agreed less with full resolution 的同一句）
g60('"the 65 arterial-line patients flagged at full resolution"', '"the 65 confirmation-cohort arterial-line patients flagged at full resolution"')   # 结果 Q2：模块 L 次要对比
writeLines(c("# U60：V8g 按 v13 更新的查找（R/U60_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH60), file.path("output_safe", "U60_consistency_changes.md"), useBytes = TRUE)
