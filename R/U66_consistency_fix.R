# ---------- U66（R25 指令第 6 步）：V8g 按 v16（r25b）更新（由 R/U66_check_wrap.R v8g 在 R/U48、U49、U50、U59、U60、U62_consistency_fix.R 之后读入，作用于拼好的代码 y；判断规则不变） ----------
# 按 U62 为止的查找在 v16 上先跑一次（16:44，manuscript/_v16_build/U66_v8g_firstrun_without_fix.md）：7 项不通过。其中 6 项只因 r25b 改写了句子而找不到（讨论 D2c、结果 Q2 两段），查找换成 v16 中同一结果的句子；
#   数字的来源与算法、「事后分析应标 post hoc」「登记分析不应标 post hoc」的规则都不变。
#   第 7 项（补充材料中「public code repository: <path>」的文件都在公开代码包草稿中）不是查找的问题：S11.9（U65 精确数版第 3 行）写了 "public code repository: protocol/U65_plan.md"，
#   而公开代码包草稿中没有这个文件；第 1 次运行时写进了 R25_待决定.md。监督在 R25 补充 04 第 1 节答复：照 U45 的做法补出代码包草稿 r6，用 r6 重跑，文字与检查都不改（见文末第 7 节）
CH66 <- character()
g66 <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH66 <<- c(CH66, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
# 第 1 节：数字一致（正文的写法）
g66('"the two databases differed by %s–%s points across implementations"', '"and the databases by %s–%s points across implementations"')                     # 讨论 D2c：U35 两库之差
# 第 2 节：事后分析应标 post hoc
g66('"resampling that kept every patient moved these limits"', '"resampling that kept every patient moved limits"')                                             # 结果 Q2：U29d（句中有 post hoc）
g66('"In the post hoc cohorts, concordantly flagged and unflagged patients had similar risks"', '"These descriptive analyses were post hoc outside the confirmation cohort"')   # 结果 Q2：模块 L 事后队列（r25b 在 Q2 首句统一标注）
g66('"In the case pools (post hoc), implementations differed from the specification approximation"', '"In the case pools (post hoc), implementations differed from the specification by up to"')   # 讨论 D2c：U35
# 第 2 节：登记分析不应标 post hoc
g66('"Patients reclassified between engine and specification lay mainly near the threshold"', '"patients reclassified between engine and specification lay mainly near the threshold"')   # 结果 Q2：模块 L 主要对比（句首改为 In each cohort, …）
g66('"the 65 confirmation-cohort arterial-line patients flagged at full resolution"', '"Their standardized risk was"')                                          # 结果 Q2：模块 L 次要对比（确认队列失去标记组的风险一句）
# 第 7 节（R25 补充 04 第 1 节，监督答复）：公开代码包草稿照 U45、U57 的做法补出 r6（R/U66_release_draft.R，tag u66-release-r6，C:/mover/release/public_release_r6，只在本机），「用 r6 重跑 V8g，检查本身不改」：
#   判断规则（补充材料中写成「public code repository: <path>」的每个文件都在草稿中，且草稿有 README_draft.md）不变，只把草稿目录由 r3 的 C:/mover/public_release_draft 换成 r6（U45 起草稿改放 C:/mover/release/，r3 的目录不动）
g66('DR <- "C:/mover/public_release_draft"', 'DR <- "C:/mover/release/public_release_r6"')
writeLines(c("# U66：V8g 按 v16 更新的查找（R/U66_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH66), file.path("output_safe", "U66_consistency_changes.md"), useBytes = TRUE)
