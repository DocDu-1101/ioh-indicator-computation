# ---------- U72（v18 试组装第 8 步）：V8g 按 v18-pre（r30b 与补充材料 v18-pre）更新（由 R/U72_check_wrap.R v8g 在 R/U48 … U69_consistency_fix.R 之后读入，作用于拼好的代码 y；判断规则不变） ----------
# 按 U69 为止的查找在 v18-pre 上先跑一次（manuscript/_v18_build/U72_v8g_firstrun_without_fix.md）：50 项中 35 项不通过。处理：
#   (a) 作者改写（r28–r30）换了句子：查找换成 r30b 中同一结果的句子，数字的来源与算法、「事后分析应标 post hoc」「登记分析不应标 post hoc」的规则都不变；
#   (b) 名称：正文参考文献之后的小标题与补充材料 S11.6 的标题（改动稿 S-25、S-19）；参考文献由 35 篇变为 38 篇（r30b）；
#   (c) v18 指令改变了的规定：汉字可在 [待定：…]、[v18：…] 之内（指令第 8 步）；A11 已照 U70 v11 写入（改动稿 S-9 补 2），不再是占位；代码路径改查代码仓库的干净版本（指令第 7 步，README.md）；
#   (d) 不改的规则（不放宽，结果照实报告并写进待决定）：「正文中不再出现 monitoring gaps」；「time without a valid reading」第一次出现时的限定语。补充 02 第一节 1 (a)、(b) 接受这两处作者原文：追加只认原句的豁免，原规则不改，见下面 (e)
writeLines(y, file.path("manuscript", "_v18_build", "U72_v8g_code_before.R"), useBytes = TRUE)          # U69 为止的查找（供逐条核对）
CH72 <- character()
g72 <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH72 <<- c(CH72, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
# ---------- (b) 名称 ----------
g72('rb1 <- which(ms == "## Supplementary material")', 'rb1 <- which(ms == "## Supplementary Digital Content")')
g72('sec_txt(sp, "### S11.6 Database-wide pass rates by implementation (post hoc)")', 'sec_txt(sp, "### S11.6 Pass rates in the case pools by implementation (post hoc)")')
g72('rec("6", "参考文献 35 篇，编号 1–35", if (identical(refn, 1:35))', 'rec("6", "参考文献 38 篇，编号 1–38（r30b）", if (identical(refn, 1:38))')
g72('if (identical(firsts, 1:35)) "PASS"', 'if (identical(firsts, 1:38)) "PASS"')
# ---------- (a) 第 1 节：同一结果各处一致（查找换成 r30b 的句子） ----------
g72('P("正文", M, sprintf("%s MOVER anesthetics and %s VitalDB cases", n_(ev("MOVER", "m1", "n")), n_(ev("VDB", "m1", "n")))), P("摘要", M, sprintf("(%s and %s cases)", n_(ev("MOVER", "m1", "n")), n_(ev("VDB", "m1", "n")))),',
    'P("摘要", M, sprintf("%s eligible MOVER anesthetics and %s VitalDB cases with arterial channels", n_(ev("MOVER", "m1", "n")), n_(ev("VDB", "m1", "n")))), P("图 2 图注", M, sprintf("%s eligible adult anesthetics in MOVER and %s VitalDB cases with an arterial channel", n_(ev("MOVER", "m1", "n")), n_(ev("VDB", "m1", "n")))),')
g72('P("摘要", M, sprintf("by at most %s points in MOVER and %s in VitalDB",', 'P("摘要", M, sprintf("differences from the approximation reached %s points in MOVER and %s in VitalDB",')
g72('sprintf("changed the flagged proportion by %s to %s percentage points in MOVER and by %s to %s points in VitalDB",', 'sprintf("changed the flagged proportion by %s to %s points in MOVER and %s to %s in VitalDB",')
g72('P("正文", M, sprintf("(aggregation %s, 95%% CI %s to %s)",', 'P("正文", M, sprintf("aggregation (%s points; 95%% CI %s to %s)",')
g72('"%s%% and %s%% of cases were flagged under the specification approximation and %s%% and %s%% were indeterminate", f1(100 * m1$flag / m1$n), f1(100 * ev("VDB", "m1", "flag") / ev("VDB", "m1", "n")),',
    '"the specification flagged %s%% of %s eligible MOVER anesthetics and %s%% of %s VitalDB cases with an arterial channel; %s%% and %s%%, respectively, were indeterminate", f1(100 * m1$flag / m1$n), n_(m1$n), f1(100 * ev("VDB", "m1", "flag") / ev("VDB", "m1", "n")), n_(ev("VDB", "m1", "n")),')
g72('P("正文", M, sprintf("a median of %s minutes short of the 15-minute limit (5 or fewer in %s%%), and in %s%% the longest interval between readings was 5–10 minutes", sprintf("%.0f", UA$D_中位数), sprintf("%.0f", rhu(100 * UA$D_le5 / UA$无法判定, 0)), sprintf("%.0f", rhu(100 * UK$L_5_10 / UK$无法判定, 0)))),',
    'P("正文", M, sprintf("a median of %s minutes short of the 15-minute limit (5 minutes or less in %s%%)", sprintf("%.0f", UA$D_中位数), sprintf("%.0f", rhu(100 * UA$D_le5 / UA$无法判定, 0)))), P("正文", M, sprintf("In %s%% of indeterminate confirmation-cohort cases, the longest interval between readings was 5–10 minutes", sprintf("%.0f", rhu(100 * UK$L_5_10 / UK$无法判定, 0)))),')
g72('"%s%% of confirmation-cohort cases were flagged, %s%% were not flagged regardless of uncovered time and %s%% were indeterminate"', '"%s%% of confirmation-cohort cases were flagged, %s%% were not flagged regardless of uncovered time, and %s%% were indeterminate"')
g72('  P("正文", M, sprintf("%s%% rather than %s%% would have been flagged", f1(100 * up), f1(100 * lo))), ', '  ')        # r30b 删去了这一句；上限 47.9 只在表 2（同一行仍核对表 2 的 | 28.9–47.9 |）
g72('P("正文", M, sprintf("left %s%% indeterminate, against %s%%",', 'P("正文", M, sprintf("%s%% were indeterminate when invasive readings took priority, compared with %s%%",')
g72('P("摘要", M, sprintf("Specification and engine agreed closely (kappa %s–%s)",', 'P("摘要", M, sprintf("The two implementations agreed closely (kappa %s–%s)",')
g72('P("正文", M, sprintf("agreed closely (kappa %s–%s across the three cohorts",', 'P("正文", M, sprintf("showed close agreement in all three cohorts (kappa %s–%s;",')
g72('P("摘要", M, sprintf("(odds ratio per 10 minutes %s, 95%% CI %s–%s)",', 'P("摘要", M, sprintf("Odds ratios per 10 minutes were %s (95%% CI %s–%s)",')
g72('P("摘要", M, sprintf("(%s, %s–%s)", f2(es("CH3a", "or")), f2(es("CH3a", "lo")), f2(es("CH3a", "hi")))),', 'P("摘要", M, sprintf("%s (%s–%s) for non-home discharge", f2(es("CH3a", "or")), f2(es("CH3a", "lo")), f2(es("CH3a", "hi")))),')
g72('P("摘要", M, sprintf("(P = %s; ", f3(es("CH2", "p")))),', 'P("摘要", M, sprintf("(%s, %s–%s; ", f2(es("CH2", "or")), f2(es("CH2", "lo")), f2(es("CH2", "hi")))),')     # r30b 的摘要改报 CH2 的区间
g72('sprintf("(O2: %s, %s–%s; P = %s)",', 'sprintf("for O2 (OR %s, %s–%s; P = %s)",')
g72('sprintf("(%s per 10 minutes, %s–%s; likelihood-ratio P = %s)",', 'sprintf("(OR %s per 10 minutes, %s–%s; likelihood-ratio P = %s)",')
g72('sprintf("its exploratory estimate was %s", oc("CH3b"))', 'sprintf("the exploratory OR was %s", oc("CH3b"))')
g72('sprintf("(CH1 %s, %s–%s", f2(u1$or), f2(u1$lo), f2(u1$hi))', 'sprintf("(CH1: %s, %s–%s", f2(u1$or), f2(u1$lo), f2(u1$hi))')
# ---------- (a) 第 2 节：post hoc 标签（每一项仍查同一结果所在的句子） ----------
g72('c("U35（摘要 Methods）", "and post hoc in broader case pools")', 'c("U35（摘要 Methods）", "we extended the comparison to 49,956 eligible MOVER anesthetics")')
g72('c("U35（摘要 Results）", "In broader case pools (post hoc)")', 'c("U35（摘要 Results）", "differences from the approximation reached")')
g72('c("U35（Results Q1）", "Post hoc, in broader case pools")', 'c("U35（Results Q1）", "In broader case pools (post hoc; exposure data only)")')
g72('c("U35（Methods Q1）", "Post hoc, in broader case pools")', 'c("U35（Methods Q1）", "we examined all eligible adult anesthetics in MOVER")')
g72('c("U33（Methods Q1）", "post hoc, we applied the 2020 public version\'s definitions")', 'c("U33（Methods Q1）", "we applied the definitions in the 2020 public version")')
g72('c("U30（Results Q1）", "82%–89% of hypotensive minutes lost on aggregation")', 'c("U30（Results Q1）", "lost to aggregation, 82%–89% fell in valid windows")')
g72('c("U34（Results Q1）", "indeterminate cases fell a median of")', 'c("U34（Results Q1）", "counted time below 65 mmHg fell a median of")')
g72('c("U32（Results Q3）", "unadjusted ORs were larger")', 'c("U32（Results Q3）", "Unadjusted ORs were larger in post hoc analyses")')
g72('c("U29d（Results Q2）", "resampling that kept every patient moved limits")', 'c("U29d（Results Q2）", "retaining every patient in each resample")')
g72('c("模块 L 事后队列（Results Q2）", "These descriptive analyses were post hoc outside the confirmation cohort")', 'c("模块 L 事后队列（Results Q2）", "These descriptive comparisons were post hoc outside the confirmation cohort")')
g72('c("U35（Discussion）", "in the case pools (post hoc) implementations differed from the specification by up to")', 'c("U35（Discussion）", "each implementation differed from the specification approximation by at most")')
g72('c("U35（Discussion）", "a 15-minute carry-forward limit removed most indeterminate classifications")', 'c("U35（Discussion）", "a 15-minute carry-forward limit resolved most indeterminate classifications")')
g72('c("U30（Discussion）", "keeping one reading every 5 minutes changed the flagged proportion far less")', 'c("U30（Discussion）", "Sparser sampling alone did not appear to explain the aggregation effect")')
g72('c("CH1（Results Q3）", "CH1 was confirmed: each additional 10 minutes")', 'c("CH1（Results Q3）", "confirming CH1 (Supplement S10.2)")')
g72('c("模块 M 第 1 项（Results Q1）", "The specification approximation and the engine agreed closely (kappa")', 'c("模块 M 第 1 项（Results Q1）", "The specification approximation and the engine showed close agreement in all three cohorts")')
g72('c("模块 M 第 2 项（Results Q1）", "In arterial-line cases, aggregation changed the flagged proportion most in the factorial analysis")', 'c("模块 M 第 2 项（Results Q1）", "In the arterial-line factorial analysis, aggregation changed the flagged proportion by")')
g72('c("模块 L 主要对比（Results Q2）", "patients reclassified between engine and specification lay mainly near the threshold")', 'c("模块 L 主要对比（Results Q2）", "The engine and specification disagreed for")')
g72('c("模块 L 次要对比（Results Q2）", "The standardized risk of O1 for the group that lost the flag")', 'c("模块 L 次要对比（Results Q2）", "standardized O1 risk for this entire group was")')
g72('c("CH2、CH3a（Results Q3）", "Under Holm\'s procedure (unadjusted P values against thresholds of 0.025 and 0.05), CH3a was confirmed")', 'c("CH2、CH3a（Results Q3）", "Under Holm\'s procedure, unadjusted P values for CH3a and CH2")')
# ---------- (c) v18 指令改变了的规定 ----------
g72('phs <- unlist(regmatches(ms, gregexpr("\\\\[待[^]]*\\\\]", ms))); left <- gsub("\\\\[待[^]]*\\\\]", "", ms)', 'phs <- unlist(regmatches(ms, gregexpr("\\\\[(?:待|v18：)[^]]*\\\\]", ms))); left <- gsub("\\\\[(?:待|v18：)[^]]*\\\\]", "", ms)')
g72('rec("3", "正文：中文只在作者占位与 Key Points 的说明行中"', 'rec("3", "正文：中文只在作者占位、[v18：…] 标记（v18 试组装）与 Key Points 的说明行中"')
g72('oth <- phs[!startsWith(phs, "[待确认")]', 'oth <- phs[!startsWith(phs, "[待确认") & !startsWith(phs, "[v18：")]')
g72('rec("3", "补充材料与在线档案：没有中文", if (!any(grepl(HAN, c(sp, ar)))) "PASS" else "FAIL", sprintf("补充材料 %d 行、在线档案 %d 行含中文", sum(grepl(HAN, sp)), sum(grepl(HAN, ar))))',
    'rec("3", "补充材料与在线档案：中文只在 [待定：…]、[v18：…] 标记之内（v18 试组装，指令第 8 步）", if (!any(grepl(HAN, gsub("\\\\[(?:待定|待确认|v18)[^]]*\\\\]", "", c(sp, ar))))) "PASS" else "FAIL", sprintf("补充材料 %d 行、在线档案 %d 行含中文；标记之外 %d 行", sum(grepl(HAN, sp)), sum(grepl(HAN, ar)), sum(grepl(HAN, gsub("\\\\[(?:待定|待确认|v18)[^]]*\\\\]", "", c(sp, ar))))))')
g72('rec("3", "在线档案 A11：作者复核仍是占位（指令：不改）", if (any(grepl("^\\\\[AUTHOR: the authors\' review of the decisions", ar))) "有疑问" else "FAIL", "A11 的「[AUTHOR: …]」占位照原样保留，待作者填写；投稿前须完成")',
    'rec("3", "在线档案 A11：已照 U70 v11（已签名）写入作者的复核（改动稿 S-9 补 2）：U70 v3 英文版 108 行，复核者都填为 First author", if (sum(grepl("^\\\\| [0-9]+ \\\\|.*\\\\| First author \\\\| (Accept|Modify) \\\\|", ar)) == 108 && !any(grepl("^\\\\[AUTHOR: the authors\' review of the decisions", ar))) "PASS" else "FAIL", sprintf("填好的行 %d 行；理由为英译，待作者核对（A11 开头的 [v18：…] 标记）", sum(grepl("^\\\\| [0-9]+ \\\\|.*\\\\| First author \\\\| (Accept|Modify) \\\\|", ar))))')
ROOT72 <- dirname(normalizePath(".", winslash = "/"))   # 项目文件夹的上一级（补充 02 第六节 2：路径由项目根目录拼出，不写死）
g72(sprintf('DR <- "%s"', file.path(ROOT72, "release", "public_release_r7")), sprintf('DR <- "%s"', file.path(ROOT72, "ioh-indicator-computation")))
g72('file.exists(file.path(DR, "README_draft.md"))', 'file.exists(file.path(DR, "README.md"))')
g72('rec("7", "补充材料中写成「public code repository: <path>」的文件都在公开代码包草稿中"', 'rec("7", "补充材料中写成「public code repository: <path>」的文件都在代码仓库的干净版本（v18 指令第 7 步）中"')
# ---------- (e) 补充 02 第一节 1 (a)、(b)：接受作者原文，只认 r30b 的两处原句（只增不改原规则；别处再出现照旧不通过） ----------
#   (a) 摘要：「time without a valid reading under those rules」——those rules 指前文的计算规则，规则要求的限定已经具备
#   (b) 方法：「as suggested by the wording on monitoring gaps」——指 BP-03 规格原文的说法，不是本文对未覆盖时间的称呼
g72('  ok <- !is.na(f) && grepl("^time without a valid reading under the ((specified )?processing rules|rules used)", f)',
    '  EX4A <- "Cases were indeterminate if classification depended on time without a valid reading under those rules."; ex4a <- !is.na(f) && sc == "## Abstract" && sum(lengths(regmatches(M, gregexpr(EX4A, M, fixed = TRUE)))) == 1 && startsWith(f, "time without a valid reading under those rules."); ok <- !is.na(f) && (grepl("^time without a valid reading under the ((specified )?processing rules|rules used)", f) || ex4a)')
g72('if (is.na(f)) "没有出现" else sprintf("第一次出现：「%s…」", f)) }',
    'if (is.na(f)) "没有出现" else sprintf("第一次出现：「%s…」%s", f, if (ex4a) "；豁免：r30b 摘要的原句「Cases were indeterminate if classification depended on time without a valid reading under those rules.」（补充 02 第一节 1 (a)）" else "")) }')
g72('mg <- regmatches(M, gregexpr("(?i)monitoring gaps?", M, perl = TRUE))[[1]]',
    'EX4B <- "We combined sources first, as suggested by the wording on monitoring gaps,"; n4b <- sum(lengths(regmatches(M, gregexpr(EX4B, M, fixed = TRUE)))); M4B <- if (n4b == 1) sub(EX4B, "", M, fixed = TRUE) else M; mg <- regmatches(M4B, gregexpr("(?i)monitoring gaps?", M4B, perl = TRUE))[[1]]')
g72('rec("4", "正文中不再出现「monitoring gaps」", if (length(mg)) "FAIL" else "PASS", sprintf("出现 %d 处", length(mg)))',
    'rec("4", "正文中不再出现「monitoring gaps」", if (length(mg)) "FAIL" else "PASS", sprintf("出现 %d 处%s", length(mg), if (n4b == 1) "；豁免 1 处：方法中 r30b 的原句「We combined sources first, as suggested by the wording on monitoring gaps, …」（补充 02 第一节 1 (b)）" else ""))')
writeLines(c("# U72：V8g 按 v18-pre 更新的查找（R/U72_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH72), file.path("output_safe", "U72_consistency_changes.md"), useBytes = TRUE)
