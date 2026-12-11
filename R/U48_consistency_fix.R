# ---------- U48（R18b，补充 02 第 2 节）：V8g 按 r18b 更新（由 R/U48_check_wrap.R v8g 读入，作用于拼好的代码 y；判断规则不变） ----------
# 1. 结果文件改读 U42 更正后的版本（同 V8c，R/U46_number_check.R）：模块 M（u42-J1）、U35 与 U34 的逐例结果（u42-J10、u42-J9）、U33 的精确数表（J8）
# 2. r15–r18 改写的句子：数字与定义不变的，查找的文字换成 r18b 的句子；S11.6 的区间已换成 U41b 的患者整群区间（两位小数），改读 U41b 更正后的报告
# 3. r18b 中已没有的句子：删去该项查找（逐处记在 output_safe/U48_consistency_changes.md）；第 4 节的措辞规则与「有疑问」各项不改（见 R18b_待决定）
gx <- function(a, b, n = 1) { k <- sum(lengths(regmatches(y, gregexpr(a, y, fixed = TRUE)))); if (k != n) stop("出现 ", k, " 处（应为 ", n, "）：", a); y <<- gsub(a, b, y, fixed = TRUE); CH48 <<- c(CH48, sprintf("| %s | %s |", gsub("|", "/", a, fixed = TRUE), gsub("|", "/", b, fixed = TRUE))) }
CH48 <- character(); RP <- "C:/mover/repro_20261027"
gx('REG <- file.path(LOCAL_DIR, "U29_real", "run1")', sprintf('REG <- "%s/u42-J1/derived_local/U29_real/run1"', RP))
gx('assign("R1", file.path("derived_local", "U35", "run1"), envir = e35)', sprintf('assign("R1", "%s/u42-J10/derived_local/U35/run1", envir = e35)', RP))
gx('file.path(LOCAL_DIR, "U34", "run1", ', sprintf('file.path("%s/u42-J9/derived_local", "U34", "run1", ', RP), n = 4)
gx('file.path("manuscript", "_supp_parts", "U33_full_exact.csv")', 'file.path("manuscript", "_supp_parts", "U42_rerun", "J8", "U33_full_exact_d3fix.csv")')
# U41b（更正后，J10）的整群区间：S11.6 表 B、表 C 中换入的格（两位小数；比例用「–」）
UB41 <- readLines(file.path("output_safe", "U42", "J10", "output_safe", "U41_runs", "B_run1", "U41b_U35_cluster_bootstrap_d3fix.md"), encoding = "UTF-8", warn = FALSE)
ub41 <- function(db, m, q) { r <- UB41[startsWith(UB41, sprintf("| %s | %d. ", db, m)) & grepl(sprintf("| %s |", q), UB41, fixed = TRUE)]; stopifnot(length(r) == 1); trimws(strsplit(r, "|", fixed = TRUE)[[1]])[-1][6] }
ub41r <- function(db, m) sprintf("| %s |", sub(" to ", "–", ub41(db, m, "Pass rate"), fixed = TRUE))
# ---------- 1. U35 ----------
gx('sprintf("%s adult anesthetics in MOVER and %s cases"', 'sprintf("%s MOVER anesthetics and %s VitalDB cases"')
# r18b 的正文不再给第 1 种的达标率与下界（改为标记比例与无法判定比例，下面「三类比例」一项核对）：删去这一处查找
gx('P("正文", M, sprintf("was %s%% and %s%%, and %s%% and %s%% of all cases", f1(100 * ev("MOVER", "m1", "rate")), f1(100 * ev("VDB", "m1", "rate")), f1(100 * ev("MOVER", "m1", "lb")), f1(100 * ev("VDB", "m1", "lb")))),', '')
gx('P("S11.6", S116, sprintf("| %s (%s–%s) |", f1(100 * ev("MOVER", "m1", "rate")), f1(100 * ev("MOVER", "m1", "lo")), f1(100 * ev("MOVER", "m1", "hi"))))', 'P("S11.6", S116, ub41r("MOVER", 1))')
gx('P("S11.6", S116, sprintf("| %s (%s–%s) |", f1(100 * ev("VDB", "m1", "rate")), f1(100 * ev("VDB", "m1", "lo")), f1(100 * ev("VDB", "m1", "hi"))))', 'P("S11.6", S116, ub41r("VitalDB", 1))')
gx('sprintf("by %s to %s points in MOVER and %s to %s points in VitalDB", sg1(100 * min(dM$diff)), sg1(100 * max(dM$diff)), sg1(100 * min(dV$diff)), sg1(100 * max(dV$diff)))',
   'sprintf("by at most %s points in MOVER and %s in VitalDB", f1(100 * max(abs(dM$diff))), f1(100 * max(abs(dV$diff))))')
gx('sprintf("by %s to %s percentage points in MOVER, changing the flag in either direction in %s–%s cases per 1,000", sg1(100 * min(dM$diff)), sg1(100 * max(dM$diff)), f1(min(dM$per1000)), f1(max(dM$per1000)))',
   'sprintf("changed the flagged proportion by %s to %s percentage points in MOVER and by %s to %s points in VitalDB", sg1(-100 * max(dM$diff)), sg1(-100 * min(dM$diff)), sg1(-100 * max(dV$diff)), sg1(-100 * min(dV$diff)))')
agg41 <- -as.numeric(regmatches(ub41("VitalDB", 5, "Pass rate: difference from 1"), gregexpr("[+-][0-9.]+", ub41("VitalDB", 5, "Pass rate: difference from 1")))[[1]])
gx('sprintf("(%s–%s per 1,000; aggregation %s, 95%% CI %s–%s)", f1(min(dV$per1000)), f1(max(dV$per1000)), sg1(100 * ev("VDB", "m5", "diff")), f1(100 * ev("VDB", "m5", "diff_lo")), f1(100 * ev("VDB", "m5", "diff_hi")))',
   'sprintf("(aggregation %s, 95%% CI %s to %s)", sg1(agg41[1]), sg1(agg41[3]), sg1(agg41[2]))')
gx('P("S11.6", S116, sprintf("%s (%s to %s)", sub("^\\\\+", "+", sprintf("%+.2f", 100 * ev("VDB", "m5", "diff"))), sprintf("%+.2f", 100 * ev("VDB", "m5", "diff_lo")), sprintf("%+.2f", 100 * ev("VDB", "m5", "diff_hi"))))',
   'P("S11.6", S116, ub41("VitalDB", 5, "Pass rate: difference from 1"))')
gx('P("正文 Results Q1", M, sprintf("ranged from %s to %s points across implementations", f1(100 * bt[1]), f1(100 * bt[2])))', 'P("Box S1", BOX, sprintf("ranged from %s to %s points with the implementation alone", f1(100 * bt[1]), f1(100 * bt[2])))')
gx('P("正文 Discussion", M, sprintf("varied from %s to %s points with the implementation", f1(100 * bt[1]), f1(100 * bt[2])))', 'P("正文 Discussion", M, sprintf("ranged from %s to %s points by implementation", f1(100 * bt[1]), f1(100 * bt[2])))')
gx('P("正文 Discussion", M, sprintf("%s%%, %s%% and %s%%", f1(100 * m1$flag / m1$n), f1(100 * m1$noflag / m1$n), f1(100 * m1$indet / m1$n)))',
   'P("正文 Results Q1", M, sprintf("%s%% and %s%% of cases were flagged under the specification approximation and %s%% and %s%% were indeterminate", f1(100 * m1$flag / m1$n), f1(100 * ev("VDB", "m1", "flag") / ev("VDB", "m1", "n")), f1(100 * m1$indet / m1$n), f1(100 * ev("VDB", "m1", "indet") / ev("VDB", "m1", "n"))))')
# ---------- 1. U34：正文的局限一句 r18b 中已没有；Box S1 第 3 版的写法 ----------
gx('has(M, "in half of indeterminate cases all uncovered time followed the last reading") && has(BOX, "half of indeterminate cases had all uncovered time after the last reading")',
   'has(BOX, sprintf("all uncovered time followed the last reading in %d of %d (%s%%) in the VitalDB study cohort", VK$L_le5, VK$无法判定, f1(100 * vh)))')
# ---------- 1. 模块 M 与 kappa、Q3 的 OR ----------
gx('sprintf("%s%% of confirmation-cohort cases were not flagged, but only %s%% were not flagged regardless of uncovered time; %s%% were indeterminate", f1(100 * (1 - lo)), f1(100 * nf), f1(100 * ind))',
   'sprintf("%s%% of confirmation-cohort cases were flagged, %s%% were not flagged regardless of uncovered time and %s%% were indeterminate", f1(100 * lo), f1(100 * nf), f1(100 * ind))')
gx('P("正文", M, sprintf("anywhere from %s%% to %s%%", f1(100 * lo), f1(100 * up)))', 'P("正文", M, sprintf("%s%% rather than %s%% would have been flagged", f1(100 * up), f1(100 * lo)))')
gx('P("Box S1", BOX, sprintf("(%s%%, %s%% and %s%%)", f1(100 * lo), f1(100 * nf), f1(100 * ind)))', 'P("Box S1", BOX, sprintf("%s%% of confirmation-cohort cases were indeterminate", f1(100 * ind)))')
gx('sprintf("Specification and engine agreed (kappa %s–%s)"', 'sprintf("Specification and engine agreed closely (kappa %s–%s)"')
gx('P("正文", M, sprintf("to %s and %s (from %s and %s)", f3(g2("C", "kappa_var")), f3(g2("R0", "kappa_var")), f3(g2("C", "kappa_reg")), f3(g2("R0", "kappa_reg"))))',
   'P("正文", M, sprintf("against %s and %s in MOVER arterial-line cases", f3(g2("C", "kappa_reg")), f3(g2("R0", "kappa_reg"))))')
gx('P("Box S1", BOX, sprintf("kappa %s to %s in arterial-line cases"', 'P("Box S1", BOX, sprintf("(kappa %s to %s)"')
gx('P("摘要", M, sprintf("(odds ratio %s, 95%% CI %s–%s)"', 'P("摘要", M, sprintf("(odds ratio per 10 minutes %s, 95%% CI %s–%s)"')
# ---------- 2. post hoc 标签：查找句子用的写法按 r18b ----------
gx('c("U33（Results Q1）", "the artifact rule of the 2020 public version")', 'c("U33（Results Q1）", "the 2020 public artifact rule lowered the specification\'s flagged proportion")')
gx('c("U29d（Results Q2）", "a fractional-random-weight bootstrap, with no failed resamples in VitalDB")', 'c("U29d（Results Q2）", "Resampling that kept every patient moved these interval limits")')
gx('"In the broader case pools (post hoc), these effects were smaller in MOVER"', '"In the case pools (post hoc), implementations differed from the specification approximation"')
gx('"database-wide in MOVER (post hoc) these were"', '"cut the case pools\' indeterminate share"')
gx('"most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg"', '"retaining one reading every 5 minutes changed the flagged proportion much less"')
gx(', c("U34（Discussion，局限）", "in half of indeterminate cases all uncovered time followed the last reading"))', ')')
gx('"In arterial-line cases, five-minute median aggregation lowered the flagged proportion at the first window start"', '"In arterial-line cases, five-minute median aggregation, which the specification does not address"')
gx('"Under Holm\'s procedure, CH3a was confirmed"', '"Under Holm\'s procedure (unadjusted P values against thresholds of 0.025 and 0.05), CH3a was confirmed"')
# ---------- 6. 参考文献：r18 加 Li 2026 后为 35 篇 ----------
gx('"参考文献 32 篇，编号 1–32", if (identical(refn, 1:32))', '"参考文献 35 篇，编号 1–35", if (identical(refn, 1:35))')
gx('if (identical(firsts, 1:32))', 'if (identical(firsts, 1:35))')
writeLines(c("# U48：V8g 按 r18b 更新的查找（R/U48_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH48), file.path("output_safe", "U48_consistency_changes.md"), useBytes = TRUE)
# ---------- R18 补充 03 第 2 条：「有疑问」(a)、(b) 两条查找删去（所针对的 r12 句子 r18b 中已没有；(c)–(e) 保留，列入作者的投稿前清单） ----------
gx('rec("1", "U35：下界一句写明分母（r12：「and 62.6% and 51.8% of all cases were unflagged」）"', '(function(...) NULL)("1", "U35：下界一句写明分母（r12：「and 62.6% and 51.8% of all cases were unflagged」）"')
gx('rec("1", "U30 的结果在讨论中引用的补充材料节"', '(function(...) NULL)("1", "U30 的结果在讨论中引用的补充材料节"')
writeLines(c("# U48：V8g 按 r18b 更新的查找（R/U48_consistency_fix.R 自动生成；原文 → 新文，表格中的「|」写作「/」）", "", "| 原 | 新 |", "|---|---|", CH48), file.path("output_safe", "U48_consistency_changes.md"), useBytes = TRUE)
