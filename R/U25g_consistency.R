# ============================================================
# U25g 第 4 项：最终一致性检查（99_verify 的 V8g；指令称「V8f」，但 V8f 已是汉字核对）→ output_safe/U25g_consistency.md
#   逐项检查（指令第 4 节 1–6，另加第 7 项：补充材料中「public code repository: <path>」的文件在公开代码包草稿中存在），每条判为 PASS、FAIL 或「有疑问」：
#   1 同一结果各处一致：标准值由结果文件算出（U35 用 R/U35_finalize.R 的估计代码由逐台结果重算；U34 用其汇总表；模块 M、C1 用 v3-real-r1 的汇总表；U32、U33 用其结果文件），
#     再在正文（含摘要、表、图注）、Box S1、补充材料与在线档案中查找按各处精度写出的字符串
#   2 「post hoc」标签：报告事后分析的句子，句中或同段有「post hoc」；登记分析（CH1–CH3、模块 L 的主要对比、模块 M）的句子中没有
#   3 残留：没有「待定稿」「[U3」「[CC」「TODO」；正文中文只在作者占位与 Key Points 的说明行中
#   4 术语；5 U34、U35 实际使用的时间窗、读数规则、门槛与分母（对照计划与代码，不只看两次运行是否相同）；6 引用（32 篇、首次引用顺序、每篇被引用；新增 3 篇的网址）
#   只读文本、汇总表与本机代码，不读逐行数据（逐台结果只经 U35 的估计代码汇总），不改任何稿件文字。运行：Rscript R/U25g_consistency.R
# ============================================================
source("config.R")
rl <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
MSF <- file.path("manuscript", "manuscript_v7.md"); SPF <- file.path("manuscript", "supplement_v7.md"); ARF <- file.path("manuscript", "online_archive_v7.md")
ms <- rl(MSF); sp <- rl(SPF); ar <- rl(ARF)
nosup <- function(x) gsub("<sup>[^<]*</sup>", "", x)
M <- nosup(paste(ms, collapse = "\n")); S <- paste(sp, collapse = "\n"); A <- paste(ar, collapse = "\n")
sec_txt <- function(x, h) { a <- which(x == h); stopifnot(length(a) == 1); lv <- nchar(sub("^(#+) .*$", "\\1", h)); e <- c(which(seq_along(x) > a & grepl(sprintf("^#{1,%d} ", lv), x)), length(x) + 1)[1] - 1; paste(x[a:e], collapse = "\n") }
BOX <- sec_txt(sp, "### S11.7 Checklist before comparing the indicator across sites or record systems")
S115 <- sec_txt(sp, "### S11.5 Minutes needed to change indeterminate classifications, and intervals between readings (post hoc)")
S116 <- sec_txt(sp, "### S11.6 Database-wide pass rates by implementation (post hoc)"); S111 <- sec_txt(sp, "### S11.1 Module M results (v3-real-r1)")
S114 <- sec_txt(sp, "### S11.4 Compatibility with the 2020 public version of BP-03 (post hoc)"); S102 <- sec_txt(sp, "### S10.2 Module C1: the four confirmatory hypotheses (CH1 gatekeeper, then Holm) and O4")
S106 <- sec_txt(sp, "### S10.6 Unadjusted estimates (post hoc, descriptive)"); A86 <- sec_txt(ar, "### A8.6 Minutes needed to change indeterminate classifications; monitoring gaps and BP-02 (U34; tags u34-plan-r1 and u34-r1)")
A87 <- sec_txt(ar, "### A8.7 Database-wide pass rates by implementation (U35; tags u35-plan-r1 and u35-r1)")
T2 <- sec_txt(ms, "## Table 2")
RES <- list(); rec <- function(item, what, status, detail) RES[[length(RES) + 1]] <<- data.frame(item = item, what = what, status = status, detail = detail, stringsAsFactors = FALSE)
has <- function(doc, s) grepl(s, doc, fixed = TRUE)
chk_str <- function(item, what, pairs) { miss <- pairs[!mapply(has, pairs$doc, pairs$s), , drop = FALSE]
  rec(item, what, if (nrow(miss)) "FAIL" else "PASS", if (nrow(miss)) paste(sprintf("%s 中找不到「%s」", miss$where, miss$s), collapse = "；") else sprintf("%d 处写法都找到", nrow(pairs))) }
P <- function(where, doc, s) data.frame(where = where, doc = I(list(doc)), s = s, stringsAsFactors = FALSE)
pairs <- function(...) { z <- rbind(...); z$doc <- unlist(z$doc); z }
rhu <- function(v, d) sign(v) * floor(abs(v) * 10^d + 0.5 + 1e-9) / 10^d
f1 <- function(v) sprintf("%.1f", rhu(v, 1)); f2 <- function(v) sprintf("%.2f", rhu(v, 2)); f3 <- function(v) sprintf("%.3f", rhu(v, 3)); n_ <- function(v) format(v, big.mark = ",", trim = TRUE)
sg1 <- function(v) ifelse(v < 0, paste0("−", f1(abs(v))), paste0("+", f1(v))); sg2 <- function(v) ifelse(v < 0, paste0("−", f2(abs(v))), paste0("+", f2(v)))
REG <- file.path(LOCAL_DIR, "U29_real", "run1"); rdc <- function(f) fread(file.path(REG, f), encoding = "UTF-8")
# ========== 1. 同一结果，各处一致 ==========
# U35：R/U35_finalize.R 的估计代码（同 V8c）
fz <- rl("R/U35_finalize.R"); z0 <- which(startsWith(fz, "DBS <- c(MOVER")); z1 <- which(startsWith(fz, "# ---------- 实现检查 3"))
e35 <- new.env(); assign("R1", file.path("derived_local", "U35", "run1"), envir = e35); eval(parse(text = fz[z0:(z1 - 1)], encoding = "UTF-8"), envir = e35)
E <- e35$EST; B <- e35$BTW; ev <- function(d, m, c) E[db == d & method == m][[c]]
dM <- E[db == "MOVER" & method != "m1"]; dV <- E[db == "VDB" & method != "m1"]
chk_str("1", "U35：例数、达标率与下界（正文、S11.6、在线档案 A8.7）", pairs(
  P("正文", M, sprintf("%s adult anaesthetics in MOVER and %s cases", n_(ev("MOVER", "m1", "n")), n_(ev("VDB", "m1", "n")))), P("摘要", M, sprintf("(%s and %s cases)", n_(ev("MOVER", "m1", "n")), n_(ev("VDB", "m1", "n")))),
  P("正文", M, sprintf("was %s%% and %s%%, of which %s%% and %s%%", f1(100 * ev("MOVER", "m1", "rate")), f1(100 * ev("VDB", "m1", "rate")), f1(100 * ev("MOVER", "m1", "lb")), f1(100 * ev("VDB", "m1", "lb")))),
  P("S11.6", S116, sprintf("| %s (%s–%s) |", f1(100 * ev("MOVER", "m1", "rate")), f1(100 * ev("MOVER", "m1", "lo")), f1(100 * ev("MOVER", "m1", "hi")))),
  P("S11.6", S116, sprintf("| %s (%s–%s) |", f1(100 * ev("VDB", "m1", "rate")), f1(100 * ev("VDB", "m1", "lo")), f1(100 * ev("VDB", "m1", "hi")))),
  P("S11.6", S116, sprintf("(n = %s)", n_(ev("MOVER", "m1", "n")))), P("S11.6", S116, sprintf("(n = %s)", n_(ev("VDB", "m1", "n")))),
  P("在线档案 A8.7", A87, sprintf("%s%% in MOVER (%s operations) and %s%% in VitalDB (%s cases)", f1(100 * ev("MOVER", "m1", "rate")), n_(ev("MOVER", "m1", "n")), f1(100 * ev("VDB", "m1", "rate")), n_(ev("VDB", "m1", "n"))))))
chk_str("1", "U35：与第 1 种的差值、每 1,000 例、聚合的区间（正文一位小数；在线档案两位小数；参照第 1 种，差值 = 第 k 种减第 1 种，每 1,000 例为两个方向之和，Newcombe 配对区间）", pairs(
  P("摘要", M, sprintf("by %s to %s points in MOVER and %s to %s points in VitalDB", sg1(100 * min(dM$diff)), sg1(100 * max(dM$diff)), sg1(100 * min(dV$diff)), sg1(100 * max(dV$diff)))),
  P("正文", M, sprintf("by %s to %s percentage points in MOVER, changing the flag in either direction in %s–%s cases per 1,000", sg1(100 * min(dM$diff)), sg1(100 * max(dM$diff)), f1(min(dM$per1000)), f1(max(dM$per1000)))),
  P("正文", M, sprintf("(%s–%s per 1,000; aggregation %s, 95%% CI %s–%s)", f1(min(dV$per1000)), f1(max(dV$per1000)), sg1(100 * ev("VDB", "m5", "diff")), f1(100 * ev("VDB", "m5", "diff_lo")), f1(100 * ev("VDB", "m5", "diff_hi")))),
  P("S11.6", S116, sprintf("%s (%s to %s)", sub("^\\+", "+", sprintf("%+.2f", 100 * ev("VDB", "m5", "diff"))), sprintf("%+.2f", 100 * ev("VDB", "m5", "diff_lo")), sprintf("%+.2f", 100 * ev("VDB", "m5", "diff_hi")))),
  P("S11.6", S116, "Newcombe (1998) method 10 for paired differences"),
  P("在线档案 A8.7", A87, sprintf("by %s to %s percentage points in MOVER and by %s to %s in VitalDB", sg2(100 * min(dM$diff)), sg2(100 * max(dM$diff)), sg2(100 * min(dV$diff)), sg2(100 * max(dV$diff))))))
bt <- c(min(B$diff), max(B$diff))
chk_str("1", "U35：两库之差的范围（正文一位小数，S11.6 与在线档案两位小数）", pairs(
  P("正文 Results Q1", M, sprintf("ranged from %s to %s points across implementations", f1(100 * bt[1]), f1(100 * bt[2]))), P("正文 Discussion", M, sprintf("varied from %s to %s points with the implementation", f1(100 * bt[1]), f1(100 * bt[2]))),
  P("S11.6", S116, sprintf("| %s to %s |", sprintf("%+.2f", 100 * bt[1]), sprintf("%+.2f", 100 * bt[2]))), P("在线档案 A8.7", A87, sprintf("ranged from %s to %s percentage points", sprintf("%+.2f", 100 * bt[1]), sprintf("%+.2f", 100 * bt[2])))))
m1 <- E[db == "MOVER" & method == "m1"]
chk_str("1", "U35：MOVER 第 1 种的三类比例（讨论）与 S11.6 的计数", pairs(P("正文 Discussion", M, sprintf("%s%%, %s%% and %s%%", f1(100 * m1$flag / m1$n), f1(100 * m1$noflag / m1$n), f1(100 * m1$indet / m1$n))),
  P("S11.6", S116, sprintf("%s / %s / %s", n_(m1$flag), n_(m1$indet), n_(m1$noflag)))))
rec("1", "U35：「of which 62.6% and 51.8% were unflagged regardless」的分母", "有疑问",
    sprintf("62.6%% 与 51.8%% 是占全部病例（%s 与 %s）的比例（S11.6 的下界），不是占未标记病例的比例；「of which」可能被读成后者（例如 62.6%% × 74.7%%）。数值本身与 S11.6 相同", n_(ev("MOVER", "m1", "n")), n_(ev("VDB", "m1", "n"))))
u30s <- grep("Most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg", ms, value = TRUE)
rec("1", "U30 的结果在讨论中引用的补充材料节", if (length(u30s) == 1 && grepl("Supplementary Material S11", u30s)) "PASS" else "有疑问",
    "讨论第 2 段「Most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg, consistent with the removal of brief episodes (Supplementary Material S4)」：前半句是 U30 的结果（在 S11.3），引用的是 S4（模块 F，支持后半句「brief episodes」）；V8e 的预设按 S4 核对通过")
# U34
UA <- fread(file.path(LOCAL_DIR, "U34", "run1", "U34_C_A.csv"), encoding = "UTF-8")[组合 == "规格组合" & 子集 == "全部"]; UK <- fread(file.path(LOCAL_DIR, "U34", "run1", "U34_C_B_key.csv"), encoding = "UTF-8")[子集 == "全部"]
VK <- fread(file.path(LOCAL_DIR, "U34", "run1", "U34_VDB_B_key.csv"), encoding = "UTF-8")[子集 == "全部"]; vh <- VK$L_le5 / VK$无法判定
chk_str("1", "U34：确认队列的所需分钟与最长间隔（正文、S11.5、在线档案 A8.6）", pairs(
  P("正文", M, sprintf("a median of %s minutes short of the 15-minute limit (5 or fewer in %s%%), and in %s%% the longest interval between readings was 5–10 minutes", sprintf("%.0f", UA$D_中位数), sprintf("%.0f", rhu(100 * UA$D_le5 / UA$无法判定, 0)), sprintf("%.0f", rhu(100 * UK$L_5_10 / UK$无法判定, 0)))),
  P("S11.5", S115, sprintf("| %s (%s–%s) |", f1(UA$D_中位数), f1(UA$D_P25), f1(UA$D_P75))), P("S11.5", S115, sprintf("%s (%s%%)", n_(UA$D_le5), f1(100 * UA$D_le5 / UA$无法判定))),
  P("S11.5", S115, sprintf("%s (%s%%)", n_(UK$L_5_10), f1(100 * UK$L_5_10 / UK$无法判定))), P("在线档案 A8.6", A86, sprintf("%s of %s (%s%%) in the confirmation cohort", UK$L_5_10, UK$无法判定, f1(100 * UK$L_5_10 / UK$无法判定)))))
rec("1", "U34：VitalDB「一半」（正文局限、Box S1）对应 S11.5 与在线档案的 149/302", if (abs(vh - 0.5) < 0.05 && has(M, "in half of indeterminate cases all uncovered time followed the last reading") && has(BOX, "half of indeterminate cases had all uncovered time after the last reading") &&
    has(S115, sprintf("%s (%s%%)", VK$L_le5, f1(100 * vh))) && has(A86, sprintf("%d of the %d indeterminate cases (%s%%)", VK$L_le5, VK$无法判定, f1(100 * vh)))) "PASS" else "FAIL",
    sprintf("VitalDB 无法判定 %d 例中最长间隔 ≤5 分钟 %d 例（%s%%），各处一致", VK$无法判定, VK$L_le5, f1(100 * vh)))
# 模块 M 第 4 项（确认队列）：71.1 / 52.1 / 19.1、28.9–47.9；44.2 / 1.1
I4 <- rdc("M_C_item4.csv"); i4 <- function(rule, sub, col) I4[规则 == rule & 子集 == sub & 边界 == ">15"][[col]]
lo <- i4("规格组合", "全部", "标记比例下限"); up <- i4("规格组合", "全部", "标记比例上限"); nf <- i4("规格组合", "全部", "一定不标记") / i4("规格组合", "全部", "n"); ind <- i4("规格组合", "全部", "无法确定比例")
chk_str("1", "模块 M：确认队列的 71.1 / 52.1 / 19.1 与 28.9–47.9（正文、Table 2、Box S1、S11.1）", pairs(
  P("正文", M, sprintf("%s%% of confirmation-cohort cases were not flagged, but only %s%% were not flagged regardless of uncovered time; %s%% were indeterminate", f1(100 * (1 - lo)), f1(100 * nf), f1(100 * ind))),
  P("正文", M, sprintf("anywhere from %s%% to %s%%", f1(100 * lo), f1(100 * up))), P("Table 2", T2, sprintf("| %s–%s |", f1(100 * lo), f1(100 * up))), P("Table 2", T2, sprintf("| %s / ", f1(100 * ind))),
  P("Box S1", BOX, sprintf("(%s%%, %s%% and %s%%)", f1(100 * lo), f1(100 * nf), f1(100 * ind))),
  P("S11.1", S111, sprintf("| Specification combination | All | >15 | %s | %s | %s | %s | %s | %s | %s |", n_(i4("规格组合", "全部", "n")), n_(i4("规格组合", "全部", "一定标记")), n_(i4("规格组合", "全部", "一定不标记")), n_(i4("规格组合", "全部", "无法确定")), f3(ind), f3(lo), f3(up)))))
ie <- i4("f_eng_15_full", "动脉线", "无法确定比例"); is_ <- i4("f_spec_15_full", "动脉线", "无法确定比例")
chk_str("1", "模块 M：44.2 / 1.1（确认队列动脉线，规格时间窗、沿用 15 分钟，只改来源规则；正文与 S11.1）", pairs(
  P("正文", M, sprintf("left %s%% of arterial-line cases indeterminate, against %s%%", f1(100 * ie), f1(100 * is_))),
  P("S11.1", S111, sprintf("| f_eng_15_full | Arterial line | >15 | 534 | %s | %s | %s | %s |", n_(i4("f_eng_15_full", "动脉线", "一定标记")), n_(i4("f_eng_15_full", "动脉线", "一定不标记")), n_(i4("f_eng_15_full", "动脉线", "无法确定")), f3(ie))),
  P("S11.1", S111, sprintf("| f_spec_15_full | Arterial line | >15 | 534 | %s | %s | %s | %s |", n_(i4("f_spec_15_full", "动脉线", "一定标记")), n_(i4("f_spec_15_full", "动脉线", "一定不标记")), n_(i4("f_spec_15_full", "动脉线", "无法确定")), f3(is_)))))
# kappa
k1 <- sapply(c("C", "R0", "VDB"), function(p) { r <- rdc(sprintf("M_%s_item1.csv", p))[比较 == "引擎 >15 vs 规格 >15" & 子集 == "全部"]; r$kappa })
k2 <- sapply(c("C", "R0", "VDB"), function(p) { r <- rdc(sprintf("M_%s_item2.csv", p))[比较 == "规格全分辨率 vs 五分钟中位数（起点 0 分钟）"]; r$kappa })
FU <- fread(file.path("manuscript", "_supp_parts", "U33_full_exact.csv"), encoding = "UTF-8"); g2 <- function(p, col) FU[cohort == p & variant == "G2" & item == "item1" & comparison == "引擎 >15 vs 规格 >15" & subset == "动脉线"][[col]]
chk_str("1", "kappa：规格与引擎（摘要、正文、Table 2、S11.1）、聚合（Table 2）、2020 公开版伪差规则（正文、Box S1、S11.4）", pairs(
  P("摘要", M, sprintf("Specification and engine agreed (kappa %s–%s)", f3(min(k1)), f3(max(k1)))), P("正文", M, sprintf("agreed closely in all three cohorts (kappa %s–%s", f3(min(k1)), f3(max(k1)))),
  P("Table 2", T2, sprintf("| Kappa | %s | %s | %s |", f3(k1[["C"]]), f3(k1[["R0"]]), f3(k1[["VDB"]]))), P("Table 2", T2, sprintf("| Kappa (first window start) | %s | %s | %s |", f3(k2[["C"]]), f3(k2[["R0"]]), f3(k2[["VDB"]]))),
  P("正文", M, sprintf("to %s and %s (from %s and %s)", f3(g2("C", "kappa_var")), f3(g2("R0", "kappa_var")), f3(g2("C", "kappa_reg")), f3(g2("R0", "kappa_reg")))),
  P("Box S1", BOX, sprintf("kappa %s to %s in arterial-line cases", f3(g2("C", "kappa_reg")), f3(g2("C", "kappa_var")))),
  P("S11.4", S114, sprintf("| &nbsp;&nbsp;kappa | %s |", f3(g2("C", "kappa_reg")))), P("S11.4", S114, sprintf("%s [", f3(g2("C", "kappa_var"))))))
# Q3 的 OR
est <- rdc("C1_estimates.csv"); es <- function(h, c) est[hyp == h][[c]]; oc <- function(h) sprintf("%s (%s–%s)", f2(es(h, "or")), f2(es(h, "lo")), f2(es(h, "hi")))
U32U <- fread(file.path(LOCAL_DIR, "U32", "run1", "U32_unadjusted.csv"), encoding = "UTF-8"); u1 <- U32U[hyp == "CH1"]
chk_str("1", "Q3 的 OR（摘要、Results Q3、S10.2、S10.6）", pairs(
  P("摘要", M, sprintf("(odds ratio %s, 95%% CI %s–%s)", f2(es("CH1", "or")), f2(es("CH1", "lo")), f2(es("CH1", "hi")))), P("摘要", M, sprintf("(%s, %s–%s)", f2(es("CH3a", "or")), f2(es("CH3a", "lo")), f2(es("CH3a", "hi")))),
  P("摘要", M, sprintf("(P = %s)", f3(es("CH2", "p")))), P("Results Q3", M, sprintf("(OR %s, 95%% CI %s–%s; P < 0.001", f2(es("CH1", "or")), f2(es("CH1", "lo")), f2(es("CH1", "hi")))),
  P("Results Q3", M, sprintf("(O2: %s, %s–%s; P = %s)", f2(es("CH3a", "or")), f2(es("CH3a", "lo")), f2(es("CH3a", "hi")), f3(es("CH3a", "p")))),
  P("Results Q3", M, sprintf("(%s per 10 minutes, %s–%s; likelihood-ratio P = %s)", f2(es("CH2", "or")), f2(es("CH2", "lo")), f2(es("CH2", "hi")), f3(es("CH2", "p")))),
  P("Results Q3", M, sprintf("its exploratory estimate was %s", oc("CH3b"))), P("Results Q3", M, sprintf("(CH1 %s, %s–%s", f2(u1$or), f2(u1$lo), f2(u1$hi))),
  P("S10.2", S102, sprintf("| CH1 | %s |", oc("CH1"))), P("S10.2", S102, oc("CH3a")), P("S10.2", S102, oc("CH2")), P("S10.6", S106, sprintf("%s (%s–%s)", f2(u1$or), f2(u1$lo), f2(u1$hi)))))
# ========== 2. post hoc 标签 ==========
para_of <- function(cue) { i <- which(grepl(cue, ms, fixed = TRUE)); if (length(i) != 1) return(NA_character_); nosup(ms[i]) }
sent_of <- function(p, cue) { ss <- unlist(strsplit(p, "(?<=[.;])\\s+(?=[A-Z(])", perl = TRUE)); k <- which(grepl(cue, ss, fixed = TRUE)); if (length(k)) ss[k[1]] else NA_character_ }
PH <- list(c("U35（摘要 Methods）", "and post hoc in broader case pools"), c("U35（摘要 Results）", "In broader case pools (post hoc)"), c("U35（Results Q1）", "Post hoc, in broader case pools"),
           c("U35（Methods Q1）", "Post hoc, we repeated the six main implementations"), c("U33（Results Q1）", "the artefact rule of the 2020 public version"), c("U33（Methods Q1）", "post hoc applied those of the 2020 public version"),
           c("U30（Results Q1）", "82%–89% of the hypotensive minutes lost on aggregation"), c("U34（Results Q1）", "Indeterminate cases fell a median of"), c("U32（Results Q3）", "Unadjusted ORs were larger"),
           c("U29d（Results Q2）", "a fractional-random-weight bootstrap (one failure"), c("模块 L 事后队列（Results Q2）", "The pattern differed in the post hoc cohorts"),
           c("U35（Discussion）", "In the broader case pools these effects were smaller in MOVER"), c("U35（Discussion）", "database-wide in MOVER these were"),
           c("U30（Discussion）", "Most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg"), c("U34（Discussion，局限）", "in half of indeterminate cases all uncovered time followed the last reading"))
for (q in PH) { p <- para_of(q[2]); s <- if (is.na(p)) NA else sent_of(p, q[2])
  st <- if (is.na(s)) "FAIL" else if (grepl("post hoc", s, ignore.case = TRUE)) "PASS" else if (grepl("post hoc", p, ignore.case = TRUE)) "有疑问" else "FAIL"
  rec("2", sprintf("事后分析应标 post hoc：%s", q[1]), st, if (is.na(s)) sprintf("找不到「%s」", q[2]) else sprintf("%s：「%s」", c(PASS = "句中有 post hoc", 有疑问 = "句中没有，同段其他句有 post hoc（不一定指这一结果）", FAIL = "句中与同段都没有 post hoc")[[st]], substr(s, 1, 200))) }
RG <- list(c("CH1（Results Q3）", "CH1 was confirmed"), c("模块 M 第 1 项（Results Q1）", "The specification and the engine agreed closely in all three cohorts"),
           c("模块 M 第 2 项（Results Q1）", "In arterial-line cases, five-minute median aggregation lowered the flagged proportion at the first window start"),
           c("模块 L 主要对比（Results Q2）", "Patients reclassified between engine and specification lay mainly near the threshold"), c("模块 L 次要对比（Results Q2）", "The 65 arterial-line patients flagged at full resolution"),
           c("CH2、CH3a（Results Q3）", "Under Holm's procedure, CH3a was confirmed"))
for (q in RG) { p <- para_of(q[2]); s <- if (is.na(p)) NA else sent_of(p, q[2])
  rec("2", sprintf("登记分析不应标 post hoc：%s", q[1]), if (!is.na(s) && !grepl("post hoc", s, ignore.case = TRUE)) "PASS" else "FAIL", if (is.na(s)) "找不到" else substr(s, 1, 160)) }
# ========== 3. 残留 ==========
for (d in list(list("正文", ms), list("补充材料", sp), list("在线档案", ar))) { z <- d[[2]]; z <- z[!grepl("^[|] 20[0-9]{2}-[0-9]{2}-[0-9]{2} [|] \\[", z)]   # 偏离记录的条目标题（如「[U30: …]」）是内容，不是残留标记
  hits <- c(待定稿 = sum(grepl("待定稿", z, fixed = TRUE)), `[U3` = sum(grepl("[U3", z, fixed = TRUE)), `[CC` = sum(grepl("[CC", z, fixed = TRUE)), TODO = sum(grepl("TODO", z, fixed = TRUE)))
  rec("3", sprintf("%s：没有「待定稿」「[U3」「[CC」「TODO」", d[[1]]), if (all(hits == 0)) "PASS" else "FAIL", paste(sprintf("%s %d 行", names(hits), hits), collapse = "；")) }
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]"); KPNOTE <- "[首次投稿不要求，修回稿必须放在摘要正下方；先备好]"
phs <- unlist(regmatches(ms, gregexpr("\\[待[^]]*\\]", ms))); left <- gsub("\\[待[^]]*\\]", "", ms); left[ms == KPNOTE] <- ""
rec("3", "正文：中文只在作者占位与 Key Points 的说明行中", if (!any(grepl(HAN, left))) "PASS" else "FAIL", sprintf("占位 %d 处；Key Points 说明行 %d 行；占位之外含中文 %d 行", length(phs), sum(ms == KPNOTE), sum(grepl(HAN, left))))
oth <- phs[!startsWith(phs, "[待确认")]
rec("3", "正文：作者占位都是「[待确认…]」", if (length(oth)) "有疑问" else "PASS", if (length(oth)) sprintf("另有 %d 处其他写法的作者占位（r11 原有，照原样保留）：%s", length(oth), paste(sprintf("「%s」", substr(oth, 1, 40)), collapse = "；")) else "全部是「[待确认…]」")
rec("3", "补充材料与在线档案：没有中文", if (!any(grepl(HAN, c(sp, ar)))) "PASS" else "FAIL", sprintf("补充材料 %d 行、在线档案 %d 行含中文", sum(grepl(HAN, sp)), sum(grepl(HAN, ar))))
rec("3", "在线档案 A11：作者复核仍是占位（指令：不改）", if (any(grepl("^\\[AUTHOR: the authors' review of the decisions", ar))) "有疑问" else "FAIL", "A11 的「[AUTHOR: …]」占位照原样保留，待作者填写；投稿前须完成")
# ========== 4. 术语 ==========
first_occ <- function(sec, ph) { p <- sec_txt(ms, sec); i <- regexpr(ph, p, fixed = TRUE); if (i < 0) NA_character_ else substr(p, i, i + nchar(ph) + 45) }
for (sc in c("## Abstract", "## Introduction")) { f <- first_occ(sc, "time without a valid reading")
  ok <- !is.na(f) && grepl("^time without a valid reading under the (specified )?processing rules", f)
  rec("4", sprintf("「time without a valid reading」在%s中第一次出现时带有「under the (specified) processing rules」", sub("## ", "", sc)), if (ok) "PASS" else "FAIL", if (is.na(f)) "没有出现" else sprintf("第一次出现：「%s…」", f)) }
mg <- regmatches(M, gregexpr("(?i)monitoring gaps?", M, perl = TRUE))[[1]]
rec("4", "正文中不再出现「monitoring gaps」", if (length(mg)) "FAIL" else "PASS", sprintf("出现 %d 处", length(mg)))
ib <- regmatches(M, gregexpr(".{0,40}intervals? between (consecutive )?readings.{0,30}", M, perl = TRUE))[[1]]
rec("4", "「interval between readings」只用于相邻读数之间", if (all(grepl("longest interval between readings", ib))) "PASS" else "有疑问", if (length(ib)) paste(sprintf("「%s」", ib), collapse = "；") else "没有出现")
# ========== 5. U34、U35 实际使用的定义与分母 ==========
lm <- rl("R/U28_lib_m.R"); cst <- function(p) grepl(p, lm, fixed = TRUE)
ok5a <- any(cst("CARRY_ENG <- 15; CARRY_SPEC <- 5")) && any(cst("MAP_LO <- 20; MAP_HI <- 200")) && any(cst("FLAG_MIN <- 15")) && any(cst('gt_bound = fifelse(H > FLAG_MIN, "flag", fifelse(H + U <= FLAG_MIN, "noflag", "indet"))'))
rec("5", "冻结函数的常数与三种状态的定义（>15：H > 15 标记；H + U ≤ 15 不标记；其余无法判定）", if (ok5a) "PASS" else "FAIL", "R/U28_lib_m.R：沿用 引擎 15 / 规格 5 分钟；伪差 20–200；FLAG_MIN 15；gt_bound 的定义")
r34 <- rl("R/U34_run.R"); A34 <- rbindlist(lapply(c("R0", "C", "VDB"), function(p) fread(file.path(LOCAL_DIR, "U34", "run1", sprintf("U34_%s_A.csv", p)), encoding = "UTF-8")))
ok5b <- any(grepl('list("spec", "规格组合", "全部"', r34, fixed = TRUE)) && any(grepl('st <- x[[paste0(cb[[1]], "_gt_bound")]]', r34, fixed = TRUE)) && any(grepl('win <- m_win(m_windows(rd, tm), "spec")', r34, fixed = TRUE)) &&
        any(grepl("P <- m_points(rd, win, fl)$p", r34, fixed = TRUE)) && all(A34$无法判定 == A34$第4项无法确定) && identical(as.integer(A34[组合 == "规格组合" & 子集 == "全部"]$病例), c(730L, 1690L, 1363L))
rec("5", "U34：门槛 >15（登记的 gt_bound）、分母为规格时间窗有定义的病例（730、1,690、1,363，与第 4 项相同）、B 部分用规格时间窗与冻结的 m_points 读数", if (ok5b) "PASS" else "FAIL",
    sprintf("A 部分 15 行的无法判定人数都等于第 4 项；B 部分逐台重算的 U 等于登记 spec_U（运行中断言）"))
r35 <- rl("R/U35_run.R"); f35 <- rl("R/U35_finalize.R")
calls <- c('M2 <- m_run(rd, W, "eng", "eng", CARRY_ENG, "full", FALSE, FALSE)', 'M1 <- m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", FALSE, fl)', 'M3 <- m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", TRUE, fl)',
           'M4 <- m_run(rd2, W2, "spec", "spec", CARRY_SPEC, "full", FALSE, fl)', 'M5a <- if (length(art)) m_run(rd[LOG_ID %in% art], W[LOG_ID %in% art], "spec", "spec", CARRY_SPEC, 0L, FALSE, fl)', 'M6 <- m_run(rd, W, "spec", "spec", CARRY_ENG, "full", FALSE, fl)')
FL <- e35$FLOW
ok5c <- all(vapply(calls, function(cc) any(grepl(cc, r35, fixed = TRUE)), TRUE)) && any(grepl('ok <- b != "flag"', f35, fixed = TRUE)) && any(grepl("nospec2", f35, fixed = TRUE)) &&
        all(E$n == ifelse(E$db == "MOVER", tail(FL$MOVER$tab$cases, 1), tail(FL$VDB$tab$cases, 1))) && all(E$n == ifelse(E$db == "MOVER", 49956L, 3544L))
rec("5", "U35：六种实现方式的参数（时间窗、读数规则、来源规则、沿用、分辨率）、达标 = 未标记（H ≤ 15）、分母为第 2.3 节全部排除之后（MOVER 49,956；VitalDB 3,544）", if (ok5c) "PASS" else "FAIL",
    "R/U35_run.R 的六个 m_run 调用与计划第 3 节一致；R/U35_finalize.R 的分母为依次排除（含规格时间窗无定义与第 4 种读数下无定义）后的人数")
# ========== 6. 引用 ==========
rr <- which(ms == "## References"); refs <- ms[(rr + 1):length(ms)]; refn <- as.integer(sub("^([0-9]+)[.] .*$", "\\1", refs[grepl("^[0-9]+[.] ", refs)]))
body <- ms[seq_len(rr - 1)]; sups <- unlist(regmatches(body, gregexpr("<sup>[^<]*</sup>", body)))
expand <- function(s) { s <- gsub("<sup>|</sup>", "", s); unlist(lapply(strsplit(s, ",")[[1]], function(t) { t <- trimws(t); if (grepl("[–-]", t)) { a <- as.integer(strsplit(t, "[–-]")[[1]]); a[1]:a[2] } else as.integer(t) })) }
cited <- unlist(lapply(sups, expand)); firsts <- unique(cited)
rec("6", "参考文献 32 篇，编号 1–32", if (identical(refn, 1:32)) "PASS" else "FAIL", sprintf("参考文献表 %d 条", length(refn)))
rec("6", "正文按首次引用顺序编号，每篇都被引用", if (identical(firsts, 1:32)) "PASS" else "FAIL", sprintf("首次引用顺序：%s", paste(firsts, collapse = " ")))
W <- rl(file.path("output_safe", "U25g_ref_check.md")); wr <- W[grepl("^[|] (8|26|28) [|] https://", W)]
wok <- grepl("[|] 能 [|]$", wr)
rec("6", "新增 3 篇的网址（只读、各访问一次，output_safe/U25g_ref_check.md）", if (all(wok)) "PASS" else "有疑问", paste(sprintf("文献 %s：%s", sub("^[|] ([0-9]+) .*$", "\\1", wr), ifelse(wok, "能打开", "不能打开（照实记录；著录中没有网址，访问的是联邦公报的引文地址）")), collapse = "；"))
# ========== 7. 补充材料中的代码路径在公开代码包草稿中 ==========
DR <- "C:/mover/public_release_draft"; pr <- unique(unlist(regmatches(sp, gregexpr("public code repository: `?[A-Za-z0-9_./-]+", sp))))
pp <- sub("[.:]$", "", sub("^public code repository: `?", "", pr)); pp <- sub("(:[0-9][0-9,–-]*)$", "", pp)
ex <- file.exists(file.path(DR, pp)) & file.exists(file.path(DR, "README_draft.md"))
rec("7", "补充材料中写成「public code repository: <path>」的文件都在公开代码包草稿中", if (all(ex)) "PASS" else "FAIL", sprintf("路径 %d 个；草稿中存在 %d 个%s", length(pp), sum(ex), if (any(!ex)) paste0("；不存在：", paste(pp[!ex], collapse = "、")) else ""))
# ---------- 报告 ----------
R <- rbindlist(RES); ok <- !any(R$status == "FAIL")
L <- c("# U25g 最终一致性检查（V8g；指令第 4 节）", "", sprintf("生成时间：%s。脚本 `R/U25g_consistency.R`。只读文本、汇总表与代码，不改任何稿件文字。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       "| 项 | 检查 | 结果 | 说明 |", "|---|---|---|---|", sprintf("| %s | %s | %s | %s |", R$item, R$what, ifelse(R$status == "PASS", "PASS", paste0("**", R$status, "**")), gsub("\\|", "/", R$detail)), "",
       sprintf("合计：%d 项；PASS %d；FAIL %d；有疑问 %d", nrow(R), sum(R$status == "PASS"), sum(R$status == "FAIL"), sum(R$status == "有疑问")), "", sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
       "被核对文件：", sprintf("MD5 %s %s", unname(tools::md5sum(c(MSF, SPF, ARF))), c(MSF, SPF, ARF)))
writeLines(L, file.path("output_safe", "U25g_consistency.md"), useBytes = TRUE)
cat(sprintf("consistency: %d checks; PASS %d; FAIL %d; query %d\n", nrow(R), sum(R$status == "PASS"), sum(R$status == "FAIL"), sum(R$status == "有疑问")))
