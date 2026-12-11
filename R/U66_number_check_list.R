# ---------- U66（R25 指令第 6 步与补充 02 第 3 条）：V8c 清单补到 v16（r25b）（R/U66_number_check.R 把本文件插入到 U64 清单之后、「运行核对」之前；原清单不改） ----------
# 按 U64 为止的清单先在 v16 上跑一次（16:33，manuscript/_v16_build/U66_v8c_firstrun_without_list.txt）：14 条预期文字因 r25b 改写句子而找不到，77 个数字没有对应，都在 r25b 改写的句子中
#   （结果开头一句 R2、结果 Q1 R1、结果 Q2 两段 Q2a/Q2b、结果 Q3 R3、讨论 D2a、D2c、D4）。
# 原则同 U48–U64：数字的定义、来源与算法不变，只把预期文字换成 v16 的句子（新 id 以 _r25 结尾）；删去的数字（488 vs 516、主要对比的 OR 之比 1.11、确认队列失去标记组的 3 分钟与 5 分钟等）不再需要锚。
#   r25b 新出现的数字照 R25_修改记录「新出现的数字与来源」与补充 02 第 3 条：
#   46、18、31：S12.1 主要对比中两个「只被一种规则标记」组人数之和（L_<队列>_primary_describe.csv）；24.8 / 25.1、26.3 / 24.8：S12.1 标准化风险（L_<R0|VDB>_primary_adjusted.csv）；
#   17–21：S12.1 次要对比中失去标记组的全分辨率分钟中位数（L_<队列>_secondary_describe.csv）；1.18（0.78–1.72）、1.21（0.98–1.49）：S12.1 次要对比 OR 之比（L_<R0|VDB>_secondary_flag_or.csv）；
#   49%、12%：S11.9i（U65 精确数版）发现队列胰腺手术：明确超标 130/265；未被标记 = 无法判定与明确未超标合计（16+38）/（134+331）= 11.6%，推得的数字；
#   0.99–1.13：S10.3 中排除 33 人后的 CH2 一行（C1_excl33.csv｜CH2｜lo、hi）；<11：Table 1 院内死亡（derived_local/U32/run1/U32_los.csv｜C｜deaths，同 V8d 的 T1j；O1 含全部院内死亡）；3–5：ASA 分级（文字）。
#   讨论 D4 中的 0.036、0.071 与 33 是结果 Q3 已有的数，照 r3_ch2 与 r3_33 的出处
DROP25 <- c("res_o", "r2_risk", "r2_488", "r2_or", "r2_sec", "r3_33b", "r2_or3_18", "r2_orsec20", "r2_65b22", "r2_v52_22", "r2_frw22", "d_all22", "d_u35_22", "r1_snap_r23")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP25 %in% ids), !any(grepl("_r25$", ids))); CK <- CK[!ids %in% DROP25]
# 结果：开头一段（R2）
L32 <- fread(file.path(LOCAL_DIR, "U32", "run1", "U32_los.csv"), encoding = "UTF-8"); d32 <- L32[cohort == "C"]; stopifnot(nrow(d32) == 1, d32$n == es("CH1", "n"), d32$deaths <= oc("CH1")[1])
add("res_o_r25", "res", sprintf("O1 occurred in %d patients (%s%%; %d were in-hospital deaths), O2 in %d of %s survivors (%s%%), O3 in %d (%s%%) and O4 in %d (%s%%)", oc("CH1")[1], f1(100 * oc("CH1")[1] / oc("CH1")[2]), d32$deaths,
    oc("CH3a")[1], n_(oc("CH3a")[2]), f1(100 * oc("CH3a")[1] / oc("CH3a")[2]), oc("CH3b")[1], f1(100 * oc("CH3b")[1] / oc("CH3b")[2]), oc("O4")[1], f1(100 * oc("O4")[1] / oc("O4")[2])),
    "C1_estimates.csv｜CH1、CH3a、CH3b、O4｜events / n（同原 res_o）；院内死亡 = derived_local/U32/run1/U32_los.csv｜C｜deaths（Table 1 的 In-hospital deaths，同 V8d 的 T1j；O1 含全部院内死亡）")
# 结果 Q1（R1）
add("r1_snap_r25", "r1", sprintf("lowered the flagged proportion in arterial-line cases much less than aggregation (by %s–%s points; Supplementary Material S11)", f1(min(snp)), f1(max(snp))),
    "U30（U42 更正后，J5）｜D-b 五分钟取点（>15）｜net difference in flagged proportion 的点估计（取负号，最小–最大；同原 r1_snap_r23 与 abs_snap_r23）")
cons("r1_snap5_r25", "r1", "keeping one reading every 5 minutes", "5 minutes")                                                    # 同原 r1_snap_r23 句首的定义（每 5 分钟取一个读数）
# 结果 Q2 第 1 段（Q2a）
P3Q <- c("C", "R0", "VDB")
nld <- function(p, k, g) { d <- LD(p, k); if (any(d$grp == g)) d[grp == g]$n else 0L }
n1r <- vapply(P3Q, function(p) nld(p, "primary", "只在参照规则下标记") + nld(p, "primary", "只在比较规则下标记"), 0L)
add("r2_n_r25", "r2", sprintf("lay mainly near the threshold and were too few for risk estimation (%d, %d and %d patients)", n1r[["C"]], n1r[["R0"]], n1r[["VDB"]]),
    "L_<C|R0|VDB>_primary_describe.csv｜只在参照规则下标记 + 只在比较规则下标记｜n（S12.1 主要对比；补充材料 S12.0a）")
sr <- function(p, g) f1(pp(la(p, "primary", g, "标准化风险")))
add("r2_risk_r25", "r2", sprintf("standardized risks were %s%% and %s%% in the confirmation cohort, %s%% and %s%% in the discovery cohort, and %s%% and %s%% in VitalDB",
    sr("C", "一致标记"), sr("C", "一致未标记"), sr("R0", "一致标记"), sr("R0", "一致未标记"), sr("VDB", "一致标记"), sr("VDB", "一致未标记")),
    "L_<C|R0|VDB>_primary_adjusted.csv｜一致标记、一致未标记｜标准化风险（同原 r2_risk；S12.1）")
orp <- function(p) { o <- LO(p, "primary"); sprintf("%s (%s–%s)", f2(o$OR_参照), f2(o$OR_参照_lo), f2(o$OR_参照_hi)) }
add("r2_or_r25", "r2", sprintf("The OR of O1 for the engine's flag was %s, %s and %s, respectively", orp("C"), orp("R0"), orp("VDB")),
    "L_<C|R0|VDB>_primary_flag_or.csv｜OR_参照、OR_参照_lo、OR_参照_hi（参照 = 引擎组合；同原 r2_or3_18 与 abs_or）")
# 结果 Q2 第 2 段（Q2b）
m17 <- vapply(P3Q, function(p) med_of(p, G0, C65), 0)
add("r2_min_r25", "r2", sprintf("(median %s–%s minutes below 65 mmHg at full resolution)", fmin(min(m17)), fmin(max(m17))),
    "L_<C|R0|VDB>_secondary_describe.csv｜只在参照规则下标记｜<65 分钟（参照规则）的中位数（最小–最大；同原 r2_65b22 的 20 分钟）")
s2 <- function(p, g, col) la(p, "secondary", g, col)
add("r2_sec_r25", "r2", sprintf("Their standardized risk was %s%% (%s–%s%%; %d patients) in the confirmation cohort, nearer that of concordantly flagged (%s%%) than unflagged patients (%s%%), and %s%% (%s–%s%%; %d patients) in VitalDB, below both (%s%% and %s%%)",
    f1(pp(s2("C", G0, "标准化风险"))), f1(pp(s2("C", G0, "lo"))), f1(pp(s2("C", G0, "hi"))), s2("C", G0, "n"), f1(pp(s2("C", GF, "标准化风险"))), f1(pp(s2("C", GN, "标准化风险"))),
    f1(pp(s2("VDB", G0, "标准化风险"))), f1(pp(s2("VDB", G0, "lo"))), f1(pp(s2("VDB", G0, "hi"))), s2("VDB", G0, "n"), f1(pp(s2("VDB", GF, "标准化风险"))), f1(pp(s2("VDB", GN, "标准化风险")))),
    "L_<C|VDB>_secondary_adjusted.csv｜只在参照规则下标记、一致标记、一致未标记｜标准化风险、lo、hi、n（同原 r2_sec 与 r2_v52_22）")
stopifnot(is.na(s2("R0", G0, "标准化风险")), s2("R0", G0, "n") < 40 || s2("R0", G0, "事件") < 10)                              # 发现队列失去标记的组未达报告门槛（未估计）
add("r2_r0_r25", "r2", sprintf("the %d discovery-cohort patients (%d events) were too few", s2("R0", G0, "n"), s2("R0", G0, "事件")), "L_R0_secondary_adjusted.csv｜只在参照规则下标记｜n、事件（标准化风险未估计：少于 40 人且少于 10 个事件）")
ors <- function(p) { o <- LO(p, "secondary"); sprintf("%s (%s–%s)", f2(o$OR_比), f2(o$OR_比_lo), f2(o$OR_比_hi)) }
add("r2_ratio_r25", "r2", sprintf("The ratio of the aggregated to the full-resolution flag's OR was %s in the confirmation cohort, %s in the discovery cohort and %s in VitalDB", ors("C"), ors("R0"), ors("VDB")),
    "L_<C|R0|VDB>_secondary_flag_or.csv｜OR_比、OR_比_lo、OR_比_hi（比较 / 参照 = 聚合 / 全分辨率；同原 r2_orsec20）")
add("r2_frw_r25", "r2", sprintf("In VitalDB, %d of 2,000 resamples failed; post hoc resampling that kept every patient moved limits by at most %s points", nf29, f1(max(dA6))),
    "U29d：U29d_results_exact_d3fix.md｜VitalDB, secondary contrast｜Registered 一列的 failures；A minus registered 的最大绝对值；2,000 = 方案的自助法次数（同原 r2_frw22）")
# 结果 Q3（R3）
x33 <- e33[hyp == "CH2"]; stopifnot(nrow(x33) == 1)
add("r3_33b_r25", "r3", sprintf("after excluding the %d screened patients, the estimate was %s (%s–%s) and P was %s", es("CH1", "n") - n33, f2(x33$or), f2(x33$lo), f2(x33$hi), f3(x33$p)),
    "C1_excl33.csv｜CH2｜or、lo、hi、p（S10.3 排除 33 人后的 CH2 一行 1.060（0.992–1.133））；33 = C1_estimates.csv CH1 n − C1_excl33.csv CH1 n（同原 r3_33b）")
add("r3_005_r25", "r3", "above the threshold of 0.05", "方案 §4：Holm，家族 α = 0.05；CH2 的 P 在 Holm 第二步与 0.05 比（同 r3_holm18 的出处）", "derived")
# 讨论（D2a、D2c、D4）
add("d_all_r25", "disc", sprintf("aggregation and the other source order lowered the flagged proportion by %s–%s and %s–%s percentage points in the same cases", f1(min(allc)), f1(max(allc)), f1(min(-ord)), f1(max(-ord))),
    "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例；来源顺序同 abs_order（同原 d_all22）", "derived")
add("d_u35_r25", "disc", sprintf("implementations differed from the specification by up to %s points in MOVER and %s in VitalDB, and the databases by %s–%s points across implementations",
    f1(100 * max(abs(dM$diff))), f1(100 * max(abs(dV$diff))), f1(100 * min(B35$diff)), f1(100 * max(B35$diff))), paste(SRC35, "｜第 2–6 种 diff 的最大绝对值；BTW 的 diff（MOVER 减 VitalDB，最小–最大；同原 d_u35_22）"))
S119 <- readLines(file.path("manuscript", "_supp_parts", "U65_results_exact.md"), encoding = "UTF-8", warn = FALSE); i9 <- which(startsWith(S119, "**Table S11.9i.** Discovery cohort (MOVER):")); stopifnot(length(i9) == 1)
h9 <- S119[i9 + 2]; g9 <- as.integer(regmatches(h9, regexec("Flagged \\(n = ([0-9]+)\\) \\| Indeterminate \\(n = ([0-9]+)\\) \\| Not flagged \\(n = ([0-9]+)\\)", h9))[[1]][-1]); stopifnot(length(g9) == 3)
j9 <- i9 + 2L; stopifnot(startsWith(S119[j9], "| Characteristic |")); while (j9 + 1L <= length(S119) && startsWith(S119[j9 + 1L], "|")) j9 <- j9 + 1L; r9 <- S119[(i9 + 2L):j9]; r9 <- r9[startsWith(r9, "| Procedure group: Pancreatic |")]; stopifnot(length(r9) == 1)
c9 <- as.integer(sub(" .*$", "", trimws(strsplit(r9, "|", fixed = TRUE)[[1]])[3:5])); stopifnot(!anyNA(c9), all(c9 <= g9))
add("d_pan_r25", "disc", sprintf("(pancreatic resections: %s%% of flagged and %s%% of unflagged discovery-cohort patients; Supplementary Material S11)", f0(100 * c9[1] / g9[1]), f0(100 * (c9[2] + c9[3]) / (g9[2] + g9[3]))),
    sprintf("U65：manuscript/_supp_parts/U65_results_exact.md（补充材料 S11.9i）｜Procedure group: Pancreatic｜明确超标 %d / %d；未被标记 = 无法判定与明确未超标合计（%d + %d）/（%d + %d）（推得的数字）", c9[1], g9[1], c9[2], c9[3], g9[2], g9[3]), "derived")
add("d_asa_r25", "disc", "ASA class 3–5 was commonest in the discovery cohort and rarest in VitalDB", "ASA 分级 3–5（类别名称，文字；R25_修改记录「3–5 | ASA 分级（文字）」）", "label")
add("d_ch2_r25", "disc", sprintf("Minutes added limited information to the flag (CH2 P = %s; %s without %d screened patients)", f3(es("CH2", "p")), f3(x33$p), es("CH1", "n") - n33),
    "C1_estimates.csv｜CH2｜p（同 r3_ch2）；C1_excl33.csv｜CH2｜p；33 = C1_estimates.csv CH1 n − C1_excl33.csv CH1 n（同 r3_33b_r25；结果 Q3）")
# 记录：新 id 与被替换的原 id
writeLines(c("新 id\t节\t预期文字", vapply(Filter(function(k) grepl("_r25$", k$id), CK), function(k) paste(k$id, k$sec, k$phrase, sep = "\t"), ""), "", paste("删去的原 id：", paste(DROP25, collapse = "、"))), file.path("manuscript", "_v16_build", "U66_v8c_anchor.txt"), useBytes = TRUE)
