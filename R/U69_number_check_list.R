# ---------- U69（R26 指令第 7 步与补充 01）：V8c 清单补到 v17（r26b）（R/U69_number_check.R 把本文件插入到 U66 清单之后、「运行核对」之前；原清单不改） ----------
# 按 U66 为止的清单先在 v17 上跑一次（22:51，manuscript/_v17_build/U69_v8c_firstrun_without_list.txt）：12 条预期文字因 r26b 改写句子而找不到，63 个数字没有对应，都在 r26b 改写的句子中
#   （摘要 AR、方法 MD、结果 G1、D1、G2、G3，讨论 DD），或在补充 01 第 7 节改写的 Box S1 中。
# 原则同 U48–U66：数字的定义、来源与算法不变，只把预期文字换成 v17 的句子（新 id 以 _r26 结尾）；删去的数字（<11 of 423 events、24.8% of MOVER patients、databases by 3.1–8.7 等）不再需要锚。
#   r26b 新出现的数字照 R26_修改记录「新出现的数字与来源」：73.8%：48/65（S11.9a 与 U30，推得）；172、2,010、8.6%，57、823、6.9%：S11.10c；1.5、0.6：S11.10 的分母说明（E3）；
#   34.1%：Table 1（577 / 1,690）；1.07、1.06：S10.2、S10.3；补充 01：17%–21%（结果 D1）与 17.0%、16.8%、21.0%（Box S1）：S11.9d ≥0.90 一层；3.07、8.75：S11.6 的表（U35 两库之差，取两位）
DROP26 <- c("m2_asa35", "b3_agg", "b3_db", "m1_u35pat18", "d_death18", "d_ev18", "r1_u30b21", "d_ind22", "abs_ch2_r23", "r2_sec_r25", "d_u35_r25", "d_ch2_r25", "d_asa_r25")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP26 %in% ids), !any(grepl("_r26$", ids))); CK <- CK[!ids %in% DROP26]
x33 <- e33[hyp == "CH2"]; stopifnot(nrow(x33) == 1)
# 摘要
add("abs_ch2_r26", "abs", sprintf("(P = %s; %s excluding %d screened patients)", f3(es("CH2", "p")), f3(x33$p), es("CH1", "n") - n33),
    "C1_estimates.csv｜CH2｜p；C1_excl33.csv｜CH2｜p；33 = C1_estimates.csv CH1 n − C1_excl33.csv CH1 n（同原 abs_ch2_r23）")
add("abs_rng_r26", "abs", sprintf("among all cohort cases, the changes (%s–%s percentage points)", f1(min(c(allc, -ord))), f1(max(c(allc, -ord)))),
    "推算：聚合与来源顺序两种改变的合并范围（最小–最大）；M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例与来源顺序（同 d_all22 的 allc、ord）", "derived")
# 方法（MD）
cons("m2_boot_r26", "m2", "with 2,000-resample bootstrap CIs", "2,000-resample bootstrap CIs")
cons("m3_45_r26", "m3", "a hypothesis with fewer than 45 events was skipped", "fewer than 45 events")
# 结果 Q1（G1、D1、G2）
add("r1_g1_r26", "r1", sprintf("Of the %d confirmation-cohort cases that lost the flag after aggregation, %d (%s%%) were indeterminate", fi + fn_, fi, f1(100 * fi / (fi + fn_))),
    "U30：U30_results_exact.md 表 A（人群 C，>15）｜肯定标记 → 无法判定、肯定标记 → 肯定不标记（同原 r1_u30b21）；73.8% = 48/65（推得；R26_修改记录）", "derived")
S65 <- readLines(file.path("manuscript", "_supp_parts", "U65_results_exact.md"), encoding = "UTF-8", warn = FALSE); i9d <- which(startsWith(S65, "**Table S11.9d.** ")); stopifnot(length(i9d) == 1)
r9d <- S65[seq_along(S65) > i9d & grepl("^\\|  \\| \\[0\\.90, 1\\.00\\] \\| ", S65)][1:3]; nd9 <- regmatches(r9d, regexpr("[0-9,]+/[0-9,]+ \\(", r9d)); stopifnot(length(nd9) == 3)
q9 <- vapply(strsplit(sub(" \\($", "", nd9), "/"), function(z) 100 * as.numeric(gsub(",", "", z[1])) / as.numeric(gsub(",", "", z[2])), 0)
add("r1_d1_r26", "r1", sprintf("Across cohorts, %s%%–%s%% of cases with ≥90%% coverage under the engine rules were indeterminate", f0(min(q9)), f0(max(q9))),
    sprintf("U65：manuscript/_supp_parts/U65_results_exact.md（补充材料 S11.9d）｜[0.90, 1.00] 一层｜Indeterminate n/N（%s；最小–最大取整；90 = 覆盖率分层的下界 0.90，U65 计划）", paste(sub(" \\($", "", nd9), collapse = "、")), "derived")
S67 <- readLines(file.path("manuscript", "_supp_parts", "U67_results_exact.md"), encoding = "UTF-8", warn = FALSE); i10c <- which(startsWith(S67, "**Table S11.10c.** ")); stopifnot(length(i10c) == 1)
rc <- S67[(i10c + 4):(i10c + 12)]; cl <- function(r, j) trimws(strsplit(r, "|", fixed = TRUE)[[1]][j + 1]); nm0 <- function(s) as.numeric(gsub(",", "", sub(" .*$", "", s)))
tot <- rc[c(3, 6)]; adq <- rc[c(1, 4)]; stopifnot(vapply(tot, cl, "", 2) == "Total", vapply(adq, cl, "", 2) == "Adequate data")
ncN <- nm0(vapply(tot, cl, "", 7)); nT <- nm0(vapply(tot, cl, "", 3)); iT <- nm0(vapply(tot, cl, "", 5)); iA <- nm0(vapply(adq, cl, "", 5)); nA <- nm0(vapply(adq, cl, "", 3))
dpp <- 100 * iT / (nT - ncN) - 100 * iA / nA
add("r1_g2_r26", "r1", sprintf("In the two MOVER cohorts, %s of %s (%s%%) and %s of %s (%s%%) operations at the blood-pressure selection step were not computable", n_(ncN[1]), n_(nT[1]), f1(100 * ncN[1] / nT[1]), n_(ncN[2]), n_(nT[2]), f1(100 * ncN[2] / nT[2])),
    "U67：manuscript/_supp_parts/U67_results_exact.md（补充材料 S11.10c）｜Total 行｜Not computable、n（确认队列、发现队列）")
add("r1_g2b_r26", "r1", sprintf("would have raised the indeterminate proportion by %s and %s percentage points", f1(dpp[1]), f1(dpp[2])),
    "推算：S11.10c｜Total 行 Indeterminate /（n − Not computable）减 Adequate data 行 Indeterminate / n（补充材料 S11.10 的分母说明 E3：20.46 − 18.92、18.67 − 18.07）", "derived")
# 结果 Q2（G3）
s2 <- function(p, g, col) la(p, "secondary", g, col)
add("r2_sec_r26", "r2", sprintf("The standardized risk of O1 for the group that lost the flag (%d patients, including %d whose classifications became indeterminate) was %s%% (%s–%s%%) in the confirmation cohort, nearer that of concordantly flagged (%s%%) than unflagged patients (%s%%), and %s%% (%s–%s%%; %d patients) in VitalDB, below both (%s%% and %s%%)",
    s2("C", G0, "n"), fi, f1(pp(s2("C", G0, "标准化风险"))), f1(pp(s2("C", G0, "lo"))), f1(pp(s2("C", G0, "hi"))), f1(pp(s2("C", GF, "标准化风险"))), f1(pp(s2("C", GN, "标准化风险"))),
    f1(pp(s2("VDB", G0, "标准化风险"))), f1(pp(s2("VDB", G0, "lo"))), f1(pp(s2("VDB", G0, "hi"))), s2("VDB", G0, "n"), f1(pp(s2("VDB", GF, "标准化风险"))), f1(pp(s2("VDB", GN, "标准化风险")))),
    "L_<C|VDB>_secondary_adjusted.csv｜只在参照规则下标记、一致标记、一致未标记｜标准化风险、lo、hi、n（同原 r2_sec_r25）；48 = U30 表 A（人群 C）肯定标记 → 无法判定（同 r1_g1_r26）")
stopifnot(s2("C", G0, "n") == fi + fn_)                                                            # 失去标记的组 65 人 = U30 的 48 + 17
# 讨论（DD）
add("d_u35_r26", "disc", sprintf("implementations differed from the specification by up to %s points in MOVER and %s in VitalDB", f1(100 * max(abs(dM$diff))), f1(100 * max(abs(dV$diff)))),
    paste(SRC35, "｜第 2–6 种 diff 的最大绝对值（同原 d_u35_r25 的前半句）"))
M17 <- readLines(file.path("manuscript", "manuscript_v17.md"), encoding = "UTF-8", warn = FALSE); kg <- which(startsWith(M17, "|   Gastrointestinal | ")); stopifnot(length(kg) == 1)
gG <- nm0(trimws(strsplit(M17[kg], "|", fixed = TRUE)[[1]][3])); stopifnot(gG == 577)
add("d_gi_r26", "disc", sprintf("gastrointestinal operations made up %s%% of the confirmation cohort", f1(100 * gG / es("CH1", "n"))),
    "Table 1｜Procedure group: Gastrointestinal（确认队列 577）/ C1_estimates.csv CH1 n（1,690；R26_修改记录：表 1 577/1,690）", "derived")
cons("d_snap5_r26", "disc", "keeping one reading every 5 minutes changed the flagged proportion far less", "5 minutes")
lab("d_asa_r26", "disc", "ASA class 3–5 was commonest in the discovery cohort, where the flag's association was weakest, and rarest in VitalDB")
add("d_ch2_r26", "disc", sprintf("Minutes added limited information to the flag (CH2 OR %s, P = %s; %s, P = %s without %d screened patients)", f2(es("CH2", "or")), f3(es("CH2", "p")), f2(x33$or), f3(x33$p), es("CH1", "n") - n33),
    "C1_estimates.csv｜CH2｜or、p（S10.2）；C1_excl33.csv｜CH2｜or、p（S10.3）；33 = C1_estimates.csv CH1 n − C1_excl33.csv CH1 n（同原 d_ch2_r25；R26_修改记录：1.07、1.06）")
add("d_ev_r26", "disc", sprintf("(E-values for the OR per 10 minutes %s for O1 and %s for O2)", f2(ev[outcome == "O1"]$e_point), f2(ev[outcome == "O2"]$e_point)),
    "C1_evalues.csv｜O1、O2｜e_point（同原 d_ev18 的前半句；置信限一句已删去）")
# Box S1（补充 01 第 7 节）
add("b3_agg_r26", "box", sprintf("Of %s confirmation-cohort arterial-line cases that lost the flag on aggregation, %s (%s%%) became indeterminate", fi + fn, fi, f1(100 * fi / (fi + fn))),
    "U30（U42 更正后，J5）｜A｜确认队列｜一定标记 → 无法确定、一定标记 → 一定不标记 之和（同原 b3_agg）；73.8% = 48/65（推得）", "derived")
add("b3_db_r26", "box", sprintf("The difference between the two databases ranged from %s to %s points with the implementation alone", f2(100 * min(B35$diff)), f2(100 * max(B35$diff))), paste(SRC35, "｜MOVER − VitalDB 的达标率之差（最小–最大，取两位，与 S11.6 的表一致；同原 b3_db）"))
add("b3_cov_r26", "box", sprintf("%s%%, %s%% and %s%% of cases with ≥90%% coverage under the engine rules were indeterminate under the specification approximation in the confirmation, discovery and VitalDB cohorts", f1(q9[1]), f1(q9[2]), f1(q9[3])),
    sprintf("U65：补充材料 S11.9d｜[0.90, 1.00] 一层｜Indeterminate n/N（%s）", paste(sub(" \\($", "", nd9), collapse = "、")))
add("b3_nc_r26", "box", sprintf("In the two MOVER cohorts, %s of %s (%s%%) and %s of %s (%s%%) operations at the blood-pressure selection step were not computable; counting the computable excluded operations would have raised the indeterminate proportion by %s and %s percentage points",
    n_(ncN[1]), n_(nT[1]), f1(100 * ncN[1] / nT[1]), n_(ncN[2]), n_(nT[2]), f1(100 * ncN[2] / nT[2]), f1(dpp[1]), f1(dpp[2])),
    "U67：补充材料 S11.10c｜Total、Adequate data 行（同 r1_g2_r26、r1_g2b_r26；1.5、0.6 为推得的数，补充材料 S11.10 的分母说明 E3）", "derived")
# 记录：新 id 与被替换的原 id
writeLines(c("新 id\t节\t预期文字", vapply(Filter(function(k) grepl("_r26$", k$id), CK), function(k) paste(k$id, k$sec, k$phrase, sep = "\t"), ""), "", paste("删去的原 id：", paste(DROP26, collapse = "、"))), file.path("manuscript", "_v17_build", "U69_v8c_anchor.txt"), useBytes = TRUE)
