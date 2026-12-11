# ---------- U50（R20，J4 第 4 条）：V8c 清单补到 r20（R/U50_number_check.R 把本文件插入到 U49 清单之后、「运行核对」之前；原清单不改） ----------
# r20 重写了五节的措辞。原则同 U48：数字的定义、来源与算法不变，只把预期文字换成 r20 的句子（新 id 以 20 结尾）；
# J4 删去的两处数字：「2.1–3.1」伪差规则一句（r1_pub18，删去）；「29.7% / 51.5%」引擎不可判定一句在 r19 正文中已没有（只在表 2；其核对项 r1_eng11 已由 U48 删去），没有要删的项
DROP20 <- c("r1_ord", "r2_orsec8", "r1_u30a", "r1_u30b", "abs_snap18", "m1_pub18", "r1_snap18", "r1_pub18", "r1_cf18", "r2_65b18", "d_all18", "d_u35_18", "d_ind18", "r2_frw19", "d_p4p18", "data_10_50")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP20 %in% ids)); CK <- CK[!ids %in% DROP20]
# 摘要
add("abs_snap20", "abs", sprintf("whereas keeping one reading every 5 minutes lowered it by %s–%s points (post hoc)", f1(min(snp)), f1(max(snp))),
    "U30（U42 更正后，J5）｜D-b 五分钟取点（>15）｜net difference in flagged proportion 的点估计（取负号，最小–最大）；5 分钟取自该节的定义（同原 abs_snap18）")
# 方法
cons("data_10_50_20", "data", "fewer than 10 readings, or coverage below 50%", c("10", "50%"))
add("m1_pub20", "m1", "post hoc we applied those of the 2020 public version", "protocol/external/SOURCES.md｜封面：Version 2020（文献 20；同原 m1_pub18）", "date")
lk50 <- readLines("renv.lock", encoding = "UTF-8", warn = FALSE); kr50 <- which(trimws(lk50) == "\"R\": {"); stopifnot(length(kr50) == 1)
RV50 <- sub("^.*\"Version\": \"([0-9.]+)\".*$", "\\1", lk50[kr50 + 1])
add("m3_rver20", "m3", sprintf("Analyses used R %s.", RV50), "renv.lock｜\"R\": Version（J4 第 2 条；补充材料 S2.5 同）", "citation")
# 结果 Q1
add("r1_snap20", "r1", sprintf("keeping one reading every 5 minutes instead (post hoc) changed the flagged proportion by %s points in the confirmation cohort (95%% CI %s), %s in the discovery cohort and %s in VitalDB",
    umin(sub(" .*$", "", SN[["C"]])), umin(sub("^[^(]*\\((.*)\\)$", "\\1", SN[["C"]])), umin(SN[["R0"]]), umin(SN[["VDB"]])),
    "U30（U42 更正后，J5）｜D-b 五分钟取点（>15）｜net difference in flagged proportion, percentage points (95% CI)，三个队列（同原 r1_snap18）")
add("r1_u30a20", "r1", sprintf("%s%%–%s%% of the hypotensive minutes lost on aggregation fell in valid windows", f0(min(b1p)), f0(max(b1p))), "U30：manuscript/_supp_parts/U30_results_exact.md｜b1 占「B → 非 B」分钟的比例（三个队列，取整后最小–最大；同原 r1_u30a）")
add("r1_u30b20", "r1", sprintf("Of the %d confirmation-cohort cases that lost the flag, %d became indeterminate rather than not flagged", fi + fn_, fi), "U30：U30_results_exact.md 表 A（人群 C，>15）｜肯定标记 → 无法判定、肯定标记 → 肯定不标记（同原 r1_u30b）")
add("r1_ord20", "r1", sprintf("flagged %s points fewer than combining them first in the confirmation cohort (%s–%s across cohorts), and %s points fewer", f1(-ord[["C"]]), f1(min(-ord)), f1(max(-ord)), f1(separt)),
    "推算：M_<R0|C|VDB>_item1.csv｜(先各自沿用的 comp_flag − 规格的 comp_flag) / n；C 的动脉线同理（同原 r1_ord）", "derived")
add("r1_cf20", "r1", sprintf("A 15-minute instead of a 5-minute carry-forward limit changed the flagged proportion by less than %s point but cut the indeterminate share from %s%% to %s%% in MOVER and from %s%% to %s%% in VitalDB",
    if (max(abs(dfl)) < 1) "1" else "（不成立）", f1(sh35("MOVER", "m1", "indet")), f1(sh35("MOVER", "m6", "indet")), f1(sh35("VDB", "m1", "indet")), f1(sh35("VDB", "m6", "indet"))),
    paste(SRC35, "｜第 1、6 种：indet / n；flag / n 之差的绝对值 <1 个百分点（同原 r1_cf18）"), "derived")
# 结果 Q2
add("r2_65b20", "r2", sprintf("the %d arterial-line patients flagged at full resolution but not after aggregation had a median of %s minutes below 65 mmHg at full resolution (%s below 55 mmHg; longest episode %s minutes), between the concordantly unflagged (%s minutes) and flagged (%s minutes)",
    i2s("C", "flag_to_not"), fmin(med_of("C", G0, C65)), fmin(med_of("C", G0, C55)), fmin(med_of("C", G0, CEP)), fmin(med_of("C", GN, C65)), fmin(med_of("C", GF, C65))),
    "M_C_item2.csv｜起点 0｜flag_to_not；L_C_secondary_describe.csv｜三组的 <65、<55 分钟与最长发作（参照规则）的中位数（同原 r2_65b18）")
add("r2_orsec20", "r2", sprintf("the ratio of the two flags' ORs was %s (%s–%s)", f2(o2$OR_比), f2(o2$OR_比_lo), f2(o2$OR_比_hi)), "L_C_secondary_flag_or.csv｜OR_比、OR_比_lo、OR_比_hi（同原 r2_orsec8）")
add("r2_frw20", "r2", sprintf("%d of 2,000 resamples could not be fitted, and resampling that kept every patient moved these limits by at most %s points", nf29, f1(max(dA6))),
    "U29d：manuscript/_supp_parts/U42_rerun/J4/U29d_results_exact_d3fix.md｜VitalDB, secondary contrast｜Registered 一列的 failures（四组相同）；A minus registered 的最大绝对值；2,000 = 方案的自助法次数（同原 r2_frw19）")
# 讨论
add("d_all20", "disc", sprintf("aggregation moved the flagged proportion by %s–%s points and source order by %s–%s points", f1(min(allc)), f1(max(allc)), f1(min(-ord)), f1(max(-ord))),
    "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例；来源顺序同 abs_order（u42-J1；同原 d_all18）", "derived")
add("d_u35_20", "disc", sprintf("implementations differed from the specification approximation by up to %s points in MOVER and %s in VitalDB, and the gap between the two databases (not a quality comparison) ranged from %s to %s points by implementation",
    f1(100 * max(abs(dM$diff))), f1(100 * max(abs(dV$diff))), f1(100 * min(B35$diff)), f1(100 * max(B35$diff))), paste(SRC35, "｜第 2–6 种 diff 的最大绝对值；BTW 的 diff（MOVER 减 VitalDB，最小–最大；同原 d_u35_18）"))
add("d_p4p20", "disc", "set the scoring bands for this measure 2–5 points apart", "文献 27（mpog.org/p4p，ASPIRE 计分卡；作者截图核实：2020 年 80/85/90，2021 年 80/85/87；同原 d_p4p18）", "citation")
add("d_ind20", "disc", sprintf("cut the indeterminate share of the case pools to %s%% and %s%% (post hoc)", f1(sh35("MOVER", "m6", "indet")), f1(sh35("VDB", "m6", "indet"))), paste(SRC35, "｜第 6 种：indet / n（MOVER、VitalDB；同原 d_ind18）"))
