# ---------- U48（R18b，补充 02 第 2 节）：V8c 清单补到 r18（R/U48_number_check.R 把本文件插入到 U46 清单之后、「运行核对」之前；原清单不改） ----------
# 1. 删去 33 条按 r14 及以前的句子写的预设：r15–r18 改写或删去了这些句子（逐条见 output_safe/U48_number_check_changes.md）
# 2. 按 r18（r18b）的句子重写：数字的定义与算法照旧的，只换句子；r15–r18 新写的数字，按句子的定义找出处，写明文件与行；派生的数在这里计算
DROP18 <- c("abs_ind", "abs_ch1", "res_1", "r1_car", "r1_rng", "r3_ch3b", "r1_res5", "r2_asa45", "r2_378", "r1_src8", "r2_fail8", "d_ev8", "m1_pub2020", "r1_ind11", "r1_eng11", "r3_aic11",
            "d_all11", "r2_65b11", "r2_v5211", "abs_u35", "r1_u35b", "r1_u35c", "d_u35", "r1_pub2020b", "r1_u35a12", "d_u35s12", "r1_u3313", "r1_u35n13", "r2_u29d13", "m1_u35pat", "r1_u35agg", "m3_pub2020", "r3_cr14")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP18 %in% ids)); CK <- CK[!ids %in% DROP18]
umin <- function(s) gsub("-", "−", s, fixed = TRUE)                                                    # 报告中的减号 → 正文的 Unicode 负号
# ---------- 摘要 ----------
k2 <- sapply(P3, function(p) i2s(p, "kappa"))
add("abs_d3k18", "abs", sprintf("by %s–%s percentage points (kappa %s–%s)", f1(min(d2)), f1(max(d2)), f3(min(k2)), f3(max(k2))), "M_<R0|C|VDB>_item2.csv（u42-J1）｜起点 0｜net_diff（取负号，最小–最大）、kappa（最小–最大）")
u30 <- readLines(file.path("manuscript", "_supp_parts", "U42_rerun", "J5", "U30_results_exact_d3fix.md"), encoding = "UTF-8", warn = FALSE)
hdb <- which(u30 == "| **D-b: five-minute point sample (>15 minutes)** | | | |"); stopifnot(length(hdb) == 1)
rsn <- which(startsWith(u30, "| &nbsp;&nbsp;net difference in flagged proportion, percentage points (95% CI) |") & seq_along(u30) > hdb)[1]
SN <- trimws(strsplit(u30[rsn], "|", fixed = TRUE)[[1]])[-1][2:4]; names(SN) <- c("R0", "C", "VDB"); stopifnot(startsWith(u30[3], "| | Discovery cohort"), grepl("^Confirmation", trimws(strsplit(u30[3], "|", fixed = TRUE)[[1]])[4]))
snp <- -as.numeric(sub(" .*$", "", SN))
add("abs_snap18", "abs", sprintf("whereas retaining one reading every 5 minutes lowered it by %s–%s points (post hoc)", f1(min(snp)), f1(max(snp))),
    "U30（U42 更正后，J5）｜D-b 五分钟取点（>15）｜net difference in flagged proportion 的点估计（取负号，最小–最大）；5 分钟取自该节的定义")
add("abs_ind18", "abs", sprintf("Under the specification, %s%%–%s%% of cases were indeterminate", f0(min(ind)), f0(max(ind))), "M_<R0|C|VDB>_item4.csv｜规格组合｜全部｜>15｜无法确定比例（取整；同原 abs_ind）")
add("abs_u35d18", "abs", sprintf("implementations differed from the specification by at most %s points in MOVER and %s in VitalDB", f1(100 * max(abs(dM$diff))), f1(100 * max(abs(dV$diff)))),
    paste(SRC35, "｜第 2–6 种与第 1 种之差（diff）的最大绝对值；U42 更正后的逐例结果（u42-J10）"))
add("abs_ch1_18", "abs", sprintf("(odds ratio per 10 minutes %s, 95%% CI %s–%s)", f2(es("CH1", "or")), f2(es("CH1", "lo")), f2(es("CH1", "hi"))), "C1_estimates.csv｜CH1｜or, lo, hi（同原 abs_ch1）")
# ---------- 伦理与注册；结果第一段 ----------
u27 <- readLines(file.path("output_safe", "U27b_feasibility.md"), encoding = "UTF-8", warn = FALSE); r27 <- u27[startsWith(u27, "| 合计 | ")]; stopifnot(length(r27) == 1)
c27 <- trimws(strsplit(r27, "|", fixed = TRUE)[[1]])[-1]; S63 <- readLines(file.path("manuscript", "supplement_v9b.md"), encoding = "UTF-8", warn = FALSE)
stopifnot(any(grepl(sprintf("counting patients whose other operation was in that set, %s of the %s patients were included", c27[4], c27[2]), S63, fixed = TRUE)))
add("eth_ov18", "eth", sprintf("(which included %s of the %s patients)", c27[4], c27[2]), "output_safe/U27b_feasibility.md｜重叠表「合计」行第 4 列 / 第 2 列（定义同补充材料 S6.3：counting patients whose other operation was in that set）")
add("res_1_18", "res", sprintf("The confirmation cohort comprised %s patients", n_(es("CH1", "n"))), "C1_estimates.csv｜CH1｜n")
# ---------- 方法 Q1 ----------
add("m1_pub18", "m1", "post hoc applied those of the 2020 public version", "protocol/external/SOURCES.md｜封面：Version 2020（文献 20）", "date")
lm28 <- readLines(file.path("R", "U28_lib_m.R"), encoding = "UTF-8", warn = FALSE); kd3 <- grep("^D3_LEN <- 300; D3_MINOBS <- 240; D3_R1_CARRY <- 120", lm28); stopifnot(length(kd3) == 1)
p11 <- readLines(file.path("protocol", "U4_supplementary_protocol_v1.1.md"), encoding = "UTF-8", warn = FALSE); k11 <- grep("carried forward ≤ 2 min", p11, fixed = TRUE); stopifnot(length(k11) == 1, startsWith(p11[k11], "| R1 "))
add("m1_d3c18", "m1", sprintf("each extended for at most %d minutes, covered at least %d seconds", 120 / 60, 240), sprintf("R/U28_lib_m.R 第 %d 行（冻结代码）：D3_MINOBS <- 240；D3_R1_CARRY <- 120（模块 A 区间引擎，R1 读数延续 ≤120 秒）；方案 §5 第 4 步「at least 240 seconds」；R1 的定义另见方案 v1.1 的补充方案 protocol/U4_supplementary_protocol_v1.1.md 第 %d 行「carried forward ≤ 2 min」（R18 补充 03 第 3 条）", kd3, k11), "constant")
add("m1_u35pat18", "m1", sprintf("CIs came from patient-level cluster bootstrap resamples (%s%% of MOVER patients contributed more than one operation)", f1(100 * PATM$multi / PATM$patients)),
    paste(SRC35, "｜PAT（MOVER）：2 台及以上手术的患者 / 患者（同原 m1_u35pat）"))
cons("m1_u44lim18", "m1", "with 5- and 15-minute carry-forward", c("5 minutes", "15 minutes"))
# ---------- 结果 Q1 ----------
kae <- c(C = i1("C", C_ALL, "动脉线", "kappa"), R0 = i1("R0", C_ALL, "动脉线", "kappa"))
add("r1_k18", "r1", sprintf("(kappa %s–%s, against %s and %s in MOVER arterial-line cases)", f3(min(k2)), f3(max(k2)), f3(kae[["C"]]), f3(kae[["R0"]])),
    "M_<R0|C|VDB>_item2.csv｜起点 0｜kappa（最小–最大）；M_<C|R0>_item1.csv｜引擎 >15 vs 规格 >15｜动脉线｜kappa（确认队列、发现队列）")
add("r1_all18", "r1", sprintf("or %s–%s points across all cases (derived from counts", f1(min(allc)), f1(max(allc))), "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例（同 d_all8；u42-J1）", "derived")
add("r1_snap18", "r1", sprintf("Retaining one reading every 5 minutes instead (post hoc) changed the flagged proportion by %s points in the confirmation cohort (95%% CI %s), %s in the discovery cohort and %s in VitalDB",
    umin(sub(" .*$", "", SN[["C"]])), umin(sub("^[^(]*\\((.*)\\)$", "\\1", SN[["C"]])), umin(SN[["R0"]]), umin(SN[["VDB"]])),
    "U30（U42 更正后，J5）｜D-b 五分钟取点（>15）｜net difference in flagged proportion, percentage points (95% CI)，三个队列")
srcall <- abs(c(src0, srcf))
add("r1_fac18", "r1", sprintf("aggregation dominated (%s–%s points; source rule and carry-forward limit at most %s and %s)", f1(min(abs(res_p))), f1(max(abs(res_p))), f1(max(srcall)), f1(max(car))),
    "M_<R0|C|VDB>_item3_paths.csv｜f_*_*_0 → f_*_*_full、f_eng → f_spec、沿用 5 → 15｜net_diff（绝对值的最小–最大或最大；同原 r1_res5、r1_src8、r1_car）")
add("r1_pub18", "r1", sprintf("Post hoc, the 2020 public artifact rule lowered the specification's flagged proportion in MOVER arterial-line cases by %s–%s points", f1(min(dg)), f1(max(dg))),
    "U33：U33_full_exact_d3fix.csv｜G2｜item1｜动脉线｜−net_diff_change（C、R0，最小–最大；同原 r1_u3313）；2020 取自公开版原文")
add("r1_ind18", "r1", sprintf("Under the specification, %s%% of confirmation-cohort cases were flagged, %s%% were not flagged regardless of uncovered time and %s%% were indeterminate (%s%% and %s%% in the discovery cohort and VitalDB)",
    f1(lowC), f1(nfC), f1(ind[["C"]]), f1(ind[["R0"]]), f1(ind[["VDB"]])), "M_<C|R0|VDB>_item4.csv｜规格组合｜全部｜>15｜标记比例下限（C）、一定不标记 / n（C）、无法确定比例（三个队列）")
add("r1_rng18", "r1", sprintf("had all uncovered time been below 65 mmHg, %s%% rather than %s%% would have been flagged", f1(pp(i4("C", "规格组合", "全部", "标记比例上限"))), f1(lowC)), "M_C_item4.csv｜规格组合｜全部｜>15｜标记比例上限、下限（同原 r1_rng）")
add("r1_fac15_18", "r1", sprintf("preferring the invasive source left %s%% of arterial-line cases indeterminate, against %s%% when the higher of two values was used",
    f1(pp(i4("C", "f_eng_15_full", "动脉线", "无法确定比例"))), f1(pp(i4("C", "f_spec_15_full", "动脉线", "无法确定比例")))), "M_C_item4.csv｜f_eng_15_full、f_spec_15_full｜动脉线｜>15｜无法确定比例（同原 r1_eng11 的后半句）")
uv <- function(p, it) { x <- UV[pop == p & item == it, value]; stopifnot(length(x) == 1); x }
add("r1_u44_18", "r1", sprintf("with 5-minute carry-forward, %s%% (95%% CI, %s%%–%s%%), %s%% (%s%%–%s%%) and %s%% (%s%%–%s%%) of masked replicates of reference-flagged arterial records were classified as not flagged regardless in the confirmation, discovery and VitalDB cohorts (%d, %d and %d patients)",
    f1(uv("C", "primary")), f1(uv("C", "primary_lo")), f1(uv("C", "primary_hi")), f1(uv("R0", "primary")), f1(uv("R0", "primary_lo")), f1(uv("R0", "primary_hi")), f1(uv("VDB", "primary")), f1(uv("VDB", "primary_lo")), f1(uv("VDB", "primary_hi")),
    as.integer(uv("C", "n_flag_pat")), as.integer(uv("R0", "n_flag_pat")), as.integer(uv("VDB", "n_flag_pat"))),
    "U44：output_safe/U46_u44_values.tsv（S2 结果的未取整值，与精确数版逐字核对；V44）｜主要指标与区间、参考标记的患者")
add("r1_u44m3_18", "r1", sprintf("changed the indeterminate proportion by %s, %s and %s percentage points among all eligible records and the proportion of reference-flagged records classified as not flagged regardless by %s, %s and %s points",
    sg1(uv("C", "dI")), sg1(uv("R0", "dI")), sg1(uv("VDB", "dI")), f1(uv("C", "dN")), f1(uv("R0", "dN")), f1(uv("VDB", "dN"))), "U44：output_safe/U46_u44_values.tsv｜M3：dI、dN（S2）")
cons("r1_u44lim15", "r1", "Extending carry-forward to 15 minutes", "15 minutes")
UB41 <- readLines(file.path("output_safe", "U42", "J10", "output_safe", "U41_runs", "B_run1", "U41b_U35_cluster_bootstrap_d3fix.md"), encoding = "UTF-8", warn = FALSE)
r41 <- UB41[startsWith(UB41, "| VitalDB | 5. Specification combination; five-minute medians for arterial series (start 0) | Pass rate: difference from 1 |")]; stopifnot(length(r41) == 1)
c41 <- regmatches(trimws(strsplit(r41, "|", fixed = TRUE)[[1]])[-1][6], regexec("^([+-][0-9.]+) \\(([+-][0-9.]+) to ([+-][0-9.]+)\\)$", trimws(strsplit(r41, "|", fixed = TRUE)[[1]])[-1][6]))[[1]]; stopifnot(length(c41) == 4)
agg <- -as.numeric(c41[2:4])                                                                       # 达标率之差 → 标记比例之差（换号，区间上下限对调）
add("r1_u35a18", "r1", sprintf("(exposure data only; %s MOVER anesthetics and %s VitalDB cases with an arterial channel), %s%% and %s%% of cases were flagged under the specification approximation and %s%% and %s%% were indeterminate",
    n_(ev35("MOVER", "m1", "n")), n_(ev35("VDB", "m1", "n")), f1(sh35("MOVER", "m1", "flag")), f1(sh35("VDB", "m1", "flag")), f1(sh35("MOVER", "m1", "indet")), f1(sh35("VDB", "m1", "indet"))),
    paste(SRC35, "｜n；第 1 种：flag / n、indet / n（u42-J10）"))
add("r1_u35b18", "r1", sprintf("The other five implementations changed the flagged proportion by %s to %s percentage points in MOVER and by %s to %s points in VitalDB (aggregation %s, 95%% CI %s to %s), where aggregation also raised the indeterminate share from %s%% to %s%%",
    sgp(-100 * max(dM$diff)), sgp(-100 * min(dM$diff)), sgp(-100 * max(dV$diff)), sgp(-100 * min(dV$diff)), sg1(agg[1]), sg1(agg[3]), sg1(agg[2]), f1(sh35("VDB", "m1", "indet")), f1(sh35("VDB", "m5", "indet"))),
    paste(SRC35, "｜第 2–6 种的 diff（达标率之差；标记比例之差 = −diff）；聚合（第 5 种）的整群区间取自 U41b 更正后（J10）的报告（+5.84，+4.96 to +6.72，换号）；VitalDB 第 1、5 种 indet / n"))
add("r1_cf18", "r1", sprintf("With a 15-minute instead of a 5-minute carry-forward limit, the flagged proportion changed by less than %s point, whereas the indeterminate share fell from %s%% to %s%% in MOVER and from %s%% to %s%% in VitalDB",
    if (max(abs(dfl)) < 1) "1" else "（不成立）", f1(sh35("MOVER", "m1", "indet")), f1(sh35("MOVER", "m6", "indet")), f1(sh35("VDB", "m1", "indet")), f1(sh35("VDB", "m6", "indet"))),
    paste(SRC35, "｜第 1、6 种：indet / n；flag / n 之差的绝对值 <1 个百分点（同 Box S1 的 b3_cf）"), "derived")
# ---------- 结果 Q2 ----------
o <- LO("C", "primary"); add("r2_or18", "r2", sprintf("The OR of O1 for the engine's flag was %s (%s–%s)", f2(o$OR_参照), f2(o$OR_参照_lo), f2(o$OR_参照_hi)), "L_C_primary_flag_or.csv｜OR_参照、lo、hi（参照规则 = 引擎组合）")
add("r2_65b18", "r2", sprintf("The %d arterial-line patients flagged at full resolution but not after aggregation had a median of %s minutes below 65 mmHg at full resolution (%s below 55 mmHg; longest episode %s minutes), between the concordantly unflagged (%s minutes) and flagged (%s minutes)",
    i2s("C", "flag_to_not"), fmin(med_of("C", G0, C65)), fmin(med_of("C", G0, C55)), fmin(med_of("C", G0, CEP)), fmin(med_of("C", GN, C65)), fmin(med_of("C", GF, C65))),
    "M_C_item2.csv｜起点 0｜flag_to_not；L_C_secondary_describe.csv｜三组的 <65、<55 分钟与最长发作（参照规则）的中位数（同原 r2_65b11）")
oR <- LO("R0", "primary"); oV <- LO("VDB", "primary")
add("r2_or3_18", "r2", sprintf("the engine flag's OR was %s (%s–%s) in the discovery cohort and %s (%s–%s) in VitalDB", f2(oR$OR_参照), f2(oR$OR_参照_lo), f2(oR$OR_参照_hi), f2(oV$OR_参照), f2(oV$OR_参照_lo), f2(oV$OR_参照_hi)),
    "L_<R0|VDB>_primary_flag_or.csv｜OR_参照、lo、hi")
add("r2_v52_18", "r2", sprintf("(n = %d, %d events), with a similar hypotension profile, had an estimated risk of %s%% (%s–%s%%), below that of concordantly unflagged (%s%%) and flagged patients (%s%%)",
    la("VDB", "secondary", G0, "n"), la("VDB", "secondary", G0, "事件"), f1(pp(la("VDB", "secondary", G0, "标准化风险"))), f1(pp(la("VDB", "secondary", G0, "lo"))), f1(pp(la("VDB", "secondary", G0, "hi"))),
    f1(pp(la("VDB", "secondary", GN, "标准化风险"))), f1(pp(la("VDB", "secondary", GF, "标准化风险")))), "L_VDB_secondary_adjusted.csv｜只在参照规则下标记、一致未标记、一致标记｜n、事件、标准化风险、lo、hi")
stopifnot(grepl("^\\*\\*VitalDB, secondary contrast\\*\\*$", udh[6]))
dA6 <- pair(ud_tabs[[11]][["A minus registered, lower / upper (pp)"]])
add("r2_frw18", "r2", sprintf("Resampling that kept every patient moved these interval limits by at most %s points", f1(max(dA6))),
    "U29d：manuscript/_supp_parts/U42_rerun/J4/U29d_results_exact_d3fix.md｜VitalDB, secondary contrast 的标准化风险表｜A minus registered, lower / upper (pp) 的最大绝对值（方法 A = 分数随机权重自助法，保留每个患者）")
# ---------- 结果 Q3 ----------
add("r3_holm18", "r3", "against thresholds of 0.025 and 0.05", "方案 §4：Holm，家族 α = 0.05；CH3b 因事件数不足移出家族后剩 CH2、CH3a：较小的 P 与 0.05 / 2 = 0.025 比，另一个与 0.05 比", "derived")
add("r3_ch3b18", "r3", sprintf("CH3b was skipped because O3 had %d events, fewer than the 45 required; its exploratory estimate was %s (%s–%s)", es("CH3b", "events"), f2(es("CH3b", "or")), f2(es("CH3b", "lo")), f2(es("CH3b", "hi"))),
    "C1_estimates.csv｜CH3b｜events、or、lo、hi；45 取自方案 §4", support = "45")
crs5 <- vapply(c("CH1", "CH2", "CH3a", "O4", "CH3b"), function(h) es(h, "compat_ratio"), 0); inc1 <- all(vapply(c("CH1", "CH2", "CH3a", "O4", "CH3b"), function(h) es(h, "compat_lo") <= 1 && es(h, "compat_hi") >= 1, TRUE))
add("r3_cr18", "r3", sprintf("Ratios of confirmation to discovery ORs were %s–%s, all with CIs including %s (CH1 %s, %s–%s", f2(min(crs5)), f2(max(crs5)), if (inc1) "1" else "（不成立）", f2(es("CH1", "compat_ratio")), f2(es("CH1", "compat_lo")), f2(es("CH1", "compat_hi"))),
    "C1_estimates.csv｜CH1、CH2、CH3a、O4、CH3b｜compat_ratio（最小–最大）；compat_lo ≤ 1 ≤ compat_hi（全部）；CH1 的 compat_ratio、lo、hi")
ag <- aic[indicator == "i15gt"]; stopifnot(nrow(ag) == 1)
add("r3_aic18", "r3", sprintf("(ΔAIC %s; bootstrap 95%% interval %s to %s) and none over the ≥15-minute indicator (ΔAIC %s)", f1(ag$delta_aic), sg1(ag$boot_p025), sg1(ag$boot_p975), f1(aic[indicator == "i15"]$delta_aic)),
    "C1_aic.csv｜i15gt｜delta_aic、boot_p025、boot_p975；i15｜delta_aic")
# ---------- 讨论 ----------
add("d_all18", "disc", sprintf("Aggregation and source order changed the flagged proportion by %s–%s and %s–%s points across all cases", f1(min(allc)), f1(max(allc)), f1(min(-ord)), f1(max(-ord))),
    "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例；来源顺序同 abs_order（u42-J1）", "derived")
add("d_u35_18", "disc", sprintf("implementations differed from the specification approximation by up to %s points in MOVER and %s in VitalDB, and the between-database gap (not a quality comparison) ranged from %s to %s points by implementation",
    f1(100 * max(abs(dM$diff))), f1(100 * max(abs(dV$diff))), f1(100 * min(B35$diff)), f1(100 * max(B35$diff))), paste(SRC35, "｜第 2–6 种 diff 的最大绝对值；BTW 的 diff（MOVER 减 VitalDB，最小–最大）"))
add("d_p4p18", "disc", "set its scoring bands for this measure 2–5 points apart", "文献 26（mpog.org/p4p，ASPIRE 计分卡；作者截图核实：2020 年 80/85/90，2021 年 80/85/87；同原 d_p4p）", "citation")
add("d_ind18", "disc", sprintf("cut the case pools' indeterminate share to %s%% and %s%% (post hoc)", f1(sh35("MOVER", "m6", "indet")), f1(sh35("VDB", "m6", "indet"))), paste(SRC35, "｜第 6 种：indet / n（MOVER、VitalDB）"))
cons("d_cov18", "disc", "less than 50% coverage", "50%")
a38 <- readLines(file.path("manuscript", "_supp_parts", "U38_additions.md"), encoding = "UTF-8", warn = FALSE); stopifnot(sum(grepl("for 48 of them this was the index operation", a38, fixed = TRUE)) == 1)
add("d_nonel18", "disc", sprintf("(%d of %s non-elective, derived", 48L, n_(es("CH1", "n"))), "补充材料 S6.3（manuscript/_supp_parts/U38_additions.md）：119 名患者有手术在 N2 的非择期人群中，其中 48 名是本次手术（原始计数在 N1 仓库的 N2 报告）；分母 C1_estimates.csv｜CH1｜n", "derived")
add("d_death18", "disc", sprintf("(%d of %d events were deaths)", es("CH1", "n") - es("CH3a", "n"), es("CH1", "events")), "推算：C1_estimates.csv｜CH1｜n − CH3a｜n（O2 只在存活者中，1,690 − 存活者数）= 院内死亡；死亡都算 O1 事件（O1 定义）；CH1｜events", "derived")
add("d_ev18", "disc", sprintf("(E-values for the OR per 10 minutes %s for O1 and %s for O2; confidence limits %s and %s)", f2(ev[outcome == "O1"]$e_point), f2(ev[outcome == "O2"]$e_point), f2(ev[outcome == "O1"]$e_ci), f2(ev[outcome == "O2"]$e_ci)),
    "C1_evalues.csv｜O1、O2｜e_point、e_ci（同原 d_ev8）")
add("d_med18", "disc", "releases vital signs recorded every minute as 5-minute medians", "文献 28（Lim et al. 2024，INSPIRE，Sci Data 11:655）：文献中的数据说明；稿件的事实陈述，结果文件中无此数（见 R18b_待决定）", "citation")
# ---------- 运行核对 ----------
