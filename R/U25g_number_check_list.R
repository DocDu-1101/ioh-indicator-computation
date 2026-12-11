# ---------- U25g：核对清单的增改（R/U25g_number_check.R 把本文件插入到 U25f 清单之后、「运行核对」之前；原脚本不改） ----------
# 1. r11 改写或删去的句子：删去旧预设，按 r11 的写法重写（数值的算法与来源不变）
DROP11 <- c("r1_ind", "r3_cr", "r3_aic", "d_46", "r3_i30", "r1_eng8", "d_all8", "r1_d3db8", "r2_65b8", "r2_v528", "r2_u29d8", "r1_u33")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP11 %in% ids)); CK <- CK[!ids %in% DROP11]
sgp <- function(v) ifelse(v < 0, paste0("−", f1(abs(v))), paste0("+", f1(v)))                    # 带符号（正文用 Unicode 负号与「+」）
lowC <- pp(i4("C", "规格组合", "全部", "标记比例下限")); nfC <- pp(i4("C", "规格组合", "全部", "一定不标记") / i4("C", "规格组合", "全部", "n"))
add("r1_ind11", "r1", sprintf("Under the specification, %s%% of confirmation-cohort cases were not flagged, but only %s%% were not flagged regardless of uncovered time; %s%% were indeterminate (%s%% and %s%% in the discovery cohort and VitalDB)",
    f1(100 - lowC), f1(nfC), f1(ind[["C"]]), f1(ind[["R0"]]), f1(ind[["VDB"]])),
    "M_<C|R0|VDB>_item4.csv｜规格组合｜全部｜>15｜100 − 标记比例下限（C）、一定不标记 / n（C）、无法确定比例（三个队列）")
add("r1_eng11", "r1", sprintf("Under the engine, which discards cuff readings in arterial-line cases, %s%% were indeterminate (%s%% of arterial-line cases); with the specification's window and 15-minute carry-forward, preferring the invasive source left %s%% of arterial-line cases indeterminate, against %s%% when the higher of two values was used",
    f1(pp(i4("C", "引擎组合", "全部", "无法确定比例"))), f1(pp(i4("C", "引擎组合", "动脉线", "无法确定比例"))), f1(pp(i4("C", "f_eng_15_full", "动脉线", "无法确定比例"))), f1(pp(i4("C", "f_spec_15_full", "动脉线", "无法确定比例")))),
    "M_C_item4.csv｜引擎组合｜全部、动脉线；f_eng_15_full、f_spec_15_full（规格时间窗、全分辨率、沿用 15 分钟，只改来源规则）｜动脉线｜>15｜无法确定比例")
crs <- vapply(c("CH1", "CH2", "CH3a"), function(h) es(h, "compat_ratio"), 0)
add("r3_cr11", "r3", sprintf("Ratios of confirmation to discovery ORs were %s–%s (CH1 %s, %s–%s", f2(min(crs)), f2(max(crs)), f2(es("CH1", "compat_ratio")), f2(es("CH1", "compat_lo")), f2(es("CH1", "compat_hi"))),
    "C1_estimates.csv｜CH1、CH2、CH3a｜compat_ratio（最小–最大）；CH1 的 compat_ratio、compat_lo、compat_hi")
add("r3_aic11", "r3", sprintf("linear minutes fitted better than the >15-minute indicator (ΔAIC %s) but not the ≥15-minute indicator (ΔAIC %s)", f1(aic[indicator == "i15gt"]$delta_aic), f1(aic[indicator == "i15"]$delta_aic)), "C1_aic.csv｜i15gt、i15｜delta_aic")
add("d_all11", "disc", sprintf("aggregation changed the unflagged proportion under our approximation by %s–%s points and the order of combining sources by %s–%s points", f1(min(allc)), f1(max(allc)), f1(min(-ord)), f1(max(-ord))),
    "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例；顺序同 abs_order", "derived")
med_of <- function(p, g, col) { d <- LD(p, "secondary"); v <- d[grp == g][[col]]; stopifnot(length(v) == 1); as.numeric(sub(" .*$", "", v)) }
G0 <- "只在参照规则下标记"; GF <- "一致标记"; GN <- "一致未标记"
C65 <- "<65 分钟（参照规则）"; C55 <- "<55 分钟（参照规则）"; CEP <- "最长发作（分钟，参照规则）"
fmin <- function(v) if (abs(v - round(v)) < 1e-9) f0(v) else f1(v)
add("r2_65b11", "r2", sprintf("The %d arterial-line patients flagged at full resolution but not after aggregation had a median of %s minutes below 65 mmHg at full resolution (%s below 55 mmHg; longest episode %s minutes), between the concordantly unflagged (%s) and flagged (%s)",
    i2s("C", "flag_to_not"), fmin(med_of("C", G0, C65)), fmin(med_of("C", G0, C55)), fmin(med_of("C", G0, CEP)), fmin(med_of("C", GN, C65)), fmin(med_of("C", GF, C65))),
    "M_C_item2.csv｜起点 0｜flag_to_not；L_C_secondary_describe.csv｜只在参照规则下标记、一致未标记、一致标记｜<65 分钟、<55 分钟、最长发作（参照规则）的中位数")
add("r2_v5211", "r2", sprintf("(n = %d, %d events), with a similar profile (%s minutes below 65 mmHg, %s below 55; longest episode %s), had an estimated risk of %s%% (%s–%s%%), below both concordant groups (%s%% and %s%%)",
    la("VDB", "secondary", G0, "n"), la("VDB", "secondary", G0, "事件"), fmin(med_of("VDB", G0, C65)), fmin(med_of("VDB", G0, C55)), fmin(med_of("VDB", G0, CEP)),
    f1(pp(la("VDB", "secondary", G0, "标准化风险"))), f1(pp(la("VDB", "secondary", G0, "lo"))), f1(pp(la("VDB", "secondary", G0, "hi"))),
    f1(pp(la("VDB", "secondary", GN, "标准化风险"))), f1(pp(la("VDB", "secondary", GF, "标准化风险")))), "L_VDB_secondary_adjusted.csv｜三组｜n、事件、标准化风险、lo、hi；L_VDB_secondary_describe.csv｜只在参照规则下标记｜中位数")
add("r2_u29d11", "r2", sprintf("a fractional-random-weight bootstrap (%s failure in %s resamples) or merging ASA 3–5 moved interval limits by at most %s percentage points", nword(sum(failA)), n_(length(failA) * 2000), f1(max(c(dA, dB)))),
    "U29d：manuscript/_supp_parts/U29d_results_exact.md｜方法 A 的重抽失败数（6 项对比 × 2,000 次）；方法 A 与方法 B 相对登记结果的变化，取两者的最大绝对值")
g1c <- as.integer(sub(";.*$", "", trimws(strsplit(g1row, "|", fixed = TRUE)[[1]][4])))      # U33 表 A 的 G1 一行：第 4 格为确认队列
add("r1_u3311", "r1", sprintf("the artefact rule of the 2020 public version (systolic and diastolic pressures at least 5 mmHg apart) lowered kappa in MOVER arterial-line cases to %s and %s (from %s and %s) and the specification's flagged proportion by a further %s–%s points; its baseline exclusion, applicable only in MOVER, removed %s confirmation-cohort patient",
    f3(g2("C", "kappa_var")), f3(g2("R0", "kappa_var")), f3(g2("C", "kappa_reg")), f3(g2("R0", "kappa_reg")), f1(min(dg)), f1(max(dg)), nword(g1c)),
    "U33：manuscript/_supp_parts/U33_full_exact.csv｜G2｜item1｜引擎 >15 vs 规格 >15｜动脉线｜kappa_var、kappa_reg（C、R0）与 −net_diff_change（最小–最大）；U33_results_exact.md 表 A｜G1 排除（确认队列）；5 mmHg 与 2020 取自公开版原文（protocol/external/SOURCES.md）")
# 2. r11 新增的数字
# U34（Results Q1 第 3 段）：derived_local/U34/run1 的汇总（两次运行逐字节相同）
U34A <- fread(file.path(LOCAL_DIR, "U34", "run1", "U34_C_A.csv"), encoding = "UTF-8")[组合 == "规格组合" & 子集 == "全部"]; stopifnot(nrow(U34A) == 1)
U34K <- fread(file.path(LOCAL_DIR, "U34", "run1", "U34_C_B_key.csv"), encoding = "UTF-8")[子集 == "全部"]; stopifnot(nrow(U34K) == 1, U34K$无法判定 == U34A$无法判定)
add("r1_u34", "r1", sprintf("Indeterminate cases fell a median of %s minutes short of the 15-minute limit (5 or fewer in %s%%), and in %s%% the longest interval between readings was 5–10 minutes",
    fmin(U34A$D_中位数), f0(100 * U34A$D_le5 / U34A$无法判定), f0(100 * U34K$L_5_10 / U34K$无法判定)),
    "U34：derived_local/U34/run1/U34_C_A.csv（规格组合｜全部｜D 中位数、D ≤5 / 无法判定）与 U34_C_B_key.csv（全部｜最长间隔 >5 且 ≤10 / 无法判定）；5 与 5–10 为计划 protocol/U34_plan.md 的分组")
# U35：用 R/U35_finalize.R 中的估计代码（从「DBS <-」到实现检查 3 之前，原样执行）由 derived_local/U35/run1 的逐台结果重算，不读报告
fz <- readLines("R/U35_finalize.R", encoding = "UTF-8", warn = FALSE); z0 <- which(startsWith(fz, "DBS <- c(MOVER")); z1 <- which(startsWith(fz, "# ---------- 实现检查 3")); stopifnot(length(z0) == 1, length(z1) == 1, z0 < z1)
e35 <- new.env(); assign("R1", file.path("derived_local", "U35", "run1"), envir = e35); eval(parse(text = fz[z0:(z1 - 1)], encoding = "UTF-8"), envir = e35)
E35 <- e35$EST; B35 <- e35$BTW; stopifnot(nrow(E35) == 12, all(E35$n == ifelse(E35$db == "MOVER", 49956L, 3544L)), all(!E35$cross), all(!E35$cross_lb))
ev35 <- function(d, m, col) { r <- E35[db == d & method == m]; stopifnot(nrow(r) == 1); r[[col]] }
oth <- paste0("m", 2:6); dM <- E35[db == "MOVER" & method %in% oth]; dV <- E35[db == "VDB" & method %in% oth]
SRC35 <- "U35：R/U35_finalize.R 的估计代码由 derived_local/U35/run1 的逐台结果重算（两次运行 804 个文件逐字节相同）；口径：参照为第 1 种（登记的近似），差值 = 第 k 种减第 1 种，每 1,000 例为两个方向之和，区间为 Newcombe 配对区间，分母 MOVER 49,956、VitalDB 3,544"
add("abs_u35n", "abs", sprintf("in broader case pools (%s and %s cases)", n_(ev35("MOVER", "m1", "n")), n_(ev35("VDB", "m1", "n"))), paste(SRC35, "｜n"))
add("abs_u35", "abs", sprintf("the other implementations changed the unflagged proportion by %s to %s points in MOVER and %s to %s points in VitalDB, none reaching the 90%% threshold",
    sgp(100 * min(dM$diff)), sgp(100 * max(dM$diff)), sgp(100 * min(dV$diff)), sgp(100 * max(dV$diff))), paste(SRC35, "｜第 2–6 种的 diff（最小、最大）；cross 全部为否；90% 为公开版 BP-03 的 Threshold（文档第 14 页）"))
add("r1_u35n", "r1", sprintf("%s adult anaesthetics in MOVER and %s cases in an arterial-channel-restricted VitalDB sample", n_(ev35("MOVER", "m1", "n")), n_(ev35("VDB", "m1", "n"))), paste(SRC35, "｜n"))
add("r1_u35a", "r1", sprintf("the unflagged proportion under the specification approximation was %s%% and %s%%, of which %s%% and %s%% were unflagged regardless of uncovered time",
    f1(100 * ev35("MOVER", "m1", "rate")), f1(100 * ev35("VDB", "m1", "rate")), f1(100 * ev35("MOVER", "m1", "lb")), f1(100 * ev35("VDB", "m1", "lb"))), paste(SRC35, "｜第 1 种的 rate 与 lb（肯定不标记 / 全部）"))
m5V <- E35[db == "VDB" & method == "m5"]
add("r1_u35b", "r1", sprintf("differed from it by %s to %s percentage points in MOVER, changing the flag in either direction in %s–%s cases per 1,000, and by %s to %s points in VitalDB (%s–%s per 1,000; aggregation %s, 95%% CI %s–%s)",
    sgp(100 * min(dM$diff)), sgp(100 * max(dM$diff)), f1(min(dM$per1000)), f1(max(dM$per1000)), sgp(100 * min(dV$diff)), sgp(100 * max(dV$diff)), f1(min(dV$per1000)), f1(max(dV$per1000)),
    sgp(100 * m5V$diff), f1(100 * m5V$diff_lo), f1(100 * m5V$diff_hi)), paste(SRC35, "｜第 2–6 种的 diff 与 per1000（最小–最大）；第 5 种（聚合）的 diff、diff_lo、diff_hi"))
add("r1_u35c", "r1", sprintf("No implementation reached the 90%% threshold of the 2020 specification, and the difference between the two databases ranged from %s to %s points across implementations", f1(100 * min(B35$diff)), f1(100 * max(B35$diff))),
    paste(SRC35, "｜cross 全部为否；BTW 的 diff（MOVER 减 VitalDB，最小–最大）；90% 与 2020 取自公开版原文"))
add("d_u35", "disc", sprintf("these effects were smaller in MOVER (at most %s points) but reached %s points in the arterial-channel-restricted VitalDB sample, none changed whether the 90%% threshold was reached, and the gap between the two databases (not a quality comparison) varied from %s to %s points with the implementation",
    f1(100 * max(abs(E35[db == "MOVER" & method %in% c("m3", "m5")]$diff))), f1(100 * max(abs(E35[db == "VDB" & method %in% c("m3", "m5")]$diff))), f1(100 * min(B35$diff)), f1(100 * max(B35$diff))),
    paste(SRC35, "｜「these effects」= 聚合（第 5 种）与来源顺序（第 3 种）：diff 绝对值的最大值；BTW 的 diff；cross 全部为否"))
m1M <- E35[db == "MOVER" & method == "m1"]
add("d_u35s", "disc", sprintf("database-wide in MOVER these were %s%%, %s%% and %s%%", f1(100 * m1M$flag / m1M$n), f1(100 * m1M$noflag / m1M$n), f1(100 * m1M$indet / m1M$n)), paste(SRC35, "｜第 1 种｜肯定标记、肯定不标记、无法判定 / n"))
# 引言与讨论中的文献类数字（不从结果文件核对）
add("i_2027", "intro", "proposed for the MIPS measure set from 2027", "文献 8（CMS 2027 年医师费用表拟议规则，Fed Regist 2026;91(135)；Appendix 1, Table Group A, measure A.9）", "citation")
add("d_p4p", "disc", "set its scoring bands for this measure 2–5 points apart in 2020–2021", "文献 26（mpog.org/p4p，ASPIRE 计分卡；作者截图核实：2020 年 80/85/90，2021 年 80/85/87）", "citation")
add("r1_pub2020b", "r1", "the 2020 public version", "protocol/external/SOURCES.md｜封面：Version 2020（文献 20）", "date")
# Box S1（S11.7）
lab("box_list", "box", "(?m)^[1-6][.](?= )")
add("box_res", "box", sprintf("five-minute median aggregation lowered the flagged proportion by %s points in arterial-line cases", f1(-pp(i2s("C", "net_diff")))), "M_C_item2.csv｜起点 0｜−net_diff")
add("box_ord", "box", sprintf("(%s points between the two orders)", f1(-ord[["C"]])), "推算：同 abs_order（确认队列）", "derived")
add("box_art", "box", sprintf("the 2020 public rule lowered agreement with the research engine (kappa %s to %s in arterial-line cases)", f3(g2("C", "kappa_reg")), f3(g2("C", "kappa_var"))), "U33：U33_full_exact.csv｜G2｜item1｜动脉线｜kappa_reg、kappa_var（确认队列）；2020 取自公开版原文")
add("box_unc", "box", sprintf("(%s%%, %s%% and %s%%)", f1(lowC), f1(nfC), f1(ind[["C"]])), "M_C_item4.csv｜规格组合｜全部｜>15｜标记比例下限、一定不标记 / n、无法确定比例")
add("box_mod", "box", sprintf("(%s%% and %s%% flagged)", f1(pp(I5[["C"]][监测方式 == "动脉线"]$比例_gt15)), f1(pp(I5[["C"]][监测方式 == "其他"]$比例_gt15))), "M_C_item5.csv｜动脉线、其他｜比例_gt15")
# ---------- 运行核对 ----------
