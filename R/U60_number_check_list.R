# ---------- U60（R22b 指令第 3 步）：V8c 清单补到 v13（r22b）（R/U60_number_check.R 把本文件插入到 U59 清单之后、「运行核对」之前；原清单不改） ----------
# r22 重写了引言、方法、结果与讨论，r22b 又改了 9 处。按 U59 为止的清单先在 v13 上跑一次（17:26，manuscript/_v13_build/U60_v8c_firstrun_without_list.txt）：21 条预期文字因句子改写而找不到，
#   另有几处数字随句子移到别的小节（方法 Q3 → Q2 的 8 degrees of freedom 与 2,000 bootstrap resamples；Q3 的 45–199 events；R 的版本移到新子节 Software and code checks；讨论的 2–5 points apart）。
# 原则同 U48–U59：数字的定义、来源与算法不变，只把预期文字换成 v13 的句子（新 id 以 22 结尾）；r22 新加的两个数照同一出处：方法 Q1「六种实现」中的 2020（同 m1_pub），
#   结果 Q2 中「the 65 confirmation-cohort patients」的 65（同 r2_65b 的 flag_to_not）
DROP22 <- c("eth_33", "data_vdb5", "eth_ov18", "m1_pub20", "r1_k18", "r1_all18", "r1_fac18", "r1_ind18", "r1_fac15_18", "r1_u35a18", "r1_u35b18", "r1_snap20", "r1_u30a20", "r1_ord20", "r1_cf20",
  "r2_65b20", "r2_v52_18", "r2_frw20", "d_all20", "d_u35_20", "d_ind20", "m2_boot", "m3_8", "m3_rver20", "d_p4p20")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP22 %in% ids)); CK <- CK[!ids %in% DROP22]
# 方法：伦理与登记、数据
add("eth_33_22", "eth", sprintf("outcomes of %d patients in an unrelated", es("CH1", "n") - n33), "推算：C1_estimates.csv CH1 n − C1_excl33.csv CH1 n（同原 eth_33）", "derived")
add("eth_ov22", "eth", sprintf("(including %s of the %s patients)", c27[4], c27[2]), "output_safe/U27b_feasibility.md｜重叠表「合计」行第 4 列 / 第 2 列（同原 eth_ov18）")
add("data_vdb22", "data", sprintf("we used the %s colorectal, gastric and pancreatic resections", n_(MT$VDB[[1]])), "M_VDB_meta.csv｜病例（同原 data_vdb5）")
# 方法 Q1、Q2、Q3 与 Software and code checks
add("m1_pub22", "m1", "post hoc, we applied the 2020 public version's definitions", "protocol/external/SOURCES.md｜封面：Version 2020（文献 20；同原 m1_pub20）", "date")
add("m1_six22", "m1", "(other source order, 2020 artifact rules, aggregation, 15-minute carry-forward)", "protocol/external/SOURCES.md｜封面：Version 2020（文献 20；r22 新写的「六种实现」定义，同 m1_pub22）", "date")
cons("m2_8_22", "m2", "8 degrees of freedom", "(8 df)"); cons("m2_boot22", "m2", "CIs came from 2,000 bootstrap resamples", "2,000")     # 同原 m3_8 的前一半、m2_boot
cons("m3_45_22", "m3", "the core set with 45–199 events", "45 to 199 events: core set")                                                   # 同原 m3_8 的后一半
add("msw_rver22", "msw", sprintf("Analyses used R %s.", RV50), "renv.lock｜\"R\": Version（同原 m3_rver20；补充材料 S2.5 同）", "citation")
# 结果 Q1
add("r1_ord22", "r1", sprintf("lowered it by %s points in the confirmation cohort (%s–%s across cohorts) and %s points in its arterial-line cases", f1(-ord[["C"]]), f1(min(-ord)), f1(max(-ord)), f1(separt)),
    "推算：M_<R0|C|VDB>_item1.csv｜(先各自沿用的 comp_flag − 规格的 comp_flag) / n；C 的动脉线同理（同原 r1_ord20）", "derived")
add("r1_fac22", "r1", sprintf("aggregation changed the flagged proportion most in the factorial analysis (%s–%s points; source rule and carry-forward limit, at most %s and %s)", f1(min(abs(res_p))), f1(max(abs(res_p))), f1(max(srcall)), f1(max(car))),
    "M_<R0|C|VDB>_item3_paths.csv｜f_*_*_0 → f_*_*_full、f_eng → f_spec、沿用 5 → 15｜net_diff（同原 r1_fac18）")
add("r1_k22", "r1", sprintf("agreed less with full resolution (kappa %s–%s) than the specification did with the engine (%s and %s in MOVER)", f3(min(k2)), f3(max(k2)), f3(kae[["C"]]), f3(kae[["R0"]])),
    "M_<R0|C|VDB>_item2.csv｜起点 0｜kappa（最小–最大）；M_<C|R0>_item1.csv｜引擎 >15 vs 规格 >15｜动脉线｜kappa（同原 r1_k18）")
add("r1_all22", "r1", sprintf("or %s–%s points among all cohort cases (derived from counts", f1(min(allc)), f1(max(allc))), "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例（同原 r1_all18）", "derived")
add("r1_snap22", "r1", sprintf("keeping one reading every 5 minutes changed the flagged proportion in arterial-line cases much less than aggregation: by %s points in the confirmation cohort (95%% CI %s), %s in the discovery cohort and %s in VitalDB",
    umin(sub(" .*$", "", SN[["C"]])), umin(sub("^[^(]*\\((.*)\\)$", "\\1", SN[["C"]])), umin(SN[["R0"]]), umin(SN[["VDB"]])), "U30（U42 更正后，J5）｜D-b 五分钟取点（>15）｜net difference in flagged proportion（同原 r1_snap20）")
add("r1_u30a22", "r1", sprintf("%s%%–%s%% of hypotensive minutes lost on aggregation fell in valid windows", f0(min(b1p)), f0(max(b1p))), "U30：U30_results_exact.md｜b1 占「B → 非 B」分钟的比例（同原 r1_u30a20）")
add("r1_ind22", "r1", sprintf("Under the specification (Fig. 2A), %s%% of confirmation-cohort cases were flagged, %s%% were not flagged regardless of uncovered time and %s%% were indeterminate (%s%% and %s%% in the discovery cohort and VitalDB)",
    f1(lowC), f1(nfC), f1(ind[["C"]]), f1(ind[["R0"]]), f1(ind[["VDB"]])), "M_<C|R0|VDB>_item4.csv｜规格组合｜全部｜>15｜标记比例下限（C）、一定不标记 / n（C）、无法确定比例（同原 r1_ind18）")
add("r1_fac15_22", "r1", sprintf("preferring the invasive source left %s%% indeterminate, against %s%% with the higher of the two values",
    f1(pp(i4("C", "f_eng_15_full", "动脉线", "无法确定比例"))), f1(pp(i4("C", "f_spec_15_full", "动脉线", "无法确定比例")))), "M_C_item4.csv｜f_eng_15_full、f_spec_15_full｜动脉线｜>15｜无法确定比例（同原 r1_fac15_18）")
add("r1_u35a22", "r1", sprintf("exposure data only; %s MOVER anesthetics and %s VitalDB cases with an arterial channel), %s%% and %s%% of cases were flagged under the specification approximation and %s%% and %s%% were indeterminate",
    n_(ev35("MOVER", "m1", "n")), n_(ev35("VDB", "m1", "n")), f1(sh35("MOVER", "m1", "flag")), f1(sh35("VDB", "m1", "flag")), f1(sh35("MOVER", "m1", "indet")), f1(sh35("VDB", "m1", "indet"))),
    paste(SRC35, "｜n；第 1 种：flag / n、indet / n（同原 r1_u35a18）"))
add("r1_u35b22", "r1", sprintf("The other five implementations changed the flagged proportion by %s to %s percentage points in MOVER and by %s to %s points in VitalDB (aggregation %s, 95%% CI %s to %s), where aggregation also raised the indeterminate proportion from %s%% to %s%%",
    sgp(-100 * max(dM$diff)), sgp(-100 * min(dM$diff)), sgp(-100 * max(dV$diff)), sgp(-100 * min(dV$diff)), sg1(agg[1]), sg1(agg[3]), sg1(agg[2]), f1(sh35("VDB", "m1", "indet")), f1(sh35("VDB", "m5", "indet"))),
    paste(SRC35, "｜第 2–6 种的 diff；聚合的整群区间；VitalDB 第 1、5 种 indet / n（同原 r1_u35b18）"))
add("r1_cf22", "r1", sprintf("A 15-minute instead of a 5-minute carry-forward limit changed the flagged proportion by less than %s point but lowered the indeterminate proportion from %s%% to %s%% in MOVER and from %s%% to %s%% in VitalDB",
    if (max(abs(dfl)) < 1) "1" else "（不成立）", f1(sh35("MOVER", "m1", "indet")), f1(sh35("MOVER", "m6", "indet")), f1(sh35("VDB", "m1", "indet")), f1(sh35("VDB", "m6", "indet"))),
    paste(SRC35, "｜第 1、6 种：indet / n；flag / n 之差的绝对值 <1 个百分点（同原 r1_cf20）"), "derived")
# 结果 Q2
add("r2_65b22", "r2", sprintf("the %d confirmation-cohort arterial-line patients flagged at full resolution but not after aggregation had medians of %s minutes below 65 mmHg at full resolution (concordantly unflagged, %s minutes; concordantly flagged, %s minutes), %s minutes below 55 mmHg and a longest episode of %s minutes",
    i2s("C", "flag_to_not"), fmin(med_of("C", G0, C65)), fmin(med_of("C", GN, C65)), fmin(med_of("C", GF, C65)), fmin(med_of("C", G0, C55)), fmin(med_of("C", G0, CEP))),
    "M_C_item2.csv｜起点 0｜flag_to_not；L_C_secondary_describe.csv｜三组的 <65、<55 分钟与最长发作（参照规则）的中位数（同原 r2_65b20）")
add("r2_v52_22", "r2", sprintf("the %d patients flagged only at full resolution (%d events), with a hypotension profile similar to that of the %d confirmation-cohort patients, had an estimated risk of %s%% (%s–%s%%), below that of concordantly unflagged (%s%%) and flagged patients (%s%%)",
    la("VDB", "secondary", G0, "n"), la("VDB", "secondary", G0, "事件"), i2s("C", "flag_to_not"), f1(pp(la("VDB", "secondary", G0, "标准化风险"))), f1(pp(la("VDB", "secondary", G0, "lo"))), f1(pp(la("VDB", "secondary", G0, "hi"))),
    f1(pp(la("VDB", "secondary", GN, "标准化风险"))), f1(pp(la("VDB", "secondary", GF, "标准化风险")))), "L_VDB_secondary_adjusted.csv｜只在参照规则下标记、一致未标记、一致标记｜n、事件、标准化风险、lo、hi（同原 r2_v52_18）；65 = M_C_item2.csv｜起点 0｜flag_to_not（同 r2_65b22）")
add("r2_frw22", "r2", sprintf("Of 2,000 VitalDB resamples, %d could not be fitted; resampling that kept every patient moved these limits by at most %s points", nf29, f1(max(dA6))),
    "U29d：U29d_results_exact_d3fix.md｜VitalDB, secondary contrast｜Registered 一列的 failures；A minus registered 的最大绝对值；2,000 = 方案的自助法次数（同原 r2_frw20）")
# 讨论
add("d_all22", "disc", sprintf("aggregation lowered the flagged proportion by %s–%s percentage points and the other order of combining sources by %s–%s points", f1(min(allc)), f1(max(allc)), f1(min(-ord)), f1(max(-ord))),
    "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例；来源顺序同 abs_order（同原 d_all20）", "derived")
add("d_u35_22", "disc", sprintf("implementations differed from the specification approximation by up to %s points in MOVER and %s in VitalDB, and the two databases differed by %s–%s points across implementations",
    f1(100 * max(abs(dM$diff))), f1(100 * max(abs(dV$diff))), f1(100 * min(B35$diff)), f1(100 * max(B35$diff))), paste(SRC35, "｜第 2–6 种 diff 的最大绝对值；BTW 的 diff（MOVER 减 VitalDB，最小–最大；同原 d_u35_20）"))
add("d_p4p22", "disc", "set this measure's scoring bands 2–5 points apart", "文献 27（mpog.org/p4p，ASPIRE 计分卡；作者截图核实：2020 年 80/85/90，2021 年 80/85/87；同原 d_p4p20）", "citation")
add("d_ind22", "disc", sprintf("cut the indeterminate proportion of the case pools to %s%% and %s%% (post hoc)", f1(sh35("MOVER", "m6", "indet")), f1(sh35("VDB", "m6", "indet"))), paste(SRC35, "｜第 6 种：indet / n（MOVER、VitalDB；同原 d_ind20）"))
# 记录：新 id 与被替换的原 id
writeLines(c("新 id\t节\t预期文字", vapply(Filter(function(k) grepl("22$", k$id), CK), function(k) paste(k$id, k$sec, k$phrase, sep = "\t"), "")), file.path("manuscript", "_v13_build", "U60_v8c_anchor.txt"), useBytes = TRUE)
