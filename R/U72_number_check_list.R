# ---------- U72（v18 试组装第 1 步「数字」与第 8 步）：V8c 清单补到 v18-pre（r30b）（R/U72_number_check.R 把本文件插入到 U69 清单之后、「运行核对」之前；原清单不改） ----------
# 按 U69 为止的清单先在 v18-pre 上跑一次（2026-11-15 17:30，manuscript/_v18_build/U72_v8c_firstrun_without_list.txt）：65 条预期文字因作者改写正文（r28–r30）而找不到，248 个数字没有对应。
# 原则同 U48–U69：数字的定义、来源与算法不变，只把预期文字换成 r30b 的句子。做法（重锚）：rb() 取原核对已经算出的预期文字，换成 r30b 中的对应片段，
#   断言片段中的每个数都在原预期文字中出现（数由原来的算法算出，不另算）；一句拆成两句的，复制原核对（新 id 加 a、b）；新 id 以 _r30 结尾。
#   删去的核对（r30b 中句子已不在）：r1_rng18（47.9% 一句；该数只在表 2，由 t2_pf 核对）、d_all_r25（讨论中 3.4–4.5 与 1.8–2.7 一句）、abs_rng_r26（摘要 1.8–4.5 一句）；
#   abs_ch2_r26、d_ch2_r26：r30b 改报 CH2 的区间而不是 P，另加核对（同一来源：C1_estimates.csv 与 C1_excl33.csv 的 CH2 一行）
nums72 <- function(s) regmatches(s, gregexpr("[0-9]+(?:[.,][0-9]+)*", s, perl = TRUE))[[1]]
REB72 <- character()
rb <- function(id, frag, newid = paste0(id, "_r30"), keep = FALSE, sec = NULL) {                       # sec：复制到另一节时给出（同一个数在 r30b 的另一节又出现）
  k <- which(vapply(CK, `[[`, "", "id") == id); stopifnot(length(k) == 1)
  old <- CK[[k]]$phrase; nn <- nums72(frag); no <- nums72(old)
  if (!all(nn %in% no)) stop("重锚的片段中有原预期文字没有的数：", id, "：", paste(setdiff(nn, no), collapse = " "))
  ck <- CK[[k]]; ck$id <- newid; ck$phrase <- frag; if (!is.null(sec)) ck$sec <- sec; REB72 <<- c(REB72, paste(id, newid, old, frag, sep = "\t"))
  if (keep) CK[[length(CK) + 1]] <<- ck else CK[[k]] <<- ck }
DROP30 <- c("r1_rng18", "d_all_r25", "abs_rng_r26", "abs_ch2_r26", "d_ch2_r26")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP30 %in% ids), !any(grepl("_r30[ab]?$", ids))); CK <- CK[!ids %in% DROP30]
# 摘要
rb("abs_order", "reduced the proportion flagged by 1.8–2.7 points overall")
rb("abs_ch3a", "1.09 (1.03–1.17) for non-home discharge")
rb("abs_u35n", "extended the comparison to 49,956 eligible MOVER anesthetics and 3,544 VitalDB cases with arterial channels")
rb("abs_ind18", "The specification approximation left 18%–22% of cohort cases indeterminate")
rb("abs_u35d18", "differences from the approximation reached 1.8 points in MOVER and 5.8 in VitalDB")
rb("abs_ch1_18", "Odds ratios per 10 minutes were 1.12 (95% CI 1.06–1.19)")
rb("abs_snap_r23", "retaining one reading every 5 minutes reduced it by 0.3–4.4 points (post hoc)")
add("abs_ch2_r30", "abs", sprintf("(%s, %s–%s; %s, %s–%s after excluding %d screened patients)", f2(es("CH2", "or")), f2(es("CH2", "lo")), f2(es("CH2", "hi")), f2(x33$or), f2(x33$lo), f2(x33$hi), es("CH1", "n") - n33),
    "C1_estimates.csv｜CH2｜or、lo、hi；C1_excl33.csv｜CH2｜or、lo、hi；33 = C1_estimates.csv CH1 n − C1_excl33.csv CH1 n（同原 abs_ch2_r26 与 r3_33b_r25 的来源）")
# 方法
rb("eth_d38", "(version 3.0; osf.io/u49w2) on 23 October 2026")
rb("eth_33_22", "had included 33 confirmation-cohort patients")
rb("eth_ov22", "(1,421 of 1,690 patients)")
rb("data_vdb22", "the 1,363 colorectal, gastric and pancreatic resections")
rb("m1_pub22", "we applied the definitions in the 2020 public version")
rb("m1_six22", "(source order, 2020 artifact rules, aggregation or 15-minute carry-forward)")
rb("m3_33", "excluded the 33 screened patients")
# 结果（开头一段）
rb("res_1_18", "Of 1,690 confirmation-cohort patients")
rb("res_o_r25", "O1 occurred in 423 (25.0%), including <11 who died in hospital", newid = "res_o_r30a", keep = TRUE)
rb("res_o_r25", "O2 occurred in 73 of 1,680–1,689 survivors (4.3%), O3 in 30 patients (1.8%) and O4 in 97 (5.7%)", newid = "res_o_r30b")
# 结果 Q1
rb("r1_net_c5", "the specification flagged 1.7 percentage points fewer cases than the engine (95% CI 0.9–2.4)")
rb("r1_ord22", "reduced the flagged proportion by 2.7 points in this cohort (range across cohorts, 1.8–2.7) and by 8.4 points among its arterial-line cases")
rb("r1_fac22", "aggregation changed the flagged proportion by 6.3–14.6 points; the source rule and carry-forward limit changed it by at most 3.4 and 1.5 points")
rb("r1_k_r23", "(kappa 0.695–0.835) was lower than between the specification and engine (0.910 and 0.917 in MOVER)")
rb("r1_d3", "by 11.6 (95% CI 9.0–14.6), 10.3 and 6.3 points in the confirmation, discovery and VitalDB cohorts")
rb("r1_all_r23", "the reductions were 3.4–4.5 points (Supplement S11)")
rb("r1_g1_r26", "65 confirmation-cohort cases that lost the flag after aggregation, 48 (73.8%) became indeterminate")
rb("r1_snap_r25", "reduced the flagged proportion less than median aggregation (0.3–4.4 points among arterial-line cases; Supplement S11)")
rb("r1_u30a22", "lost to aggregation, 82%–89% fell in valid windows")
rb("r1_ind22", "28.9% of confirmation-cohort cases were flagged, 52.1% were not flagged regardless of uncovered time, and 19.1% were indeterminate", newid = "r1_ind_r30a", keep = TRUE)
rb("r1_ind22", "Indeterminate proportions were 18.4% in the discovery cohort and 22.2% in VitalDB", newid = "r1_ind_r30b")
rb("r1_d1_r26", "Even with ≥90% coverage under the engine rules, 17%–21% of cases across cohorts were indeterminate")
rb("r1_u3412", "fell a median of 7 minutes short of the 15-minute limit (5 minutes or less in 39%)", newid = "r1_u34_r30a", keep = TRUE)
rb("r1_u3412", "In 51% of indeterminate confirmation-cohort cases, the longest interval between readings was 5–10 minutes", newid = "r1_u34_r30b")
rb("r1_vdb49_r23", "49% of indeterminate cases had uncovered time only after the last reading")
rb("r1_g2_r26", "172 of 2,010 operations (8.6%) for the confirmation cohort and 57 of 823 (6.9%)")
rb("r1_fac15_22", "44.2% were indeterminate when invasive readings took priority, compared with 1.1% when the higher value was used")
rb("r1_u35a22", "the specification flagged 25.3% of 49,956 eligible MOVER anesthetics and 32.4% of 3,544 VitalDB cases with an arterial channel; 12.1% and 15.8%, respectively, were indeterminate")
rb("r1_u35b22", "the other five implementations changed the flagged proportion by −1.8 to +1.0 points in MOVER and −5.8 to +1.8 in VitalDB", newid = "r1_u35b_r30a", keep = TRUE)
rb("r1_u35b22", "aggregation (−5.8 points; 95% CI −6.7 to −5.0) also raised the indeterminate proportion from 15.8% to 28.2%", newid = "r1_u35b_r30b")
rb("r1_cf22", "Extending carry-forward from 5 to 15 minutes changed the flagged proportion by less than 1 point but lowered the indeterminate proportion from 12.1% to 2.1% in MOVER and from 15.8% to 0.6% in VitalDB")
# 结果 Q2
rb("r2_n_r25", "disagreed for 46, 18 and 31 patients")
rb("r2_risk_r25", "was 30.6% among patients flagged by both rules and 22.4% among those flagged by neither")
rb("r2_or18", "with the engine flag was 1.54 (1.18–2.01)")
rb("r2_or_r25", "1.54 (1.18–2.01), 0.95 (0.63–1.45) and 1.13 (0.84–1.50) in the confirmation, discovery and VitalDB cohorts")
rb("r2_min_r25", "ranged from 17 to 21 minutes across cohorts")
rb("r2_sec_r26", "46.5% (36.1%–56.8%", newid = "r2_sec_r30a", keep = TRUE)
rb("r2_sec_r26", "(45.4%) than that for patients flagged by neither (31.9%)", newid = "r2_sec_r30b", keep = TRUE)
rb("r2_sec_r26", "21.1% (10.8%–32.4%; 52 patients), below both comparison groups (33.0% and 29.0%)", newid = "r2_sec_r30c")
add("r2_crude_r30", "r2", sprintf("crude risk %s%%, %d of %d patients", f1(100 * s2("C", G0, "事件") / s2("C", G0, "n")), s2("C", G0, "事件"), s2("C", G0, "n")),
    "L_C_secondary_adjusted.csv｜只在参照规则下标记｜事件、n（粗风险 = 事件 / n，推得；同 r2_sec_r26 的组）", "derived")
rb("r2_r0_r25", "the 33 discovery-cohort patients were too few")
rb("r2_ratio_r25", "were 0.83, 1.18 and 1.21 in the confirmation, discovery and VitalDB cohorts")
rb("r2_frw_r25", "Of 2,000 VitalDB resamples, 745 failed for risks", newid = "r2_frw_r30a", keep = TRUE)
rb("r2_frw_r25", "shifted risk interval limits by at most 0.9 points", newid = "r2_frw_r30b")
# 结果 Q3
rb("r3_holm18", "with thresholds of 0.025 and 0.05")
rb("r3_ch3a", "(OR 1.09, 1.03–1.17; P = 0.006)")
rb("r3_ch2", "1.07 per 10 minutes, 1.00–1.14; likelihood-ratio P = 0.036)")
rb("r3_33b_r25", "Excluding the 33 screened patients gave an OR of 1.06 (0.99–1.13); P = 0.071")
rb("r3_005_r25", "exceeded the 0.05 threshold")
rb("r3_ch3b18", "CH3b was skipped because O3 had 30 events, fewer than the 45 required; the exploratory OR was 1.03 (0.92–1.11)")
rb("r3_cr18", "OR ratios ranged from 0.92 to 1.02; all CIs included 1 (CH1: 1.02, 0.94–1.10")
rb("r3_aic18", "(ΔAIC 0.1; 2.7 for the >15-minute indicator")
rb("r3_u3212", "(CH1: 1.23, 1.17–1.29")
# 讨论
rb("d_u35_r26", "differed from the specification approximation by at most 1.8 percentage points")
rb("d_gi_r26", "operations accounted for 34.1% of the confirmation cohort")
rb("d_pan_r25", "49% of flagged and 12% of unflagged discovery cases (Supplement S11)")
rb("d_nonel18", "48 of 1,690 were non-elective")
rb("d_ev_r26", "1.31 for O1 and 1.41 for O2")
add("d_ch2_r30", "disc", sprintf("(CH2 OR %s, %s–%s; %s, %s–%s after excluding %d screened patients)", f2(es("CH2", "or")), f2(es("CH2", "lo")), f2(es("CH2", "hi")), f2(x33$or), f2(x33$lo), f2(x33$hi), es("CH1", "n") - n33),
    "C1_estimates.csv｜CH2｜or、lo、hi；C1_excl33.csv｜CH2｜or、lo、hi；33 = C1_estimates.csv CH1 n − C1_excl33.csv CH1 n（同原 d_ch2_r26 的来源）")
# 表 2
rb("t2_pf", "| Flagged proportion under the specification, indeterminate cases counted as not flagged – as flagged, % | 28.9–47.9 | 36.3–54.7 | 34.8–57.0")
# Box S1（补充材料 S11.7；改动稿 S-1）
rb("b3_res", "Five-minute median aggregation lowered the flagged proportion by 11.6 points in confirmation-cohort arterial-line cases")
rb("b3_db_r26", "difference between the two databases ranged from 3.07 to 8.75 points with the implementation alone")
# 第二次运行（重锚之后）还有 38 个数没有对应：r30b 在别处重复的数（复制已有的核对，片段的数仍须在原预期文字中）、方案常数（cons）、编号与年份（lab）与三个新出现的数（5.9、320、753）
rb("r1_u35b_r30a", "neither shifted the proportion flagged by more than 1.8 percentage points", newid = "abs_u35c_r30", keep = TRUE, sec = "abs")   # 结论：病例池中两种改动的最大绝对差
rb("r1_u35b_r30a", "lowered the flagged proportion by 1.8 points in that pool", newid = "d_u35agg_r30", keep = TRUE, sec = "disc")              # 讨论：聚合在 MOVER 病例池 −1.8（图 2B：25.3 → 23.5）
rb("r1_d3_r30", "versus 6.3–11.6 points in arterial-line cases across cohorts", newid = "d_d3_r30", keep = TRUE, sec = "disc")
rb("t2_mod", "Under the specification, 46.4% of arterial-line and 20.8% of other confirmation-cohort cases were flagged (56.6% and 20.5% in the discovery cohort, 39.3% and 29.4% in VitalDB", newid = "b3_mod_r30", keep = TRUE, sec = "box")
rb("r1_u35a22_r30", "case pools: 49,956 eligible adult anesthetics in MOVER and 3,544 VitalDB cases with an arterial channel", newid = "b3_pool_r30", keep = TRUE, sec = "box")
rb("r1_u35b_r30a", "and by 1.8 points in the eligible MOVER case pool", newid = "b3_agg18_r30", keep = TRUE, sec = "box")
cons("intro_15_r30", "intro", "states 15 minutes or more in its description but more than 15 in its numerator", c("15 minutes"))
lab("intro_2027_r30", "intro", "beginning with the 2027 performance year")                                                       # 年份（文献 8 的事实），不是结果
lab("eth_ph_r30", "eth", "CS18 第 2 节，约 30 词")                                                                                   # 作者占位中的说明文字（[待确认…] 之内）
cons("data_10_50_r30", "data", "operations with fewer than 10 intraoperative blood-pressure readings or less than 50% coverage", c("10", "50%"))
cons("m1_eng15_r30", "m1", "carried each reading forward for up to 15 minutes", c("15 minutes"))
cons("m1_spec15_r30", "m1", "flagged cases exceeding 15 cumulative minutes of hypotension", c("15 minutes"))
lab("msw_r_r30", "msw", "We used R 4.6.1")
cons("m2_boot_r30", "m2", "with CIs from 2,000 bootstrap resamples", "2,000")
cons("m3_45_r30", "m3", "We removed hypotheses with fewer than 45 events", "45 to 199 events: core set")
lab("m3_1_r30", "m3", "An interval including 1 indicated compatibility")
cons("r1_snap5_r30", "r1", "retaining one reading every 5 minutes", c("5 minutes"))
lab("r2_ci1_r30", "r2", "all CIs included 1")
lab("r2_asa_r30", "r2", "combining ASA classes 3–5")
lab("d_asa_r30", "disc", "ASA class 3–5 was most common")
lab("d_band_r30", "disc", "the 2–5 points between a regional pay-for-performance program's scoring bands")                     # 文献 28 的计分档（补充材料 S11.6，改动稿 S-13）之间的距离
cons("m1_sens15_r30", "m1", "A sensitivity analysis used at least 15 minutes", c("15 minutes", "≥15"))
cons("m1_fac15_r30", "m1", "carry-forward limit (15 or 5 minutes)", c("15 minutes", "5 minutes"))                     # 常数与结果类按原样（fixed）查找；lab 为正则
cons("m1_u44lim_r30", "m1", "compared 5- and 15-minute arterial-only carry-forward", c("5 minutes", "15 minutes"))
cons("m1_alt15_r30", "m1", "aggregation or 15-minute carry-forward", c("15 minutes"))
cons("m1_h15_r30", "m1", "If H > 15, the case was flagged regardless of uncovered time", c("15 minutes"))
cons("m1_hu15_r30", "m1", "If H + U ≤ 15, it was not flagged regardless", c("15 minutes"))
cons("t2_cf5_r30", "t2", "carries readings forward for up to 5 minutes", c("5 minutes"))
cons("t2_boot_r30", "t2", "CIs use 2,000 patient-level bootstrap resamples", "2,000")
SUP72 <- readLines(file.path("manuscript", "supplement_v18pre.md"), encoding = "UTF-8", warn = FALSE)
n59 <- SUP72[startsWith(SUP72, "*Note.* Two estimates of aggregation in the same 320 arterial-line patients of the discovery cohort.")]; stopifnot(length(n59) == 1)
x59 <- regmatches(n59, regexec("same ([0-9]+) arterial-line patients .* reports a net change of -([0-9.]+) percentage points", n59))[[1]]; stopifnot(length(x59) == 3)
add("r1_u59_r30", "r1", sprintf("An earlier post hoc rule set gave a reduction of %s points in the same %s discovery-cohort cases", x59[3], x59[2]),
    "补充材料 S11.1 的说明（两种聚合估计）：post hoc set 2 的表 S5.2d（在线档案 A12.12）净变化 −5.9 个百分点；同一批 320 例动脉线病例（= 表 2 发现队列 n = 320）", "derived")
r753 <- SUP72[startsWith(SUP72, "| Ratio of ORs (comparison / reference) | 1.21 (0.98–1.49); ")]; stopifnot(length(r753) == 1); n753 <- sub("^\\| Ratio of ORs \\(comparison / reference\\) \\| 1\\.21 \\(0\\.98–1\\.49\\); ([0-9]+) \\|.*$", "\\1", r753); stopifnot(grepl("^[0-9]+$", n753))   # 第一格（登记的结果）的失败数
add("r2_or753_r30", "r2", sprintf("and %s for ORs", n753), "补充材料 S12.1（VitalDB 次要对比，模块 L 的 OR 之比一行）：失败的重抽样数（Ratio of ORs 一格的分号之后）", "derived")
# 记录：重锚（原 id、新 id、原预期文字、r30b 的片段）
writeLines(c("原 id\t新 id\t原预期文字\tr30b 的片段", REB72, "", paste("删去的原 id：", paste(DROP30, collapse = "、"))), file.path("manuscript", "_v18_build", "U72_v8c_anchor.txt"), useBytes = TRUE)
