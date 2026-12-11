# ---------- U25e：核对清单的增改（R/U25e_number_check.R 把本文件插入到 R/U25b_number_check.R 的「运行核对」之前；原脚本不改） ----------
# 1. r5–r7 改写或删去的句子：删去旧预设，按 r7 的写法重写（数值的算法与来源不变）
DROP <- c("data_vdb", "r1_c", "r1_net_c", "r1_net_r0", "r1_net_v", "r1_exc", "r1_res", "r1_src", "r2_65", "r3_33", "r3_ev", "r3_m6", "r3_rev", "r3_d3", "r3_post", "r3_v52", "r3_fail", "d_d3", "d_ord", "d_ev", "t2_n", "t2_fl")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP %in% ids)); CK <- CK[!ids %in% DROP]
add("data_vdb5", "data", sprintf("(n = %s)", n_(MT$VDB[[1]])), "M_VDB_meta.csv｜病例")
add("r1_kap", "r1", sprintf("kappa %s–%s", f3(min(kap)), f3(max(kap))), "M_<R0|C|VDB>_item1.csv｜引擎 >15 vs 规格 >15｜全部｜kappa（最小–最大）")
v <- low("C"); add("r1_net_c5", "r1", sprintf("was %s percentage points lower under the specification (95%% CI %s–%s)", f1(v[1]), f1(v[2]), f1(v[3])), "M_C_item1.csv｜引擎 >15 vs 规格 >15｜全部｜−net_diff, −net_hi, −net_lo（×100）")
add("r1_res5", "r1", sprintf("aggregation changed the proportion by %s–%s points", f1(min(abs(res_p))), f1(max(abs(res_p)))), "M_<R0|C|VDB>_item3_paths.csv｜f_*_*_0 → f_*_*_full｜net_diff（最小–最大绝对值）")
add("r1_src5", "r1", sprintf("the source rule by %s–%s with aggregation but at most %s at full resolution", f1(min(src0)), f1(max(src0)), f1(max(srcf))), "M_<R0|C|VDB>_item3_paths.csv｜f_eng → f_spec（五分钟中位数 / 全分辨率）｜net_diff")
dif_rows <- rbind(X6[a == FALSE, .(x = R0, y = VDB)], X6[b == FALSE, .(x = C, y = VDB)])
add("r1_m6", "r1", sprintf("of %d MOVER–VitalDB comparisons, the direction differed in %d, all within %s points", 2 * nrow(M6), ndir, f1(pp(max(abs(c(dif_rows$x, dif_rows$y)))))),
    "M6_side_by_side.csv｜行数 × 2；两列「方向相同」为否的个数；推算：这 10 处两边估计值的最大绝对值（M_<p>_item*.csv 的精确净差）", "derived")
ovl <- M6[项 == "item2"]; n0 <- sum(ovl[["R0与VitalDB的CI重叠"]]); nC <- sum(ovl[["C与VitalDB的CI重叠"]]); stopifnot(nrow(ovl) == 5)
wd <- function(k) if (k == nrow(ovl)) sprintf("all %s", c("one", "two", "three", "four", "five")[k]) else c("none", "one", "two", "three", "four")[k + 1]
mv2 <- c(rg("R0"), rg("C"))
add("r1_d3db", "r1", sprintf("smaller in VitalDB (%s–%s points; MOVER %s–%s), with CIs overlapping the discovery cohort's at %s window starts and the confirmation cohort's at %s", f1(rg("VDB")[1]), f1(rg("VDB")[2]), f1(min(mv2)), f1(max(mv2)), wd(n0), wd(nC)),
    "M_<VDB|R0|C>_item2.csv｜五个起点｜−net_diff（最小–最大）；M6_side_by_side.csv｜item2 的两列「CI 重叠」为是的个数")
add("r2_65b", "r2", sprintf("Of the %d arterial-line patients flagged at full resolution but not after aggregation, %d had 10–20 engine minutes and their median lowest MAP was %s mmHg", i2s("C", "flag_to_not"), i2s("C", "near_flag_to_not"), f0(mm)),
    "M_C_item2.csv｜起点 0｜flag_to_not、near_flag_to_not；L_C_secondary_describe.csv｜只在参照规则下标记｜最低一分钟 MAP 中位数")
o2 <- LO("C", "secondary"); add("r2_orsec", "r2", sprintf("the ratio of the two flags' ORs was %s (%s–%s)", f2(o2$OR_比), f2(o2$OR_比_lo), f2(o2$OR_比_hi)), "L_C_secondary_flag_or.csv｜OR_比、OR_比_lo、OR_比_hi")
add("r2_post", "r2", sprintf("were %s%% and %s%% in the discovery cohort and %s%% and %s%% in VitalDB", f1(pp(la("R0", "primary", "一致标记", "标准化风险"))), f1(pp(la("R0", "primary", "一致未标记", "标准化风险"))),
    f1(pp(la("VDB", "primary", "一致标记", "标准化风险"))), f1(pp(la("VDB", "primary", "一致未标记", "标准化风险")))), "L_<R0|VDB>_primary_adjusted.csv｜一致标记、一致未标记｜标准化风险")
add("r2_v52", "r2", sprintf("(n = %d, %d events) had an estimated risk of %s%% (%s–%s%%), below the estimates for both concordant groups (%s%% and %s%%)", la("VDB", "secondary", "只在参照规则下标记", "n"), la("VDB", "secondary", "只在参照规则下标记", "事件"),
    f1(pp(la("VDB", "secondary", "只在参照规则下标记", "标准化风险"))), f1(pp(la("VDB", "secondary", "只在参照规则下标记", "lo"))), f1(pp(la("VDB", "secondary", "只在参照规则下标记", "hi"))),
    f1(pp(la("VDB", "secondary", "一致未标记", "标准化风险"))), f1(pp(la("VDB", "secondary", "一致标记", "标准化风险")))), "L_VDB_secondary_adjusted.csv｜三组｜n、事件、标准化风险、lo、hi")
add("r2_fail", "r2", sprintf("Up to %s%% of VitalDB resamples failed", f0(100 * vf / 2000)), "L_VDB_<primary|secondary>_adjusted.csv｜bootstrap_failed 的最大值 / 2,000（取整）")
# U29d 一句：数字取自 U29d 的结果（manuscript/_supp_parts/U29d_results_exact.md 的表，由 R/U29d_finalize.R 从两次逐字节相同的运行写出）
UD <- readLines(file.path("manuscript", "_supp_parts", "U29d_results_exact.md"), encoding = "UTF-8", warn = FALSE)
ud_tabs <- split(seq_along(UD), cumsum(!grepl("^[|]", UD)))
ud_tabs <- lapply(ud_tabs[vapply(ud_tabs, function(i) sum(grepl("^[|]", UD[i])) > 2, TRUE)], function(i) { r <- UD[i][grepl("^[|]", UD[i])]; cl <- lapply(strsplit(r, "|", fixed = TRUE), function(z) trimws(z[-1]))
  d <- as.data.table(do.call(rbind, cl[-(1:2)])); setnames(d, cl[[1]][seq_len(ncol(d))]); d })
ud_tabs <- ud_tabs[vapply(ud_tabs, function(d) any(grepl("^Method A", names(d))), TRUE)]; stopifnot(length(ud_tabs) == 12)                       # 6 项对比 × （标准化风险表、OR 表）
lastnum <- function(s) as.numeric(sub("^.*; *([0-9,]+)$", "\\1", gsub(",", "", s)))
failA <- vapply(seq(1, 12, 2), function(k) max(lastnum(ud_tabs[[k]][["Method A: 95% CI; failures"]]), lastnum(ud_tabs[[k + 1]][["Method A: 95% CI; failures"]])), 0)
pair <- function(v) { v <- v[grepl("/", v)]; abs(as.numeric(unlist(strsplit(gsub("[+]", "", v), " / ", fixed = TRUE)))) }
dA <- unlist(lapply(ud_tabs[seq(1, 12, 2)], function(d) pair(d[["A minus registered, lower / upper (pp)"]])))
riskB <- ud_tabs[seq(1, 12, 2)][vapply(ud_tabs[seq(1, 12, 2)], function(d) "B minus registered, lower / upper (pp)" %in% names(d), TRUE)]; stopifnot(length(riskB) == 2)
dB <- unlist(lapply(riskB, function(d) { r <- d[grepl("^[0-9]", d[["Method B: risk, % (95% CI); failures"]])]
  c(pair(r[["B minus registered, lower / upper (pp)"]]), abs(as.numeric(sub(" .*$", "", r[["Method B: risk, % (95% CI); failures"]])) - as.numeric(sub(" .*$", "", r[["Registered: risk, % (95% CI); failures"]])))) }))
add("r2_u29d", "r2", sprintf("(%d of %s failures) moved interval limits by at most %s percentage points, and merging ASA 3–5 by at most %s", sum(failA), n_(length(failA) * 2000), f1(max(dA)), f1(max(dB))),
    "U29d：manuscript/_supp_parts/U29d_results_exact.md｜方法 A 的重抽失败数（6 项对比 × 2,000 次）；已报告组「A minus registered」的最大绝对值；方法 B（ASA 合并为 1–2、3–5）估计值与上下限之差的最大绝对值（百分点）")
add("r2_asa45", "r2", "one or two ASA 4–5 patients were not drawn", "U29c 诊断（补充材料 S12.2）与 S12.3 的直接计数：VitalDB 完整病例中 ASA 4–5 为 1 或 2 人（两个对比）；ASA 类别 4–5 取自方案 §4 的协变量定义", "derived")
add("m2_asa35", "m2", "in VitalDB with ASA 3–5 merged", "U29d 计划 protocol/U29d_plan.md 与结果：方法 B 把 ASA 合并为 1–2、3–5", "derived")
add("r3_33b", "r3", sprintf("after excluding the %d screened patients, the estimate was %s and P was %s", es("CH1", "n") - n33, f2(e33[hyp == "CH2"]$or), f3(e33[hyp == "CH2"]$p)), "C1_excl33.csv｜CH2｜or、p；33 = CH1 n 之差")
i30 <- rdc("C1_i30.csv")
add("r3_i30", "r3", sprintf("(ΔAIC %s and %s), and the composite OR per 10 minutes was %s (%s–%s; P = %s)", sg1(i30[outcome == "O2"]$delta_aic), sg1(i30[outcome == "O4"]$delta_aic), f2(es("O4", "or")), f2(es("O4", "lo")), f2(es("O4", "hi")), f3(es("O4", "p"))),
    "C1_i30.csv｜O2、O4｜delta_aic（≥30 分钟指示 − 线性分钟，负值为指示较好；U29b B4）；C1_estimates.csv｜O4｜or、lo、hi、p")
cons("r3_ge30", "r3", "≥30-minute indicator", "≥30-minute indicator")
add("d_ev5", "disc", sprintf("E-values were %s for O1 and %s for O2 (confidence limits %s and %s)", f2(ev[outcome == "O1"]$e_point), f2(ev[outcome == "O2"]$e_point), f2(ev[outcome == "O1"]$e_ci), f2(ev[outcome == "O2"]$e_ci)), "C1_evalues.csv｜O1、O2｜e_point、e_ci")
cons("d_ge30", "disc", "≥30-minute indicator", "≥30-minute indicator"); cons("d_30thr", "disc", "a 30-minute threshold", "≥30-minute indicator"); cons("d_5min", "disc", "one reading every 5 minutes", "5-minute")
cons("m1_every5", "m1", "every 5 minutes", "5-minute"); cons("m3_19b", "m3", "(19 degrees of freedom", "(19 df)")
add("t2_n5", "t2", paste("| **Five-minute median aggregation, arterial-line cases** |", row3(function(p) sprintf("n = %s", n_(i2s(p, "n"))))), "M_<p>_item2.csv｜起点 0｜n")
add("t2_fl5", "t2", paste("| Flagged, full resolution → aggregation, % |", row3(function(p) sprintf("%s → %s", f1(100 * i2s(p, "ref_flag") / i2s(p, "n")), f1(100 * i2s(p, "comp_flag") / i2s(p, "n"))))), "M_<p>_item2.csv｜起点 0｜ref_flag、comp_flag / n")
for (s in names(SECS)) lab(paste0("sf2_", s), s, "Supplementary File 2")
# 2. 补充材料 S3–S5 的说明段（指令第 1 项）：数字对应到原稿（补充材料 v4 中原样收录的发现队列报告与登记分析的表）或结果文件
S4V <- readLines(file.path("manuscript", "supplement_v4.md"), encoding = "UTF-8", warn = FALSE); FC <- readLines(file.path("manuscript", "flow_counts.md"), encoding = "UTF-8", warn = FALSE)
v4l <- function(pat) { l <- grep(pat, S4V, value = TRUE, fixed = TRUE); stopifnot(length(l) >= 1); l[1] }
grab <- function(line, re) { m <- regmatches(line, regexec(re, line, perl = TRUE))[[1]]; stopifnot(length(m) >= 2); m[-1] }
add("s3_730", "s3p", sprintf("comprised %s MOVER patients", n_(MT$R0[[1]])), "M_R0_meta.csv｜病例")
ev0 <- as.numeric(grab(grep("^[|] Primary outcome events", FC, value = TRUE), "[|] ([0-9]+) / ([0-9]+) [|]")); stopifnot(ev0[2] == MT$R0[[1]])
add("s3_183", "s3p", sprintf("(%d events, %s%%)", ev0[1], f1(100 * ev0[1] / ev0[2])), "manuscript/flow_counts.md｜Primary outcome events｜183 / 730（百分比由此算出）")
pv <- grab(v4l("The pre-specified primary analysis was the spline model, with the overall test of the spline terms (P = "), "overall test of the spline terms \\(P = ([0-9.]+)\\)")
add("s3_p", "s3p", sprintf("The overall spline test gave P = %s", pv), "补充材料 v4 S4.4（发现队列原稿）｜overall test of the spline terms (P = …)")
dur <- grab(v4l("Removing log case duration increased them in both cohorts"), "in MOVER from ([0-9.]+) \\(([0-9.]+)–([0-9.]+)\\) to ([0-9.]+) \\(")
add("s3_or", "s3p", sprintf("the linear OR per 10 minutes was %s (95%% CI %s–%s); without adjustment for case duration it was %s", dur[1], dur[2], dur[3], dur[4]), "补充材料 v4 S4.2「Sensitivity models without case duration or ASA class」（模块 v2.0 敏感性模型，表 S5.5s）｜MOVER from … to …")
cons("s3_aic", "s3p", "(ΔAIC +10.6)", "ΔAIC +10.6"); cons("s3_15", "s3p", "15 minutes or more", "15 minutes or more"); cons("s3_65", "s3p", "65 mmHg", "65 mmHg"); cons("s3_10", "s3p", "per 10 minutes", "per 10 minutes"); cons("s3_95", "s3p", "95% CI", "95%")
vb <- grab(v4l("In the VitalDB primary population (n = "), "\\(n = ([0-9,]+); [0-9]+ events\\)")
pm <- grab(v4l("| Primary: common minimal model |"), "^[|] Primary: common minimal model [|] [^|]+ [|] ([0-9.]+) \\(([0-9.]+)–([0-9.]+)\\) [|] [^|]+ [|] ([a-z]+) [|]$")   # U32 第 1 项之 9：改为主要比较（共同最小模型）的 VitalDB OR 与分类
add("s4_vdb", "s4p", sprintf("(n = %s; OR per 10 minutes %s, %s–%s, common minimal model; classified %s)", vb[1], pm[1], pm[2], pm[3], pm[4]),
    "补充材料 v4 S4.2「Module B」（原稿）｜n；表「Module B: primary comparison」的「Primary: common minimal model」行｜VitalDB OR (95% CI) 与分类")
ma <- grab(v4l("First batch: the Module A populations (MOVER n = "), "\\(MOVER n = ([0-9,]+); VitalDB n = ([0-9,]+)\\)")
add("s4_na", "s4p", sprintf("(MOVER n = %s; VitalDB n = %s)", ma[1], ma[2]), "补充材料 v4 S5.3（表 S5.3a 的注）｜Module A populations")
rt <- grab(v4l("For the primary estimand, the ratio of ORs under D3 to the reference was "), "was ([0-9.]+) \\(95% CI [0-9.–]+\\) in MOVER and ([0-9.]+) \\(")
add("s4_rt", "s4p", sprintf("(ratios %s and %s)", rt[1], rt[2]), "补充材料 v4 S4.2「Module A」（原稿）｜ratio of ORs under D3 to the reference")
cx <- as.numeric(grab(v4l("of patients were classified on the other side of a 15-minute cut-off"), "and ([0-9.]+)% \\(MOVER\\) and ([0-9.]+)% \\(VitalDB\\) of patients were classified"))
add("s4_78", "s4p", sprintf("moved %s%%–%s%% of patients across a 15-minute cut-off", f0(min(cx)), f0(max(cx))), "补充材料 v4 S4.2「Measurement error introduced by processing」（原稿）｜7.8%（MOVER）与 7.0%（VitalDB），取整")
cons("s4_10", "s4p", "per-10-minute", "per 10 minutes"); cons("s4_10b", "s4p", "per 10 minutes", "per 10 minutes"); cons("s5_15", "s5p", "15-minute", "15 minutes")
# ---------- 运行核对 ----------
