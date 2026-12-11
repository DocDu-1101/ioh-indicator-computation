# ---------- U25f：核对清单的增改（R/U25f_number_check.R 把本文件插入到 U25e 清单之后、「运行核对」之前；原脚本不改） ----------
# 1. r8 改写或删去的句子：删去旧预设，按 r8 的写法重写（数值的算法与来源不变）
DROP8 <- c("eth_730", "eth_d1", "eth_d2", "eth_d3", "res_min", "r1_eng", "r1_fac", "r2_37", "r2_spx", "d_all", "r1_src5", "r1_m6", "r1_d3db", "r2_65b", "r2_orsec", "r2_post", "r2_v52", "r2_fail", "r2_u29d", "d_ev5")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP8 %in% ids)); CK <- CK[!ids %in% DROP8]
add("eth_7308", "eth", sprintf("The discovery analysis (%s MOVER patients)", n_(MT$R0[[1]])), "M_R0_meta.csv｜病例")
od8 <- Sys.getlocale("LC_TIME"); invisible(Sys.setlocale("LC_TIME", "C"))
add("eth_d38", "eth", sprintf("(version 3.0; osf.io/u49w2) was registered on %s", ddmy("U29：OSF v3.0 登记记录")), "deviations.md｜v3.0 登记记录行的日期；方案文件名 v3.0", "date")
invisible(Sys.setlocale("LC_TIME", od8))
cons("eth_pn", "eth", "PhysioNet (version 1.0.0)", "PhysioNet version 1.0.0")
add("r1_eng8", "r1", sprintf("Under the engine, which discards cuff readings in arterial-line cases, %s%% were indeterminate (%s%% of arterial-line cases, against %s%% when the higher of two values was used)",
    f1(pp(i4("C", "引擎组合", "全部", "无法确定比例"))), f1(pp(i4("C", "引擎组合", "动脉线", "无法确定比例"))), f1(pp(i4("C", "f_spec_15_full", "动脉线", "无法确定比例")))),
    "M_C_item4.csv｜引擎组合｜全部、动脉线；f_spec_15_full（全分辨率、沿用 15 分钟、取较高值）｜动脉线｜>15｜无法确定比例")
add("r2_378", "r2", sprintf("(%d of the %d flagged only by the engine had 10–20 engine minutes)", i1("C", C_ALL, "全部", "near_flag_to_not"), i1("C", C_ALL, "全部", "flag_to_not")), "M_C_item1.csv｜引擎 >15 vs 规格 >15｜全部｜near_flag_to_not、flag_to_not")
add("d_all8", "disc", sprintf("hypotension by %s–%s points, and the order of combining sources by %s–%s points", f1(min(allc)), f1(max(allc)), f1(min(-ord)), f1(max(-ord))),
    "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例；顺序同 abs_order", "derived")
add("r1_src8", "r1", sprintf("the source rule by %s–%s only with aggregation (at most %s otherwise)", f1(min(src0)), f1(max(src0)), f1(max(srcf))), "M_<R0|C|VDB>_item3_paths.csv｜f_eng → f_spec（五分钟中位数 / 全分辨率）｜net_diff")
add("r1_d3db8", "r1", sprintf("where CIs overlapped the discovery cohort's at %s window starts and the confirmation cohort's at %s", wd(n0), wd(nC)), "M6_side_by_side.csv｜item2 的两列「CI 重叠」为是的个数")
add("r2_65b8", "r2", sprintf("Of the %d arterial-line patients flagged at full resolution but not after aggregation, %d had 10–20 engine minutes; their median lowest MAP was %s mmHg", i2s("C", "flag_to_not"), i2s("C", "near_flag_to_not"), f0(mm)),
    "M_C_item2.csv｜起点 0｜flag_to_not、near_flag_to_not；L_C_secondary_describe.csv｜只在参照规则下标记｜最低一分钟 MAP 中位数")
add("r2_orsec8", "r2", sprintf("The ratio of the two flags' ORs was %s (%s–%s)", f2(o2$OR_比), f2(o2$OR_比_lo), f2(o2$OR_比_hi)), "L_C_secondary_flag_or.csv｜OR_比、OR_比_lo、OR_比_hi")
add("r2_v528", "r2", sprintf("(n = %d, %d events) had an estimated risk of %s%% (%s–%s%%), below both concordant groups (%s%% and %s%%)", la("VDB", "secondary", "只在参照规则下标记", "n"), la("VDB", "secondary", "只在参照规则下标记", "事件"),
    f1(pp(la("VDB", "secondary", "只在参照规则下标记", "标准化风险"))), f1(pp(la("VDB", "secondary", "只在参照规则下标记", "lo"))), f1(pp(la("VDB", "secondary", "只在参照规则下标记", "hi"))),
    f1(pp(la("VDB", "secondary", "一致未标记", "标准化风险"))), f1(pp(la("VDB", "secondary", "一致标记", "标准化风险")))), "L_VDB_secondary_adjusted.csv｜三组｜n、事件、标准化风险、lo、hi")
add("r2_fail8", "r2", sprintf("Up to %s%% of these resamples failed", f0(100 * vf / 2000)), "L_VDB_<primary|secondary>_adjusted.csv｜bootstrap_failed 的最大值 / 2,000（取整）")
nword <- function(k) c("no", "one", "two", "three", "four", "five")[k + 1]
add("r2_u29d8", "r2", sprintf("with %s failure in %s resamples (%s per contrast), moved interval limits by at most %s percentage points, and merging ASA 3–5 by at most %s", nword(sum(failA)), n_(length(failA) * 2000), n_(2000), f1(max(dA)), f1(max(dB))),
    "U29d：manuscript/_supp_parts/U29d_results_exact.md｜方法 A 的重抽失败数（6 项对比 × 2,000 次）；「A minus registered」的最大绝对值；方法 B 与登记结果之差的最大绝对值")
add("d_ev8", "disc", sprintf("(E-values %s for O1 and %s for O2; confidence limits %s and %s)", f2(ev[outcome == "O1"]$e_point), f2(ev[outcome == "O2"]$e_point), f2(ev[outcome == "O1"]$e_ci), f2(ev[outcome == "O2"]$e_ci)), "C1_evalues.csv｜O1、O2｜e_point、e_ci")
# 2. r8 新增的数字
# 数据来源与时间（Data and cohorts）
U2V <- readLines(file.path("output_safe", "U29d_vitaldb_flow_check.md"), encoding = "UTF-8", warn = FALSE); nvdb <- grab(grep("^[|] VitalDB 全部病例 [|] All VitalDB cases [|]", U2V, value = TRUE)[1], "[|] ([0-9,]+) [|] ([0-9,]+) [|] 是 [|]$")
stopifnot(nvdb[1] == nvdb[2]); nvdb <- nvdb[1]
add("data_6388", "data", sprintf("vital signs from %s operations at Seoul National University Hospital in 2016–2017", nvdb),
    "output_safe/U29d_vitaldb_flow_check.md｜VitalDB 全部病例（clinical_data.csv 的例数，流程表与英文版一致）；年份 2016–2017 取自登记方案 v1.1（protocol/U4_supplementary_protocol_v1.1.md 第 81 行）", "derived")
stopifnot(any(grepl("Seoul National University Hospital, 2016–2017", readLines("protocol/U4_supplementary_protocol_v1.1.md", encoding = "UTF-8", warn = FALSE), fixed = TRUE)))
add("data_mover_years", "data", "for surgery in 2015–2022 (dates shifted)", "文献 14（Samad 等，MOVER，JAMIA Open 2023）；本项目没有可核对的本地出处（U25f 待决定）", "citation")
# 公开版规格（Methods Q1；Results Q1）
SRC_EXT <- readLines(file.path("protocol", "external", "SOURCES.md"), encoding = "UTF-8", warn = FALSE); stopifnot(any(grepl("Version 2020, Updated 10/5/2021", SRC_EXT, fixed = TRUE)))
add("m1_pub2020", "m1", "those of the 2020 public version (updated 5 October 2021)", "protocol/external/SOURCES.md｜封面：Version 2020, Updated 10/5/2021（文献 19）", "date")
FU <- fread(file.path("manuscript", "_supp_parts", "U33_full_exact.csv"), encoding = "UTF-8")
g2 <- function(p, col) { r <- FU[cohort == p & variant == "G2" & item == "item1" & comparison == C_ALL & subset == "动脉线"]; stopifnot(nrow(r) == 1); r[[col]] }
dg <- -100 * c(g2("C", "net_diff_change"), g2("R0", "net_diff_change"))
U33A <- readLines(file.path("manuscript", "_supp_parts", "U33_results_exact.md"), encoding = "UTF-8", warn = FALSE)
g1row <- grep("^[|] G1: highest preoperative MAP <65, excluded [|]", U33A, value = TRUE); stopifnot(length(g1row) == 1)
g1n <- sum(as.integer(sub(";.*$", "", trimws(strsplit(g1row, "|", fixed = TRUE)[[1]][3:5]))))
add("r1_u33", "r1", sprintf("the artefact rule of the 2020 public version, which discards readings whose systolic and diastolic pressures differ by less than 5 mmHg, lowered agreement in MOVER arterial-line cases (kappa %s and %s, from %s and %s) and the specification's flagged proportion by a further %s–%s points; its baseline exclusion removed %s patient",
    f3(g2("C", "kappa_var")), f3(g2("R0", "kappa_var")), f3(g2("C", "kappa_reg")), f3(g2("R0", "kappa_reg")), f1(min(dg)), f1(max(dg)), nword(g1n)),
    "U33：manuscript/_supp_parts/U33_full_exact.csv｜G2｜item1｜引擎 >15 vs 规格 >15｜动脉线｜kappa_var、kappa_reg（C、R0）与 −net_diff_change（最小–最大）；U33_results_exact.md 表 A｜G1 排除人数之和；5 mmHg 取自公开版原文（protocol/external/SOURCES.md）")
# U30（Results Q1）
U30T <- readLines(file.path("manuscript", "_supp_parts", "U30_results_exact.md"), encoding = "UTF-8", warn = FALSE)
c30 <- function(lab, k) { l <- U30T[startsWith(U30T, paste0("| ", lab, " |"))]; stopifnot(length(l) == 1); trimws(strsplit(l, "|", fixed = TRUE)[[1]][k + 2]) }
b1p <- vapply(1:3, function(k) as.numeric(sub("^.*\\(([0-9.]+)%\\)$", "\\1", c30("&nbsp;&nbsp;b1 median: a valid median ≥65 was used", k))), 0)
add("r1_u30a", "r1", sprintf("Post hoc, %s%%–%s%% of the hypotensive minutes lost on aggregation", f0(min(b1p)), f0(max(b1p))), "U30：manuscript/_supp_parts/U30_results_exact.md｜b1 占「B → 非 B」分钟的比例（三个队列，取整后最小–最大）")
fi <- as.integer(c30("flagged regardless → indeterminate", 2)); fn_ <- as.integer(c30("flagged regardless → not flagged regardless", 2))
add("r1_u30b", "r1", sprintf("of the %d confirmation-cohort cases that lost the flag, %d became indeterminate rather than not flagged", fi + fn_, fi), "U30：U30_results_exact.md 表 A（人群 C，>15）｜肯定标记 → 无法判定、肯定标记 → 肯定不标记")
cons("r1_u30c", "r1", "whose median was 65 mmHg or more", "65 mmHg")
# U32（Results Q3）
U32U <- fread(file.path(LOCAL_DIR, "U32", "run1", "U32_unadjusted.csv"), encoding = "UTF-8"); u1 <- U32U[hyp == "CH1"]; stopifnot(nrow(u1) == 1)
add("r3_u32", "r3", sprintf("Unadjusted ORs were larger (CH1 %s, %s–%s", f2(u1$or), f2(u1$lo), f2(u1$hi)), "U32：derived_local/U32/run1/U32_unadjusted.csv｜CH1｜or、lo、hi（两次运行逐字节相同）")
# ---------- 运行核对 ----------
