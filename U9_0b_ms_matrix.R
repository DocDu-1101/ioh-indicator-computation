# ============================================================
# v2.1 第一批 0b 第 4 项：稿件 R0 数值一致性矩阵（2026-10-11；只读稿件 manuscript/manuscript.docx，不修改）
# 范围：docx 的摘要、方法、结果、讨论、结论、图注中的数字，以及 Table 1、Table 2 的每个单元格
# 做法：
#   正文——「数字模板」：一段稿件原文，其中要核对的数字用 {} 标出；docx 中必须能找到这段原文（找不到即报「稿件中未找到」），
#          每个 {} 中的数字与其来源（R0 输出文件中的值，或由本地分析数据汇总重算的值）按同样的小数位比较；
#          同一模板在稿件中出现多次时，每处都核对
#   非 R0 结果的数字（文献数值、方案定义的阈值、编号、日期等）用「排除模板」归类，并写明类别；
#   最后列出既未核对、也未归类的数字（应为 0）
#   Table 1——由 analysis_data.csv 按 07_manuscript_tables.R 的算法独立重算每个单元格（只做汇总）
#   Table 2——与 05d 的对比表（05d_contrasts.csv）和 g 计算表（05d_gcomp.csv）比较
# 输出：output_safe/U9_tables/U9_0b_ms_matrix.csv（数值、位置、来源文件、重算值、是否一致）；
#       output_safe/U9_tables/U9_0b_ms_excluded.csv（非 R0 结果数字的归类）
# ============================================================
source("config.R")
source("U9_tools.R"); source("U9_docx_text.R")
options(width = 220)
DOCX <- "manuscript/manuscript.docx"
x <- docx_xml(DOCX); BODY <- docx_body(x, heading_ids(DOCX)); TABS <- docx_tables(x)
SCOPE <- c("Abstract", "Methods", "Results", "Discussion", "Conclusions", "Figure legends")
BODY <- BODY[section %in% c(SCOPE, "Introduction") & !style %in% unlist(heading_ids(DOCX)) & text != "[TABLE]"]

# ---------- 来源 ----------
O <- function(f) file.path(OUT_DIR, f)
F04 <- O("04_cohort_outcomes.txt"); F04a <- O("04a_data_audit.txt"); F05 <- O("05_results.txt"); F05b <- O("05b_posthoc.txt"); F05c <- O("05c_posthoc2.txt")
F05d <- O("05d_posthoc3.txt"); F05s <- O("05_speccurve.txt"); FR3 <- O("R3_spline_check.txt"); FR4 <- O("R4_cohort_audit.txt"); FR5 <- O("R5_exposure_audit.txt")
FR6 <- O("R6_confounding.txt"); FR7 <- O("R7_missingness_audit.txt"); FR8 <- O("R8_outcomes.txt"); FR9 <- O("R9_spec_curve.txt"); FR10 <- O("R10_other.txt")
FFL <- "manuscript/flow_counts.md"; FTS <- "manuscript/TableS_selection.md"; FDEV <- "deviations.md"
TB <- function(f) file.path(OUT_DIR, "tables", paste0(f, ".csv"))
LN <- new.env()
lines_of <- function(f) { if (is.null(LN[[f]])) LN[[f]] <- readLines(f, encoding = "UTF-8", warn = FALSE); LN[[f]] }
CS <- new.env()
csv_of <- function(f) { if (is.null(CS[[f]])) CS[[f]] <- fread(f, encoding = "UTF-8"); CS[[f]] }
item <- function(file, value, d, mode = "eq", desc = "", err = "") list(file = file, value = value, d = d, mode = mode, desc = desc, err = err)
# 文本来源：在文件中找唯一一行匹配 re（perl），取第 g 个捕获组
ST <- function(file, re, g = 1, d = NA, scale = 1, absval = FALSE, mode = "eq", occ = NA) {
  L <- lines_of(file); hit <- regmatches(L, regexec(re, L, perl = TRUE)); k <- which(lengths(hit) > 0)
  if (!is.na(occ)) k <- k[occ]
  if (length(k) != 1 || is.na(k)) return(item(file, NA, d, mode, re, sprintf("来源中匹配 %d 行", length(k))))
  v <- hit[[k]][g + 1]
  if (!is.na(d)) { v <- as.numeric(gsub(",", "", v)) * scale; if (absval) v <- abs(v) }
  item(file, v, d, mode, re)
}
# csv 来源：按条件取一行的某列
SC <- function(file, cond, col, d, scale = 1, absval = FALSE, mode = "eq") {
  D <- csv_of(file); r <- D[eval(parse(text = cond), D)]
  if (nrow(r) != 1) return(item(file, NA, d, mode, cond, sprintf("来源中匹配 %d 行", nrow(r))))
  v <- r[[col]] * scale; if (absval) v <- abs(v); item(file, v, d, mode, paste(cond, col))
}
SV <- function(file, value, d, desc, mode = "eq") item(file, value, d, mode, desc)

# 由本地分析数据汇总重算（只做汇总，不输出任何行）
A <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
stopifnot(nrow(A) == 730)
FA <- "derived_local/analysis_data.csv（汇总重算）"
DR <- csv_of(TB("05_dose_response"))
lo_above <- DR[, { ok <- lo > 1; i <- max(which(!ok)); if (i < .N) x[i + 1] else NA_real_ }]   # 逐点 CI 下限持续 >1 的最小分钟数
EST <- csv_of(TB("05_estimates"))
R9S <- TB("R9_speccurve_summary")
mcse_cols <- csv_of(R9S)[, c(mcse_p_median, mcse_p_nsig, mcse_p_z)]
R5bE <- csv_of(TB("R5b_estimates"))
adj_or <- c(csv_of(TB("05c_estimates"))[1:3]$or, csv_of(TB("05d_estimates"))[grepl("BP source", label)]$or)

# ---------- 正文：数字模板 ----------
M <- list()
add <- function(tpl, ..., note = "") M[[length(M) + 1]] <<- list(tpl = tpl, src = list(...), note = note)
pS <- function(cond, col = "p", d = 3, ...) SC(TB("05_estimates"), cond, col, d, ...)
r9 <- function(fam, col, d, ...) SC(R9S, sprintf("family == '%s'", fam), col, d, ...)
gc5 <- function(model, metric, col, d = 1) SC(TB("05d_gcomp"), sprintf("model == '%s' & metric == '%s'", model, metric), col, d, scale = 100)
P_OV <- "section == 'primary_spline' & grepl('overall', label)"; P_NL <- "section == 'primary_spline' & grepl('non-linearity', label)"; LIN <- "section == 'main'"
ORCI05 <- function(key, k) ST(F05, paste0(key, ".*?([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）"), k, 2)
EV <- ST(FR10, "EValue 包（rare = FALSE）([0-9.]+) / ([0-9.]+)", 1, 2); EVl <- ST(FR10, "EValue 包（rare = FALSE）([0-9.]+) / ([0-9.]+)", 2, 2)
## 摘要
add("Of {730} patients, {183} ({25.1}%) had prolonged stay ({1} in-hospital death)",
    ST(F04, "：([0-9]+) / ([0-9]+)（([0-9.]+)%）$", 2, 0, occ = 1), ST(F04, "：([0-9]+) / ([0-9]+)（([0-9.]+)%）$", 1, 0, occ = 1),
    ST(F04, "：([0-9]+) / ([0-9]+)（([0-9.]+)%）$", 3, 1, occ = 1), ST(FFL, "of which in-hospital deaths \\| ([0-9]+) \\|", 1, 0))
add("overall spline test was significant (P = {0.004})", pS(P_OV)); add("no evidence of non-linearity (P = {0.556}; limited power)", pS(P_NL))
add("per 10 minutes was {1.10} (95% CI {1.04}-{1.17}); spline contrasts", pS(LIN, "or", 2), pS(LIN, "lo", 2), pS(LIN, "hi", 2))
add("distinguishable from the null ({1.19}, P = {0.077}), whereas {20}% of specifications were significant (P = {0.020}) and the combined Z was {25.2} (P = {0.034})",
    r9("all_presd", "median_or", 2), r9("all_presd", "p_median", 3), r9("all_presd", "pct_sig", 0), r9("all_presd", "p_nsig", 3), r9("all_presd", "stouffer_z", 1), r9("all_presd", "p_z", 3))
add("relative threshold showed no association (odds ratio {1.00}, {0.98}-{1.01})", ORCI05("^3\\. 较术前基线下降", 1), ORCI05("^3\\. 较术前基线下降", 2), ORCI05("^3\\. 较术前基线下降", 3))
add("risk difference was {1.5} percentage points per 10 minutes ({0.6}-{2.4})", gc5("线性", "平均边际风险差：每增加 10 分钟", "est"), gc5("线性", "平均边际风险差：每增加 10 分钟", "lo"), gc5("线性", "平均边际风险差：每增加 10 分钟", "hi"))
add("and {44}% of {216} continuous-exposure specifications were significant (P = {0.004}) versus {6}% of {360} binary-exposure specifications (P = {0.197})",
    r9("cont", "pct_sig", 0), r9("cont", "k", 0), r9("cont", "p_nsig", 3), r9("bin", "pct_sig", 0), r9("bin", "k", 0), r9("bin", "p_nsig", 3))
add("specification curve analysis covered {576} analytic choices", r9("all", "k", 0))
## 方法
add("only about {17}% of surgeries had a preoperative serum creatinine", ST(F04a, "AKI：术前 30 天内肌酐\\s+([0-9.]+)%", 1, 0))
add("in the {127} patients who had a preoperative creatinine", ST(FDEV, "此前已看到 ([0-9]+) 人子集", 1, 0), note = "来源为 deviations.md 的 R0 记录（决定当时的数字）")
add("All {35} distinct procedure names", ST(FR4, "不同名称数：([0-9]+)", 1, 0))
add("the {14} hepatobiliary surgeries and its 75th percentile was based on these {14} surgeries", ST(F04, "^\\s*其他\\s+([0-9]+)\\s+[0-9.]+$", 1, 0), ST(F04, "^\\s*其他\\s+([0-9]+)\\s+[0-9.]+$", 1, 0))
add("(BMI; {76.6}% coverage)", ST(F04a, "BMI（身高与体重都有）\\s+([0-9.]+)%", 1, 1))
add("preoperative haemoglobin ({17.0}% each)", ST(F04a, "基线 eGFR（= 术前 30 天肌酐）\\s+([0-9.]+)%", 1, 1))
add("preoperative haemoglobin ({17.0}% each)", ST(F04a, "术前血红蛋白（30 天内）\\s+([0-9.]+)%", 1, 1), note = "同一数字的第二个来源（术前血红蛋白）")
add("these were {1}, {15}, and {74} minutes (the {23}rd, {63}rd, and {92}nd percentiles",
    ST(F05, "样条节点（分钟）：([0-9.]+) / ([0-9.]+) / ([0-9.]+)", 1, 0), ST(F05, "样条节点（分钟）：([0-9.]+) / ([0-9.]+) / ([0-9.]+)", 2, 0), ST(F05, "样条节点（分钟）：([0-9.]+) / ([0-9.]+) / ([0-9.]+)", 3, 0),
    ST(FR3, "节点 1：.*（ecdf）([0-9.]+)%", 1, 0), ST(FR3, "节点 2：.*（ecdf）([0-9.]+)%", 1, 0), ST(FR3, "节点 3：.*（ecdf）([0-9.]+)%", 1, 0))
add("With {183} events and {16} model degrees of freedom, there were about {11.4} events per degree of freedom",
    ST(F05, "样本 730，事件 ([0-9]+)，模型自由度 ([0-9]+)，每自由度事件数 ([0-9.]+)", 1, 0), ST(F05, "样本 730，事件 ([0-9]+)，模型自由度 ([0-9]+)，每自由度事件数 ([0-9.]+)", 2, 0),
    ST(F05, "样本 730，事件 ([0-9]+)，模型自由度 ([0-9]+)，每自由度事件数 ([0-9.]+)", 3, 1))
add("multiple imputation of BMI by chained equations ({20} imputations)", ST(FR7, "m = ([0-9]+)；迭代次数 maxit = ([0-9]+)", 1, 0))
add("used a fixed random seed ({20261009})", r9("all", "seed", 0))
add("This gave {576} specifications", r9("all", "k", 0))
add("The original analysis used {500} replicates; during pre-submission review we increased this to {2,000}", ST(F05s, "零分布模拟次数：([0-9]+)", 1, 0), r9("all", "n_null", 0))
add("sqrt(P(1 − P)/{2,000})", r9("all", "n_null", 0))
add("the {216} continuous-exposure logistic specifications were refitted", r9("cont", "k", 0))
add("separately for the {216} specifications with a continuous exposure", r9("cont", "k", 0))
add("and the {360} specifications with a binary exposure", r9("bin", "k", 0))
add("the results for all {576} specifications are also reported", r9("all", "k", 0))
add("bootstrap percentile intervals from {1,000} resamples", ST(F05b, "节点固定；([0-9]+) 次自助法百分位 CI", 1, 0))
add("Because 60 minutes is near the {90}th percentile of exposure", ST(FR10, "60 分钟约在第 ([0-9]+) 百分位", 1, 0))
add("BMI ({23.4}% missing)", ST(F05, "BMI 缺失 ([0-9]+) \\(([0-9.]+)%\\)", 2, 1))
add("(mice defaults, {5} iterations, {20} imputations, fixed seed)", ST(FR7, "m = ([0-9]+)；迭代次数 maxit = ([0-9]+)", 2, 0), ST(FR7, "m = ([0-9]+)；迭代次数 maxit = ([0-9]+)", 1, 0))
add("(median {25.9} in both;", ST(FR7, "观测值 [0-9.]+ / [0-9.]+ / ([0-9.]+) /", 1, 1))
add("(median {25.9} in both;", ST(FR7, "插补值（20 次合并）[0-9.]+ / [0-9.]+ / ([0-9.]+) /", 1, 1), note = "同一数字的第二个来源（插补值）")
## 结果：研究人群
fl <- function(step, col, d = 0) { L <- lines_of(FFL); l <- grep(step, L, fixed = TRUE, value = TRUE)
  if (length(l) != 1) return(item(FFL, NA, d, desc = step, err = "来源中匹配 0 或多行"))
  v <- trimws(strsplit(l, "\\|")[[1]])[col + 2]; item(FFL, as.numeric(gsub(",", "", v)), d, desc = paste(step, "第", col, "列")) }
add("Of {64,354} surgical records in the Epic portion of MOVER ({39,683} patients), {1,499} ({1,420} patients) were major gastrointestinal resections by procedure name, and {823} of these, in {780} patients",
    fl("All surgical records", 1), fl("All surgical records", 2), fl("Major gastrointestinal resections", 1), fl("Major gastrointestinal resections", 2),
    fl("With a gastrointestinal cancer diagnosis", 1), fl("With a gastrointestinal cancer diagnosis", 2))
add("Of {823} candidate surgeries in {780} patients, {65} surgeries ({45} patients) were excluded for inadequate intraoperative blood-pressure data, {5} ({5} patients) for a dialysis or end-stage renal disease diagnosis, and {23} because they were later surgeries in patients already included, leaving {730} surgeries in {730} patients",
    fl("Candidate surgeries (major GI", 1), fl("Candidate surgeries (major GI", 2), fl("Adequate intraoperative BP", 3), fl("Adequate intraoperative BP", 4),
    fl("No dialysis", 3), fl("No dialysis", 4), fl("Earliest eligible", 3), fl("Earliest eligible", 1), fl("Earliest eligible", 2))
ts <- function(row, col) { L <- lines_of(FTS); l <- grep(row, L, fixed = TRUE, value = TRUE)[1]; trimws(strsplit(l, "\\|")[[1]])[col + 1] }
smd_rows <- c("Age, years", "Female", "Colorectal", "Pancreatic", "Gastric", "Oesophageal", "Hepatobiliary", "Laparoscopic", "Case duration")
add("(all standardised mean differences ≤{0.20})", SV(FTS, max(abs(as.numeric(vapply(smd_rows, function(r) ts(r, 4), "")))), 2, "年龄、性别、术式、入路、时长各行 SMD 绝对值的最大值"))
add("more common among excluded surgeries ({8.0}% vs {2.3}%; standardised mean difference {0.26}",
    SV(FTS, as.numeric(sub(".*\\(([0-9.]+)\\)", "\\1", ts("4-5", 3))), 1, "ASA 4-5 排除组百分比"), SV(FTS, as.numeric(sub(".*\\(([0-9.]+)\\)", "\\1", ts("4-5", 2))), 1, "ASA 4-5 纳入组百分比"),
    SV(FTS, abs(as.numeric(ts("4-5", 4))), 2, "ASA 4-5 SMD 绝对值"))
T1md <- function(row, col) { L <- lines_of("manuscript/Table1.md"); l <- grep(row, L, fixed = TRUE, value = TRUE)[1]; trimws(strsplit(l, "\\|")[[1]])[col + 2] }
num_in <- function(s, k) as.numeric(regmatches(s, gregexpr("[0-9.]+", s))[[1]][k])
add("The median age was {64} years (IQR {55}-{73}), and {321} patients ({44.0}%) were female",
    SV(FA, median(A$age), 0, "年龄中位数"), SV(FA, quantile(A$age, .25), 0, "年龄 P25"), SV(FA, quantile(A$age, .75), 0, "年龄 P75"),
    SV(FA, sum(A$female == 1), 0, "女性人数"), SV(FA, 100 * mean(A$female == 1), 1, "女性 %"))
pg <- function(g) SV(FA, sum(A$proc_group == g), 0, paste0(g, "人数")); pgp <- function(g) SV(FA, 100 * mean(A$proc_group == g), 1, paste0(g, " %"))
add("Colorectal resections accounted for {429} surgeries ({58.8}%), pancreatic for {184} ({25.2}%), gastric for {53} ({7.3}%), oesophageal for {50} ({6.8}%), and hepatobiliary for {14} ({1.9}%); {524} ({71.8}%) were laparoscopic or robotic",
    pg("结直肠"), pgp("结直肠"), pg("胰腺"), pgp("胰腺"), pg("胃"), pgp("胃"), pg("食管"), pgp("食管"), pg("肝胆"), pgp("肝胆"),
    SV(FA, sum(A$mis == 1), 0, "腔镜/机器人人数"), SV(FA, 100 * mean(A$mis == 1), 1, "腔镜/机器人 %"))
add("The median case duration was {342} minutes (IQR {247}-{495})", SV(FA, median(A$case_min), 0, "时长中位数"), SV(FA, quantile(A$case_min, .25), 0, "时长 P25"), SV(FA, quantile(A$case_min, .75), 0, "时长 P75"))
add("; {73} surgeries ({10.0}%) began more than 24 hours after hospital admission", ST(FR7, "入院 >24 小时后才手术：([0-9]+)", 1, 0), SV(FR7, 100 * as.numeric(ST(FR7, "入院 >24 小时后才手术：([0-9]+)", 1, 0)$value) / 730, 1, "73 / 730"))
add("at least once in {581} surgeries ({79.6}%). The median cumulative time below 65 mmHg was {9} minutes (IQR {2}-{27}; 90th percentile {63})",
    SV(FA, sum(A$min_below65 > 0), 0, "MAP<65 分钟 >0 的手术数"), SV(FA, 100 * mean(A$min_below65 > 0), 1, "MAP<65 分钟 >0 的比例"),
    SV(FA, median(A$min_below65), 0, "暴露中位数"), SV(FA, quantile(A$min_below65, .25), 0, "暴露 P25"), SV(FA, quantile(A$min_below65, .75), 0, "暴露 P75"), ST(FR10, "P90 = ([0-9]+)", 1, 0))
## 结果：结局
add("Prolonged stay occurred in {183} of {730} patients ({25.1}%). Only {1} of these events",
    ST(F04, "：([0-9]+) / ([0-9]+)（([0-9.]+)%）$", 1, 0, occ = 1), ST(F04, "：([0-9]+) / ([0-9]+)（([0-9.]+)%）$", 2, 0, occ = 1), ST(F04, "：([0-9]+) / ([0-9]+)（([0-9.]+)%）$", 3, 1, occ = 1),
    ST(FFL, "of which in-hospital deaths \\| ([0-9]+) \\|", 1, 0))
add("The median postoperative length of stay was {4.1} days (IQR {2.7}-{7.7})", ST(F04, "术后住院时间（天）.*中位=([0-9.]+)", 1, 1), ST(F04, "术后住院时间（天）.*P25=([0-9.]+)", 1, 1), ST(F04, "术后住院时间（天）.*P75=([0-9.]+)", 1, 1))
p75 <- function(g) ST(F04, paste0("^\\s*", g, "\\s+[0-9]+\\s+([0-9.]+)$"), 1, 1, occ = 1)   # 第 1 处为 P75 表（其后的术式频数表格式相同）
add("cut-offs were {5.0} days for colorectal, {9.6} for pancreatic, {5.1} for gastric, and {11.0} for oesophageal procedures, and {5.6} days for the hepatobiliary group",
    p75("结直肠"), p75("胰腺"), p75("胃"), p75("食管"), p75("其他"))
CR <- "^\\s*主要结局 ([0-9]+) \\(([0-9.]+)%\\) ([0-9]+) \\(([0-9.]+)%\\) ([0-9]+) \\(([0-9.]+)%\\) ([0-9]+) \\(([0-9.]+)%\\) ([0-9]+) \\(([0-9.]+)%\\)"
GN <- "^\\s*手术数\\s+([0-9]+)\\s+([0-9]+)$"
add("Unadjusted outcome rates were {15.4}% ({23}/{149}) with no exposure, {23.0}%, {25.1}%, and {21.2}% in the >0-5, >5-15, and >15-30 minute groups, and {37.7}% ({63}/{167}) with more than 30 minutes",
    ST(F05, CR, 2, 1), ST(F05, CR, 1, 0), ST(F05, GN, 1, 0), ST(F05, CR, 4, 1), ST(F05, CR, 6, 1), ST(F05, CR, 8, 1), ST(F05, CR, 10, 1), ST(F05, CR, 9, 0),
    ST(F05, "^\\s*([0-9]+)\\s+([0-9]+)\\s+([0-9]+)\\s+$", 3, 0))
add("Non-home discharge occurred in {64} of {729} survivors ({8.8}%)", ST(FFL, "Non-home discharge .*\\| ([0-9]+) / ([0-9]+) \\|", 1, 0), ST(FFL, "Non-home discharge .*\\| ([0-9]+) / ([0-9]+) \\|", 2, 0),
    ST(F04, "次要结局.*（([0-9.]+)%）", 1, 1))
## 结果：主分析
add("(overall test, P = {0.004}; Figure 2)", pS(P_OV)); add("departure from linearity (P = {0.556})", pS(P_NL))
add("an OR of {1.10} (95% CI {1.04}-{1.17}; P < {0.001})", pS(LIN, "or", 2), pS(LIN, "lo", 2), pS(LIN, "hi", 2), pS(LIN, "p", NA, mode = "lt"))
# 2026-10-12：稿件按用户决定由「92nd」改为「94th」（依据 P(X≤78) = 93.6%；见 deviations.md 与 REVISION_LOG.md），模板随之更新
add("excluded 1 only above about {78} minutes (around the {94}th percentile of exposure)", SV(TB("05_dose_response"), lo_above, 0, "逐点 CI 下限持续 >1 的最小分钟数"),
    SV(FA, 100 * mean(A$min_below65 <= lo_above), 0, "该分钟数在暴露分布中的百分位（ecdf）"),
    note = sprintf("78 分钟处 P(X≤78) = %.1f%%（P(X<78) = %.1f%%）；原稿为 92nd（第 3 个节点 73.9 分钟的百分位），2026-10-12 改为 94th",
                   100 * mean(A$min_below65 <= 78), 100 * mean(A$min_below65 < 78)))
d60 <- DR[x == 60]
add("for 60 versus 0 minutes the OR was {1.53} ({0.83}-{2.83}) in the spline model and {1.79} ({1.27}-{2.51}) in the linear model",
    SV(TB("05_dose_response"), d60$or, 2, "x = 60 的 OR"), SV(TB("05_dose_response"), d60$lo, 2, "x = 60 下限"), SV(TB("05_dose_response"), d60$hi, 2, "x = 60 上限"),
    ST(F05d, "60 vs 0 分钟 ([0-9.]+) \\(([0-9.]+)–([0-9.]+)\\)", 1, 2), ST(F05d, "60 vs 0 分钟 ([0-9.]+) \\(([0-9.]+)–([0-9.]+)\\)", 2, 2), ST(F05d, "60 vs 0 分钟 ([0-9.]+) \\(([0-9.]+)–([0-9.]+)\\)", 3, 2))
add("standardised risk difference was {6.8} percentage points ({-2.6} to {16.2}) and {9.2} percentage points ({3.8} to {15.5}), respectively",
    gc5("样条", "风险差：60 vs 0 分钟", "est"), gc5("样条", "风险差：60 vs 0 分钟", "lo"), gc5("样条", "风险差：60 vs 0 分钟", "hi"),
    gc5("线性", "风险差：60 vs 0 分钟", "est"), gc5("线性", "风险差：60 vs 0 分钟", "lo"), gc5("线性", "风险差：60 vs 0 分钟", "hi"))
add("The E-value for the linear per-10-minute OR was {1.28} (confidence-limit E-value {1.16})", EV, EVl)
VAL <- function(lab, col) ST(FR10, paste0("^\\s*", lab, "\\s+([-0-9.]+)\\s+([-0-9.]+)\\s+([-0-9.]+)$"), col, NA)
add("for optimism ({200} replicates), the mean absolute calibration error of the spline model was {0.015} (Supplementary Figure S1), the C statistic was {0.745} (apparent {0.772}), and the calibration slope was {0.85}",
    SC(TB("05c_calibration_stats"), "TRUE", "B", 0), SC(TB("05c_calibration_stats"), "TRUE", "mae_corrected", 3),
    ST(FR10, "C \\(= Dxy/2 \\+ 0\\.5\\)\\s+([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)", 3, 3), ST(FR10, "C \\(= Dxy/2 \\+ 0\\.5\\)\\s+([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)", 1, 3),
    ST(FR10, "^\\s*Slope\\s+([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)$", 3, 2))
add("based on apparent predictions, gave P = {0.55}", SC(TB("05c_calibration_stats"), "TRUE", "hl_p", 2))
add("with {1,000} bootstrap replicates", ST(F05b, "节点固定；([0-9]+) 次自助法百分位 CI", 1, 0))
add("as the primary inference and the dose-response curve", note = "（无数字，占位）")
add("the overall test of the spline terms (P = {0.004})", pS(P_OV))
## 结果：预设敏感性分析
add("minutes below 55 mmHg (OR per IQR of {4} minutes {1.17}, {1.06}-{1.29}), AUC65 (per IQR of {156} mmHg·min, {1.24}, {1.09}-{1.40}), and TWA65 (per IQR of {0.41} mmHg, {1.25}, {1.10}-{1.43})",
    ST(F05, "^2a\\. .*每 ([0-9.]+) 分钟", 1, 0), ORCI05("^2a\\.", 1), ORCI05("^2a\\.", 2), ORCI05("^2a\\.", 3),
    ST(F05, "^2b\\. .*每 ([0-9.]+) mmHg", 1, 0), ORCI05("^2b\\.", 1), ORCI05("^2b\\.", 2), ORCI05("^2b\\.", 3),
    ST(F05, "^2c\\. .*每 ([0-9.]+) mmHg", 1, 2), ORCI05("^2c\\.", 1), ORCI05("^2c\\.", 2), ORCI05("^2c\\.", 3))
add("at the index visit (n = {597}; OR per 10 minutes {1.11}, {1.04}-{1.18}); with arterial-line monitoring only (n = {320}; {1.09}, {1.03}-{1.16}); with additional adjustment for intraoperative vasopressors, given in {593} surgeries ({81.2}%) ({1.10}, {1.04}-{1.16}); and with BMI multiply imputed ({1.10}, {1.04}-{1.17})",
    ST(F05, "^4\\. .*n = ([0-9]+)", 1, 0), ORCI05("^4\\.", 1), ORCI05("^4\\.", 2), ORCI05("^4\\.", 3),
    ST(F05, "^6\\. .*n = ([0-9]+)", 1, 0), ORCI05("^6\\.", 1), ORCI05("^6\\.", 2), ORCI05("^6\\.", 3),
    ST(F05, "使用升压药 ([0-9]+) \\(([0-9.]+)%\\)", 1, 0), ST(F05, "使用升压药 ([0-9]+) \\(([0-9.]+)%\\)", 2, 1),
    ORCI05("^\\s+校正后", 1), ORCI05("^\\s+校正后", 2), ORCI05("^\\s+校正后", 3),
    ST(F05, "^9\\. .*OR ([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 1, 2), ST(F05, "^9\\. .*OR ([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 2, 2), ST(F05, "^9\\. .*OR ([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 3, 2))
add("not associated with the outcome (n = {702}; OR per 10 minutes {1.00}, {0.98}-{1.01}; P = {0.77})",
    ST(F05, "^3\\. .*n = ([0-9]+)", 1, 0), ORCI05("^3\\. 较术前基线下降", 1), ORCI05("^3\\. 较术前基线下降", 2), ORCI05("^3\\. 较术前基线下降", 3), ST(F05, "^3\\. .*），P = ([0-9.]+)", 1, 2))
add("(largest standardised mean difference after weighting {0.190}, for case duration), so its estimate (OR {1.27}, {0.87}-{1.83})",
    ST(F05, "加权后最大 \\|SMD\\| = ([0-9.]+)", 1, 3), ST(F05, "加权 OR：([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 1, 2), ST(F05, "加权 OR：([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 2, 2), ST(F05, "加权 OR：([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 3, 2))
add("non-home discharge (OR per 10 minutes {1.11}, {1.05}-{1.18})", ST(F05, "^n = 729，事件 64；每 10 分钟 OR ([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 1, 2),
    ST(F05, "^n = 729，事件 64；每 10 分钟 OR ([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 2, 2), ST(F05, "^n = 729，事件 64；每 10 分钟 OR ([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 3, 2))
add("(interaction P = {0.84}, {0.58}, and {0.21})", ST(F05, "交互作用 P = ([0-9.]+)", 1, 2, occ = 1), ST(F05, "交互作用 P = ([0-9.]+)", 1, 2, occ = 2), ST(F05, "交互作用 P = ([0-9.]+)", 1, 2, occ = 3))
add("only {17} patients had chronic kidney disease", ST(F05, "有（n = ([0-9]+)）", 1, 0))
add("subset ({120} surgeries, {17} events), the unadjusted OR per 10 minutes was {1.12} ({1.01}-{1.25})", ST(F05, "可评估 AKI：([0-9]+) 台；AKI ([0-9]+)", 1, 0), ST(F05, "可评估 AKI：([0-9]+) 台；AKI ([0-9]+)", 2, 0),
    ST(F05, "未校正 OR（每 10 分钟）：([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 1, 2), ST(F05, "未校正 OR（每 10 分钟）：([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 2, 2), ST(F05, "未校正 OR（每 10 分钟）：([0-9.]+)（95% CI ([0-9.]+)–([0-9.]+)）", 3, 2))
## 结果：规格曲线
add("summary across all {576} specifications (continuous exposures per SD", r9("all_presd", "k", 0))
add("the median OR was {1.19} and was not distinguishable from the null distribution (P = {0.077}; P = {0.084} with the {500} replicates originally planned); {116} specifications ({20}%) were statistically significant in the direction of the median (P = {0.020}) and the combined Z was {25.2} (P = {0.034}); all three P values are from the same {2,000} replicates",
    r9("all_presd", "median_or", 2), r9("all_presd", "p_median", 3), ST(F05s, "中位 OR：[0-9.]+（零分布中.*P = ([0-9.]+)）", 1, 3), ST(F05s, "零分布模拟次数：([0-9]+)", 1, 0),
    r9("all_presd", "n_sig", 0), r9("all_presd", "pct_sig", 0), r9("all_presd", "p_nsig", 3), r9("all_presd", "stouffer_z", 1), r9("all_presd", "p_z", 3), r9("all_presd", "n_null", 0))
add("a single median across all {576} has no clear interpretation", r9("all", "k", 0))
add("Among the {216} specifications with a continuous exposure, the median OR per IQR was {1.12} (null-distribution P = {0.028}; Monte Carlo standard error {0.004}); {94} specifications ({44}%) showed a statistically significant positive association (P = {0.004}), and the combined Z statistic was {25.8} (P = {0.003})",
    r9("cont", "k", 0), r9("cont", "median_or", 2), r9("cont", "p_median", 3), r9("cont", "mcse_p_median", 3), r9("cont", "n_sig", 0), r9("cont", "pct_sig", 0), r9("cont", "p_nsig", 3),
    r9("cont", "stouffer_z", 1), r9("cont", "p_z", 3))
add("Among the {360} specifications with a binary exposure, the median OR was {1.17} (P = {0.227}), {22} specifications ({6}%) were significant (P = {0.197}), and the combined Z was {11.9} (P = {0.191})",
    r9("bin", "k", 0), r9("bin", "median_or", 2), r9("bin", "p_median", 3), r9("bin", "n_sig", 0), r9("bin", "pct_sig", 0), r9("bin", "p_nsig", 3), r9("bin", "stouffer_z", 1), r9("bin", "p_z", 3))
add("Balance failed in {77} of the {288} inverse-probability-weighted specifications", ST(FR9, "平衡失败（≥0.1）([0-9]+)", 1, 0), ST(FR9, "IPW 规格 ([0-9]+) 个", 1, 0))
add("{18} of the remaining {283} binary specifications ({6}%) were significant (P = {0.180})", r9("bin_excl_unbalanced", "n_sig", 0), r9("bin_excl_unbalanced", "k", 0), r9("bin_excl_unbalanced", "pct_sig", 0), r9("bin_excl_unbalanced", "p_nsig", 3))
add("these P values are from {2,000} null replicates (Monte Carlo standard errors {0.001}-{0.011}", r9("all", "n_null", 0), SV(R9S, min(mcse_cols), 3, "全部 MCSE 的最小值"), SV(R9S, max(mcse_cols), 3, "全部 MCSE 的最大值"))
add("refitting the {216} continuous specifications with a spline gave an overall test P below 0.05 in {88} ({41}%), all of them with absolute thresholds (none of the {72} relative-threshold specifications); the median OR for the 75th versus 25th percentile of exposure was {1.10} for absolute thresholds, {0.78} for relative thresholds, and {1.00} overall",
    ST(FR9, "可拟合：([0-9]+) / ([0-9]+)", 2, 0), ST(FR9, "样条整体 P <0\\.05 的规格：([0-9]+) \\(([0-9]+)%\\)", 1, 0), ST(FR9, "样条整体 P <0\\.05 的规格：([0-9]+) \\(([0-9]+)%\\)", 2, 0),
    ST(FR9, "^\\s*TRUE\\s+([0-9]+)\\s+([0-9]+)\\s+([0-9.]+)\\s+([0-9]+)$", 1, 0), ST(FR9, "^\\s*FALSE\\s+([0-9]+)\\s+([0-9]+)\\s+([0-9.]+)\\s+([0-9]+)$", 3, 2),
    ST(FR9, "^\\s*TRUE\\s+([0-9]+)\\s+([0-9]+)\\s+([0-9.]+)\\s+([0-9]+)$", 3, 2), ST(FR9, "P75 vs P25 对比 OR 中位 ([0-9.]+)", 1, 2))
## 结果：事后分析
add("the weighted OR was {1.25} ({0.89}-{1.78}; P = {0.20})", SC(TB("05b_estimates"), "grepl('Entropy', label)", "or", 2), SC(TB("05b_estimates"), "grepl('Entropy', label)", "lo", 2),
    SC(TB("05b_estimates"), "grepl('Entropy', label)", "hi", 2), SC(TB("05b_estimates"), "grepl('Entropy', label)", "p", 2))
add("(at least {80} surgeries, {11.0}%, mostly identified from the primary anaesthesia type), the preoperative baseline MAP (n = {702})",
    ST(F05c, "来源 1（.*）：([0-9]+) \\(([0-9.]+)%\\)", 1, 0), ST(F05c, "来源 1（.*）：([0-9]+) \\(([0-9.]+)%\\)", 2, 1), ST(F05c, "有基线 MAP：([0-9]+) \\(", 1, 0))
add("the OR per 10 minutes ranged from {1.09} to {1.10}", SV(paste(TB("05c_estimates"), TB("05d_estimates"), sep = "；"), min(round(adj_or, 2)), 2, "4 个模型 OR 的最小值"),
    SV(paste(TB("05c_estimates"), TB("05d_estimates"), sep = "；"), max(round(adj_or, 2)), 2, "4 个模型 OR 的最大值"))
add("Excluding {46} influential observations (absolute dfbetas for the exposure above 2/√n) gave an OR of {1.21} ({1.08}-{1.36}); the excluded surgeries had more exposure (median {80} minutes)",
    ST(F05c, "的病例 ([0-9]+) \\(", 1, 0), SC(TB("05c_estimates"), "grepl('influential', label)", "or", 2), SC(TB("05c_estimates"), "grepl('influential', label)", "lo", 2),
    SC(TB("05c_estimates"), "grepl('influential', label)", "hi", 2), ST(FR10, "MAP<65 分钟，中位 \\(IQR\\)\\s+([0-9]+) \\(", 1, 0))
add("had a higher outcome rate ({61}%)", ST(FR10, "主要结局\\s+[0-9]+ \\(([0-9.]+)%\\)", 1, 0))
add("at its 99th percentile ({192} minutes) gave {1.11} ({1.04}-{1.17})", ST(F05c, "P99 = ([0-9]+) 分钟", 1, 0), SC(TB("05c_estimates"), "grepl('winsor', label)", "or", 2),
    SC(TB("05c_estimates"), "grepl('winsor', label)", "lo", 2), SC(TB("05c_estimates"), "grepl('winsor', label)", "hi", 2))
TT <- function(t) paste0("^\\s+", t, "（([0-9]+)–([0-9]+) 分钟，n = [0-9]+，事件 ([0-9]+)）")
te <- function(t, col) SC(TB("05d_estimates"), sprintf("label == 'Case duration tertile %s'", t), col, 2)
add("ORs per 10 minutes were {1.59} ({1.03}-{2.47}) for {61}-{274} minutes ({28} events), {0.96} ({0.81}-{1.15}) for {275}-{422} minutes ({62} events), and {1.12} ({1.05}-{1.19}) for {423}-{1,258} minutes ({93} events) (interaction P = {0.075})",
    te("T1", "or"), te("T1", "lo"), te("T1", "hi"), ST(F05d, TT("T1"), 1, 0), ST(F05d, TT("T1"), 2, 0), ST(F05d, TT("T1"), 3, 0),
    te("T2", "or"), te("T2", "lo"), te("T2", "hi"), ST(F05d, TT("T2"), 1, 0), ST(F05d, TT("T2"), 2, 0), ST(F05d, TT("T2"), 3, 0),
    te("T3", "or"), te("T3", "lo"), te("T3", "hi"), ST(F05d, TT("T3"), 1, 0), ST(F05d, TT("T3"), 2, 0), ST(F05d, TT("T3"), 3, 0),
    ST(F05d, "交互（似然比检验，2 自由度）：P = ([0-9.]+)", 1, 3))
cx <- function(lab, col) SC(TB("05c_estimates"), sprintf("grepl('%s', label)", lab), col, 2)
add("(cause-specific hazard ratio {0.96}, {0.94}-{0.99}; Fine-Gray subdistribution hazard ratio {0.96}, {0.94}-{0.98})",
    cx("Cause-specific", "or"), cx("Cause-specific", "lo"), cx("Cause-specific", "hi"), cx("Fine-Gray", "or"), cx("Fine-Gray", "lo"), cx("Fine-Gray", "hi"))
add("Because there was only {1} in-hospital death", ST(FFL, "of which in-hospital deaths \\| ([0-9]+) \\|", 1, 0))
add("(Schoenfeld test P < {0.001}; global P < {0.001})", ST(F05c, "暴露 P = <([0-9.]+)；全局 P = <([0-9.]+)", 1, NA), ST(F05c, "暴露 P = <([0-9.]+)；全局 P = <([0-9.]+)", 2, NA))
r8 <- function(lab, col) SC(TB("R8_estimates"), sprintf("grepl('%s', label, fixed = TRUE)", lab), col, 2)
add("per 10 minutes was {0.85} ({0.81}-{0.90}) on day 2, {0.93} ({0.90}-{0.96}) on day 5, and {0.99} ({0.97}-{1.02}) on day 10; in a piecewise model it was {0.84} ({0.79}-{0.89}) for days 0-5, {0.99} ({0.96}-{1.02}) for days 5-10, and {1.01} ({0.97}-{1.05}) after day 10",
    r8("第 2 天", "or"), r8("第 2 天", "lo"), r8("第 2 天", "hi"), r8("第 5 天", "or"), r8("第 5 天", "lo"), r8("第 5 天", "hi"), r8("第 10 天", "or"), r8("第 10 天", "lo"), r8("第 10 天", "hi"),
    r8("0-5 天", "or"), r8("0-5 天", "lo"), r8("0-5 天", "hi"), r8("5-10 天", "or"), r8("5-10 天", "lo"), r8("5-10 天", "hi"), r8(">10 天", "or"), r8(">10 天", "lo"), r8(">10 天", "hi"))
add("Intraoperative blood loss was recorded for {579} surgeries ({79.3}%)", ST(FR7, "有 QBL 记录的手术：([0-9]+) / 730（([0-9.]+)%）", 1, 0), ST(FR7, "有 QBL 记录的手术：([0-9]+) / 730（([0-9.]+)%）", 2, 1))
add("Only {174} surgeries ({23.8}%) had PRE-OP readings", ST(F05d, "覆盖率：([0-9]+) \\(([0-9.]+)%\\)", 1, 0), ST(F05d, "覆盖率：([0-9]+) \\(([0-9.]+)%\\)", 2, 1))
add("the OR per 10 minutes was {1.10} ({1.04}-{1.16}) after excluding the {14} hepatobiliary surgeries and {1.10} ({1.03}-{1.17}) with the 90th percentile as the threshold ({76} events; overall spline P = {0.019}); for log postoperative length of stay among survivors, each additional 10 minutes was associated with a {3}% longer geometric mean stay (ratio {1.03}, {1.01}-{1.04})",
    r8("(1) 排除肝胆组", "or"), r8("(1) 排除肝胆组", "lo"), r8("(1) 排除肝胆组", "hi"), SV(TB("R8_estimates"), 730 - csv_of(TB("R8_estimates"))[grepl("(1) 排除肝胆组", label, fixed = TRUE)]$n, 0, "730 − 排除肝胆组后的 n"),
    r8("(2) 阈值改为各术式 P90", "or"), r8("(2) 阈值改为各术式 P90", "lo"), r8("(2) 阈值改为各术式 P90", "hi"), SC(TB("R8_estimates"), "grepl('(2) 阈值', label, fixed = TRUE)", "events", 0),
    SC(TB("R8_estimates"), "grepl('(2) 阈值', label, fixed = TRUE)", "p_spline", 3), SV(TB("R8_estimates"), 100 * (csv_of(TB("R8_estimates"))[grepl("(3) log", label, fixed = TRUE)]$or - 1), 0, "(比值 − 1) × 100"),
    r8("(3) log", "or"), r8("(3) log", "lo"), r8("(3) log", "hi"))
r5 <- function(lab, col, d = 2) SC(TB("R5b_estimates"), sprintf("label == '%s'", lab), col, d)
add("the OR per 10 minutes was {1.11} ({1.05}-{1.17}) with the monitor chosen at each time point, {1.11} ({1.03}-{1.19}) in the {502} surgeries with at least 95% coverage, {1.10} ({1.04}-{1.17}) and {1.10} ({1.04}-{1.16}) with carry-forward limits of 10 and 5 minutes, {1.09} ({1.02}-{1.16}) when each reading counted for 1 minute, and {1.10} ({1.04}-{1.17}) with the anaesthesia time window; the overall spline test P ranged from {0.002} to {0.029}",
    r5("混合时间点规则", "or"), r5("混合时间点规则", "lo"), r5("混合时间点规则", "hi"), r5("覆盖率 ≥95%（原暴露）", "or"), r5("覆盖率 ≥95%（原暴露）", "lo"), r5("覆盖率 ≥95%（原暴露）", "hi"),
    r5("覆盖率 ≥95%（原暴露）", "n", 0), r5("读数延续上限 10 分钟", "or"), r5("读数延续上限 10 分钟", "lo"), r5("读数延续上限 10 分钟", "hi"),
    r5("读数延续上限 5 分钟", "or"), r5("读数延续上限 5 分钟", "lo"), r5("读数延续上限 5 分钟", "hi"), r5("不填补（每读数最多 1 分钟）", "or"), r5("不填补（每读数最多 1 分钟）", "lo"), r5("不填补（每读数最多 1 分钟）", "hi"),
    r5("麻醉开始至结束窗口", "or"), r5("麻醉开始至结束窗口", "lo"), r5("麻醉开始至结束窗口", "hi"),
    SV(TB("R5b_estimates"), min(R5bE[label != "原规则（复算核对）"]$p_spline), 3, "6 个变体中样条整体 P 的最小值"), SV(TB("R5b_estimates"), max(R5bE[label != "原规则（复算核对）"]$p_spline), 3, "6 个变体中样条整体 P 的最大值"))
## 讨论
add("In this cohort of {730} patients", SV(FA, nrow(A), 0, "分析队列人数"))
add("The secondary linear model estimated {10}% higher odds per additional 10 minutes, about {1.5} percentage points of absolute risk",
    SV(TB("05_estimates"), 100 * (EST[section == "main"]$or - 1), 0, "(OR − 1) × 100"), gc5("线性", "平均边际风险差：每增加 10 分钟", "est"))
add("in the pre-specified specification curve summary, {20}% of all {576} specifications were statistically significant (null-distribution P = {0.020}), but the median effect was not distinguishable from the null (P = {0.077}); in a post hoc grouping, {44}% of continuous-exposure specifications were significant (P = {0.004})",
    r9("all_presd", "pct_sig", 0), r9("all_presd", "k", 0), r9("all_presd", "p_nsig", 3), r9("all_presd", "p_median", 3), r9("cont", "pct_sig", 0), r9("cont", "p_nsig", 3))
add("A relative threshold showed no association (OR {1.00}, {0.98}-{1.01}), and binary exposure definitions did not show a significant association overall ({22} of {360} binary specifications significant, null-distribution P = {0.197}; entropy balancing OR {1.25}, {0.89}-{1.78})",
    ORCI05("^3\\. 较术前基线下降", 1), ORCI05("^3\\. 较术前基线下降", 2), ORCI05("^3\\. 较术前基线下降", 3), r9("bin", "n_sig", 0), r9("bin", "k", 0), r9("bin", "p_nsig", 3),
    SC(TB("05b_estimates"), "grepl('Entropy', label)", "or", 2), SC(TB("05b_estimates"), "grepl('Entropy', label)", "lo", 2), SC(TB("05b_estimates"), "grepl('Entropy', label)", "hi", 2))
add("in the 24 hours before operating-room entry (median {93} mmHg)", ST(F05b, "术前基线 MAP（mmHg）：.*中位 ([0-9]+)", 1, 0))
add("the median exposure was {48} minutes and only {6.4}% of patients had none", ST(F05b, "^暴露分布：中位数 ([0-9]+) 分钟", 1, 0), ST(F05b, "为 0 者 [0-9]+ \\(([0-9.]+)%\\)", 1, 1))
add("{22} of the {360} binary specifications ({6}%) were significant, which the null distribution did not distinguish from chance (P = {0.197}), and entropy balancing gave an OR of {1.25} ({0.89}-{1.78})",
    r9("bin", "n_sig", 0), r9("bin", "k", 0), r9("bin", "pct_sig", 0), r9("bin", "p_nsig", 3),
    SC(TB("05b_estimates"), "grepl('Entropy', label)", "or", 2), SC(TB("05b_estimates"), "grepl('Entropy', label)", "lo", 2), SC(TB("05b_estimates"), "grepl('Entropy', label)", "hi", 2))
add("were modest: {1.28} (confidence limit {1.16}) for the linear per-10-minute OR, which reflects a small increment, and {2.01} (confidence limit {1.51}) for the linear contrast of 60 versus 0 minutes; for the reported spline contrasts the confidence-limit E-value was {1.00}",
    EV, EVl, ST(F05d, "60 vs 0 分钟 [0-9.]+ \\([0-9.–]+\\)；E 值 ([0-9.]+) / ([0-9.]+)", 1, 2), ST(F05d, "60 vs 0 分钟 [0-9.]+ \\([0-9.–]+\\)；E 值 ([0-9.]+) / ([0-9.]+)", 2, 2),
    ST(F05d, "^ 1\\.53 \\(0\\.83–2\\.83\\)；E 值 ([0-9.]+) / ([0-9.]+)", 2, 2))
add("for the reported spline contrasts the confidence-limit E-value was {1.00}", ST(F05d, "^ 1\\.12 \\(0\\.72–1\\.74\\)；E 值 ([0-9.]+) / ([0-9.]+)", 2, 2), note = "第二个来源（IQR 对比）")
add("for the reported spline contrasts the confidence-limit E-value was {1.00}", ST(F05d, "^ 1\\.03 \\(0\\.82–1\\.29\\)；E 值 ([0-9.]+) / ([0-9.]+)", 2, 2), note = "第三个来源（10 vs 0 对比）")
r6 <- function(lab, col) SC(TB("R6_estimates"), sprintf("label == '%s'", lab), col, 2)
add("(OR per 10 minutes {1.10}, {1.04}-{1.16}) or adding a procedure type by duration interaction ({1.10}, {1.04}-{1.16}; interaction P = {0.33}) did not change the estimate; within procedure types, the OR was {1.09} ({0.98}-{1.22}) for colorectal, {1.12} ({1.04}-{1.21}) for pancreatic, and {1.04} ({0.82}-{1.33}) for other resections",
    r6("时长改为 rcs(log 时长, 4)", "or"), r6("时长改为 rcs(log 时长, 4)", "lo"), r6("时长改为 rcs(log 时长, 4)", "hi"), r6("加入手术类型 × log 时长", "or"), r6("加入手术类型 × log 时长", "lo"), r6("加入手术类型 × log 时长", "hi"),
    ST(FR6, "交互项似然比检验 P = ([0-9.]+)", 1, 2), r6("分层：结直肠", "or"), r6("分层：结直肠", "lo"), r6("分层：结直肠", "hi"), r6("分层：胰腺", "or"), r6("分层：胰腺", "lo"), r6("分层：胰腺", "hi"),
    r6("分层：其他（胃、食管、肝胆）", "or"), r6("分层：其他（胃、食管、肝胆）", "lo"), r6("分层：其他（胃、食管、肝胆）", "hi"))
BA <- TB("R5_bland_altman")
add("(median interval {3} minutes, versus {1} minute for arterial lines)", ST(FR5, "^\\s*无创袖带\\s+[0-9]+\\s+[0-9.]+%\\s+[0-9.]+%\\s+([0-9.]+) \\(", 1, 0), ST(FR5, "^\\s*有创动脉\\s+[0-9]+\\s+[0-9.]+%\\s+[0-9.]+%\\s+([0-9.]+) \\(", 1, 0))
add("arterial MAP was on average {3.2} mmHg lower than a cuff reading within 2 minutes (95% limits of agreement {-32.8} to {26.4} mmHg, not adjusted for repeated pairs within the same surgery; averaged by surgery, the mean difference was {-3.7} mmHg with a between-surgery SD of {9.1} mmHg)",
    SC(BA, "TRUE", "bias", 1, absval = TRUE), SC(BA, "TRUE", "loa_lo", 1), SC(BA, "TRUE", "loa_hi", 1), SC(BA, "TRUE", "bias_by_case", 1), SC(BA, "TRUE", "sd_by_case", 1))
add("(for example, {130} of {138} patients with hypertension)", ST(FR4, "^\\s*htn\\s+([0-9]+)\\s+\\S+\\s+([0-9]+)$", 2, 0), ST(FR4, "^\\s*htn\\s+([0-9]+)\\s+\\S+\\s+([0-9]+)$", 1, 0))
r4 <- function(lab, col) SC(TB("R4_estimates"), sprintf("label == '%s'", lab), col, 2)
add("among the {111} patients with both preoperative haemoglobin and creatinine", ST(FR4, "两项化验都有的子集：([0-9]+) 台；事件 ([0-9]+)", 1, 0))
add("(post hoc; OR per 10 minutes {1.11}, {0.94}-{1.30}, versus {1.08}, {0.91}-{1.27} with diagnosis-based definitions in the same patients)",
    r4("化验子集，化验定义（post hoc）", "or"), r4("化验子集，化验定义（post hoc）", "lo"), r4("化验子集，化验定义（post hoc）", "hi"), r4("化验子集，诊断定义", "or"), r4("化验子集，诊断定义", "lo"), r4("化验子集，诊断定义", "hi"))
add("with fewer than {3} events per model degree of freedom ({38} events)", SV(paste(FR4, F05, sep = "；"), 38 / 16, 0, "38 事件 / 16 自由度（应 <3）", mode = "ub"),
    ST(FR4, "两项化验都有的子集：([0-9]+) 台；事件 ([0-9]+)", 2, 0))
cov7 <- function() { L <- lines_of(FR7); v <- as.numeric(sub("%$", "", regmatches(L, regexpr("[0-9.]+%$", L))[grepl("^\\s*(胰腺|结直肠|食管|胃|肝胆)\\s", L[grepl("[0-9.]+%$", L)])])); v }
cv7 <- cov7()
add("Blood-loss recording varied by procedure type ({57}%-{83}%)", SV(FR7, min(cv7), 0, "各术式出血记录覆盖率的最小值"), SV(FR7, max(cv7), 0, "各术式出血记录覆盖率的最大值"))
r7 <- function(lab, col, d = 2) SC(TB("R7b_estimates"), sprintf("label == '%s'", lab), col, d)
add("In a post hoc analysis of the {579} surgeries with a record", r7("出血子集，不加出血量", "n", 0))
add("The OR per 10 minutes was {1.08} ({1.02}-{1.15}) without blood loss, {1.08} ({1.01}-{1.14}) with the maximum, and {1.08} ({1.01}-{1.15}) with the sum, and the overall spline test in this subset went from P = {0.044} to P = {0.070} and P = {0.060}",
    r7("出血子集，不加出血量", "or"), r7("出血子集，不加出血量", "lo"), r7("出血子集，不加出血量", "hi"),
    r7("出血子集，+ log(1+出血量，最大值)", "or"), r7("出血子集，+ log(1+出血量，最大值)", "lo"), r7("出血子集，+ log(1+出血量，最大值)", "hi"),
    r7("出血子集，+ log(1+出血量，多条记录取和)", "or"), r7("出血子集，+ log(1+出血量，多条记录取和)", "lo"), r7("出血子集，+ log(1+出血量，多条记录取和)", "hi"),
    r7("出血子集，不加出血量", "p_spline", 3), r7("出血子集，+ log(1+出血量，最大值)", "p_spline", 3), r7("出血子集，+ log(1+出血量，多条记录取和)", "p_spline", 3))
add("(median {3.5} hours)", ST(FR8, "术后住院中位 ([0-9.]+) 小时", 1, 1))
add("excluding them did not change the estimate (post hoc; OR per 10 minutes {1.10}, {1.04}-{1.17})", r8("(5) 排除术后住院 <1 天", "or"), r8("(5) 排除术后住院 <1 天", "lo"), r8("(5) 排除术后住院 <1 天", "hi"))
add("it was based on only {14} surgeries", ST(F04, "^\\s*其他\\s+([0-9]+)\\s+[0-9.]+$", 1, 0))
add("The cancer diagnosis came only from the undated table for {133} patients ({18.2}%), and {12} pancreatic", ST(FR4, "仅无日期既往史\\s+([0-9]+)", 1, 0),
    SV(FR4, 100 * as.numeric(ST(FR4, "仅无日期既往史\\s+([0-9]+)", 1, 0)$value) / 730, 1, "133 / 730"), ST(FR4, "^\\s*胰腺\\s+184\\s+[0-9]+\\s+([0-9]+)$", 1, 0))
add("restricted to surgeries with a cancer diagnosis at the index visit (OR {1.11}, {1.04}-{1.18})", ORCI05("^4\\.", 1), ORCI05("^4\\.", 2), ORCI05("^4\\.", 3))
add("Intraoperative blood loss was recorded for {79.3}% of surgeries and baseline readings at least 2 hours before operating-room entry for {23.8}%",
    ST(FR7, "有 QBL 记录的手术：([0-9]+) / 730（([0-9.]+)%）", 2, 1), ST(F05d, "覆盖率：([0-9]+) \\(([0-9.]+)%\\)", 2, 1))
add("excluding the {73} surgeries that began more than 24 hours after admission, a crude proxy, gave a similar estimate (post hoc; OR {1.11}, {1.04}-{1.18})",
    ST(FR7, "入院 >24 小时后才手术：([0-9]+)", 1, 0), r7("排除入院 >24 小时后手术", "or"), r7("排除入院 >24 小时后手术", "lo"), r7("排除入院 >24 小时后手术", "hi"))
## 结论
add("(overall test of the pre-specified spline model, P = {0.004}), with an estimated OR of {1.10} per 10 minutes", pS(P_OV), pS(LIN, "or", 2))
## 图注
add("restricted cubic spline with three knots (at {1}, {15}, and {74} minutes", ST(F05, "样条节点（分钟）：([0-9.]+) / ([0-9.]+) / ([0-9.]+)", 1, 0), ST(F05, "样条节点（分钟）：([0-9.]+) / ([0-9.]+) / ([0-9.]+)", 2, 0),
    ST(F05, "样条节点（分钟）：([0-9.]+) / ([0-9.]+) / ([0-9.]+)", 3, 0))
add("shown up to the 95th percentile of exposure ({91} minutes). Overall test P = {0.004}; test of non-linearity P = {0.556}", ST(F05, "P95 = ([0-9]+) 分钟", 1, 0), pS(P_OV), pS(P_NL))
add("surgeries with 0 minutes (n = {149}); the last bar spans {70}–{91} minutes", SC(TB("R15_exposure_bins"), "lo == 0 & hi == 0", "n", 0), SC(TB("R15_exposure_bins"), "hi == p95", "lo", 0), SC(TB("R15_exposure_bins"), "hi == p95", "hi", 0))
add("Specification curve for all {576} specifications, on the pre-specified scales. (A) {216} specifications with a continuous exposure", r9("all", "k", 0), r9("cont", "k", 0))
add("(B) {360} specifications with a binary exposure", r9("bin", "k", 0))
add("the pre-specified summary across all {576} specifications (median OR", r9("all_presd", "k", 0))
add("from the same {2,000} parametric-bootstrap replicates", r9("all_presd", "n_null", 0))
add("reported separately from the {576} original specifications", r9("all", "k", 0))
add("[a] BMI missing in {171} patients ({23.4}%)", ST(F05, "BMI 缺失 ([0-9]+) \\(([0-9.]+)%\\)", 1, 0), ST(F05, "BMI 缺失 ([0-9]+) \\(([0-9.]+)%\\)", 2, 1))
M <- Filter(function(e) length(e$src) > 0, M)

# ---------- 非 R0 结果数字：排除模板（类别） ----------
X <- list(); ex <- function(cat, ...) for (t in c(...)) X[[length(X) + 1]] <<- list(tpl = t, cat = cat)
ex("方案定义的阈值、单位与分组（设计常数）",
   "MAP) below {65} mmHg", "below {65} mmHg", "below {55} mmHg", "below {55}, {60}, {65}, or {70} mmHg", "fall of ≥{20}% or ≥{30}%", "more than {20}% below",
   "fall of {20}% from", "per {10} minutes", "per-{10}-minute", "per additional {10} minutes", "every additional {10} minutes", "each additional {10} minutes", "{10} additional minutes",
   "increased by {10} minutes", "OR per {10} minutes", "the {75}th percentile", "{75}th-percentile", "exceeded the {75}th percentile", "the {90}th instead of the {75}th percentile",
   "the {90}th percentile as the threshold", "about {25}% of patients have the outcome", "about {25}% in every procedure type", "fewer than {30} surgeries", "at least {30} surgeries",
   "within {7} days", "at least {0.3} mg/dL above baseline within {48} hours, or at least {1.5} times baseline within {7} days", "up to {30} days before surgery", "the {0.3} mg/dL criterion",
   "within {48} hours", "within {30} days before operating-room entry, <{4.0} mg/dL", "within {30} days, because", "younger than {18} years",
   "(fewer than {10} readings or coverage of less than {50}% of the case duration)", "at least {10} arterial flowsheet records", "(systolic + {2} × diastolic)/{3}",
   "below {20} or above {200} mmHg", "for at most {15} minutes", "ASA) physical status ({1}-{2}, {3}, {4}-{5})", "ASA physical status {4}-{5}", "less than {90}% coverage",
   "fewer than {11} patients had the diagnosis", "exposure group ({0}, >{0}-{5}, >{5}-{15}, >{15}-{30}, and >{30} minutes)", "exposure of ≥{15} versus <{15} minutes",
   "were below {0.1}", "in the {24} hours before operating-room entry", "any episode of ≥{5} minutes", "({20}-{200} or {40}-{160} mmHg)", "({5} or {15} minutes)", "at their {67}th percentile",
   "was {0.1} or more", "after weighting ≥{0.1}", "after weighting {0.1} or more", "set to {0}, {15}, {30}, or {60} minutes", "at the {99}th percentile", "at its {99}th percentile",
   "(required ≥{80}% coverage)", "at least {2} hours before", "(required ≥{50}% coverage", "(days {0}-{5}, {5}-{10}, and after {10})", "more than {24} hours after",
   "at least {95}% monitoring coverage", "at least {95}% coverage", "for at most {10} or {5} minutes, or counting each reading for only {1} minute", "within {2} minutes of each other",
   "within {2} minutes", "fewer than {11} surgeries", "pre-set {80}% threshold", "fewer than {11} other resections", "less than {1} day", "Twenty-one", "with {four} knots",
   "≥{15} vs <{15} minutes", "below {0.05}", "the {75}th versus {25}th percentile", "on day {2}", "on day {5}", "on day {10}", "for days {0}-{5}", "for days {5}-{10}", "after day {10}",
   "carry-forward limits of {10} and {5} minutes", "counted for {1} minute", "the >{0}-{5}, >{5}-{15}, and >{15}-{30} minute groups", "more than {30} minutes", "of {60} versus {0} minutes",
   "for {60} versus {0} minutes", "({10}, IQR, and {60} versus {0} minutes", "up to {60} minutes", "excluded {1} only above", "relative to {0} minutes", "with {0} minutes", "{60} versus {0}",
   "{60}-versus-{0}", "{10}-versus-{0}", "{10} versus {0} minutes", "Because {60} minutes", "exposure above {2}/√n", "below {65} mmHg intraoperatively", "fewer than {11} surgeries merged",
   "({1.00} indicates that the confidence interval includes the null)", "P < {0.05}", "P ≥ {0.05}", "≥{5} minutes", "after weighting ≥{0.1})", "the {95}th percentile of exposure", "pointwise {95}% CI",
   "{95}% CIs", "the {90}th percentile", "{90}th percentile 63", "log({1} + blood loss)", "(k + {1})/(N + {1})", "sqrt(P({1} − P)", "below {65} mmHg at least once",
   "MAP of {65} mmHg", "Readings below {20} or above {200}", "{95}% limits of agreement", "less than {50}%", "below {80} mmHg for {10} minutes",
   "procedure-specific {75}th percentile", "({95}% CI", "intervals including {1}.", "intervals included {1};", "fewer than {30} was hepatobiliary", "its {75}th percentile",
   "fewer than {11} patients; tables", "MAP < {65} mmHg", "(coverage < {90}%)", "below both {55} and {65} mmHg", "above the {95}th percentile", "[per {10} min]")
ex("编号（图、表、补充材料、列举、方案条目）", "ICD-{9}", "ICD-{10}", "commit {1}d6ebee")
ex("编号（图、表、补充材料、列举、方案条目）", "Figure {1}", "Figure {2}", "Figure {3}", "Figure {4}", "Figure {4}B", "Table {1}", "Table {2}", "({1}) inverse", "; ({2}) alternative",
   "; ({3}) a relative", "; ({4}) restriction", "; ({5}) exclusion", "; ({6}) restriction", "; ({7}) additional", "; ({8}) E-values", "; and ({9}) multiple", "analysis ({7})",
   "robustness analysis {8})", "Three separate", "({1}) Creation", "({2}) Data access", "({3}) This secondary")
ex("日期、版本与标识", "(commit 1d6ebee, {9} October {2026})", "made on {9} October {2026}", "(entry “Heart failure”, {9} October {2026}", "R {4.6.1}", "from {2017} to {2022}",
   "ICD-9 {150}-{157} or {159}")
ex("文献数值（引用他人研究）", "ratio of length of stay of {1.05}", "A study of {100} patients", "reported a larger OR ({4.56})", "a fixed {11}-day cut-off", "adjusted OR of about {1.5}",
   "of more than {10} minutes", "sustained for {1} minute", "in {303} pancreatoduodenectomies", "(OR {1.65} per {10}% fall)", "(mean MAP {117} mmHg)", "trial of {7,490} patients",
   "({13.9}% vs {14.0}%; hazard ratio {0.99}, {0.88}-{1.12})", "in {292} high-risk patients")

# ---------- 模板匹配 ----------
find_tpl <- function(tpl, secs) {
  tr <- tpl_re(tpl); out <- list()
  for (r in which(BODY$section %in% secs)) {
    m <- gregexpr(tr$re, BODY$text[r], perl = TRUE)[[1]]
    if (m[1] == -1) next
    cs <- attr(m, "capture.start"); cl <- attr(m, "capture.length")
    for (h in seq_along(m)) for (k in seq_along(tr$nums)) out[[length(out) + 1]] <- data.table(row = r, k = k, start = cs[h, k], end = cs[h, k] + cl[h, k] - 1, shown = tr$nums[k])
  }
  rbindlist(out)
}
cmp_item <- function(shown, it) {
  if (nzchar(it$err) || is.null(it$value) || (length(it$value) == 1 && is.na(it$value))) return(list(re = "（未取到）", ok = "未能核对：" %s% it$err))
  if (it$mode == "lt") return(list(re = sprintf("%.6g", as.numeric(it$value)), ok = if (as.numeric(it$value) < as.numeric(norm_num_str(shown))) "一致" else "不一致"))
  if (it$mode == "ub") return(list(re = sprintf("%.4g", as.numeric(it$value)), ok = if (as.numeric(it$value) < as.numeric(norm_num_str(shown))) "一致" else "不一致"))
  if (is.na(it$d)) { r <- norm_num_str(gsub("[–−]", "-", it$value)); return(list(re = r, ok = if (identical(norm_num_str(gsub("[–−]", "-", shown)), r)) "一致" else "不一致")) }
  r <- sprintf(paste0("%.", it$d, "f"), as.numeric(it$value)); list(re = r, ok = if (same_disp(shown, as.numeric(it$value), it$d)) "一致" else "不一致")
}
`%s%` <- function(a, b) paste0(a, b)
ROWS <- list(); COVER <- list(); NOTFOUND <- character()
for (e in M) {
  f <- find_tpl(e$tpl, SCOPE)
  if (!nrow(f)) { NOTFOUND <- c(NOTFOUND, e$tpl); ROWS[[length(ROWS) + 1]] <- data.table(数值 = paste(regmatches(e$tpl, gregexpr("\\{[^}]*\\}", e$tpl))[[1]], collapse = " "), 位置 = "（稿件中未找到该段原文）",
                                                 来源文件 = "", 来源取值 = "", 重算值 = "", 是否一致 = "稿件中未找到", 说明 = substr(e$tpl, 1, 120)); next }
  stopifnot(max(f$k) == length(e$src))
  for (j in seq_len(nrow(f))) { it <- e$src[[f$k[j]]]; cr <- cmp_item(f$shown[j], it); b <- BODY[f$row[j]]
    ROWS[[length(ROWS) + 1]] <- data.table(数值 = f$shown[j], 位置 = sprintf("%s%s：段落 %d，第 %d 字符", b$section, if (nzchar(b$subsection)) paste0(" / ", b$subsection) else "", b$i, f$start[j]),
                                           来源文件 = it$file, 来源取值 = it$desc, 重算值 = cr$re, 是否一致 = cr$ok, 说明 = e$note)
    COVER[[length(COVER) + 1]] <- data.table(row = f$row[j], start = f$start[j], end = f$end[j]) }
}
EXCL <- list()
for (e in X) { f <- find_tpl(e$tpl, c(SCOPE, "Introduction")); if (nrow(f)) EXCL[[length(EXCL) + 1]] <- f[, .(row, start, end, shown, cat = e$cat)] }
EXCL <- rbindlist(EXCL); COVER <- unique(rbindlist(COVER))

# ---------- 覆盖检查：全部数字记号 ----------
BODY[, row := .I]; TOK <- BODY[, num_tokens(text), by = .(row, section, i)]
covered <- function(tk, cv) if (!nrow(cv)) rep(FALSE, nrow(tk)) else mapply(function(r, s, e) any(cv$row == r & cv$start <= s & cv$end >= e), tk$row, tk$start, tk$end)
TOK[, 已核对 := covered(TOK, COVER)]
TOK[, 类别 := NA_character_]
if (nrow(EXCL)) for (j in seq_len(nrow(EXCL))) TOK[row == EXCL$row[j] & start >= EXCL$start[j] & end <= EXCL$end[j] & !已核对 & is.na(类别), 类别 := EXCL$cat[j]]
TOK[section == "Introduction" & !已核对 & is.na(类别), 类别 := "文献数值（引言）"]
UNCL <- TOK[!已核对 & is.na(类别)]
UNCL[, 上下文 := mapply(function(r, s, e) substr(BODY$text[r], max(1, s - 50), min(nchar(BODY$text[r]), e + 30)), row, start, end)]

# ---------- Table 1：由分析数据独立重算（同 07_manuscript_tables.R 的算法） ----------
a <- copy(A)
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, invasive := as.integer(bp_source == "有创动脉")]
a[, g := cut(min_below65, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0", ">0-5", ">5-15", ">15-30", ">30"))]
lv <- levels(a$g)
smd_c <- function(x1, x2) (mean(x1, na.rm = TRUE) - mean(x2, na.rm = TRUE)) / sqrt((var(x1, na.rm = TRUE) + var(x2, na.rm = TRUE)) / 2)
smd_b <- function(x1, x2) { p1 <- mean(x1, na.rm = TRUE); p2 <- mean(x2, na.rm = TRUE); s <- sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / 2); if (s == 0) 0 else (p1 - p2) / s }
maxsmd <- function(x, f) { o <- 0; for (i in seq_along(lv)) for (j in seq_along(lv)) if (i < j) o <- max(o, abs(f(x[a$g == lv[i]], x[a$g == lv[j]])), na.rm = TRUE); o }
qtxt <- function(z, d) { q <- quantile(z, c(.25, .5, .75), na.rm = TRUE); c(q[2], q[1], q[3]) }
RT <- list()   # 每行：特征、各组与合计的数字向量、SMD
rt <- function(lab, cells, smd = NA) RT[[length(RT) + 1]] <<- list(lab = lab, cells = cells, smd = smd)
rt("N", c(lapply(lv, function(l) sum(a$g == l)), list(nrow(a))))
cont <- function(v, lab, d) rt(lab, c(lapply(lv, function(l) qtxt(a[[v]][a$g == l], d)), list(qtxt(a[[v]], d))), maxsmd(a[[v]], smd_c))
bin <- function(v, lab) { x <- a[[v]]; rt(lab, c(lapply(lv, function(l) { z <- x[a$g == l]; c(sum(z == 1, na.rm = TRUE), 100 * mean(z == 1, na.rm = TRUE)) }), list(c(sum(x == 1, na.rm = TRUE), 100 * mean(x == 1, na.rm = TRUE)))), maxsmd(x, smd_b)) }
cat_ <- function(v, lab) { x <- a[[v]]; rt(lab, NULL, max(sapply(levels(x), function(k) maxsmd(as.integer(x == k), smd_b))))
  for (k in levels(x)) rt(k, c(lapply(lv, function(l) { z <- x[a$g == l]; c(sum(z == k, na.rm = TRUE), 100 * mean(z == k, na.rm = TRUE)) }), list(c(sum(x == k, na.rm = TRUE), 100 * mean(x == k, na.rm = TRUE))))) }
cont("age", "Age", 0); bin("female", "Female"); cont("bmi", "BMI", 1); cat_("asa3", "ASA"); cat_("proc", "Procedure"); bin("mis", "Laparoscopic"); cont("case_min", "Case duration", 0)
bin("dx_htn", "Hypertension"); bin("dx_dm", "Diabetes"); bin("dx_ckd", "Chronic kidney"); bin("dx_anemia", "Anaemia"); bin("dx_hf", "Heart failure"); bin("invasive", "Arterial line")
DT1 <- TABS[[which(vapply(TABS, function(t) grepl("^Characteristic", t[1, 1]), logical(1)))]]
stopifnot(nrow(DT1) - 1 == length(RT))
T1R <- list()
for (r in seq_along(RT)) { e <- RT[[r]]; rowtxt <- DT1[r + 1, ]
  digs_for <- function(lab) if (lab %in% c("Age", "Case duration")) c(0, 0, 0) else if (lab == "BMI") c(1, 1, 1) else if (lab == "N") 0 else c(0, 1)
  if (!is.null(e$cells)) for (cc in seq_along(e$cells)) {
    shown <- num_tokens(rowtxt[cc + 1])$tok
    val <- e$cells[[cc]]; dg <- digs_for(e$lab)
    for (k in seq_along(val)) { ok <- k <= length(shown) && same_disp(shown[k], val[k], dg[k])
      T1R[[length(T1R) + 1]] <- data.table(数值 = if (k <= length(shown)) shown[k] else "（缺）", 位置 = sprintf("Table 1：%s 行，%s 列，第 %d 个数", sub("&nbsp;", "", trimws(rowtxt[1])), DT1[1, cc + 1], k),
        来源文件 = FA, 来源取值 = "按 07_manuscript_tables.R 的算法重算", 重算值 = sprintf(paste0("%.", dg[k], "f"), val[k]), 是否一致 = if (ok) "一致" else "不一致", 说明 = "") } }
  if (!is.na(e$smd)) { shown <- trimws(rowtxt[length(rowtxt)]); ok <- same_disp(shown, e$smd, 2)
    T1R[[length(T1R) + 1]] <- data.table(数值 = shown, 位置 = sprintf("Table 1：%s 行，Max SMD 列", trimws(rowtxt[1])), 来源文件 = FA, 来源取值 = "各组两两比较的最大 |SMD|（重算）",
                                         重算值 = sprintf("%.2f", e$smd), 是否一致 = if (ok) "一致" else "不一致", 说明 = "") }
}
T1R <- rbindlist(T1R)

# ---------- Table 2：与 05d 的对比表和 g 计算表比较 ----------
DT2 <- TABS[[which(vapply(TABS, function(t) grepl("^Quantity", t[1, 1]), logical(1)))]]
CT <- csv_of(TB("05d_contrasts")); GC <- csv_of(TB("05d_gcomp"))
ct_nums <- function(row, col) as.numeric(regmatches(CT[[col]][row], gregexpr("[0-9]+\\.[0-9]+", CT[[col]][row]))[[1]])   # OR、下限、上限、E 点、E 界
gcv <- function(mdl, mt) { r <- GC[GC$model == mdl & GC$metric == mt, ]; 100 * c(r$est, r$lo, r$hi) }   # 基础下标，避免与列名同名
T2MAP <- list(
  list("OR per 10 minutes", function(m) ct_nums(1, m)[1:3], 2), list("OR, IQR contrast", function(m) ct_nums(2, m)[1:3], 2), list("OR, 60 vs 0", function(m) ct_nums(3, m)[1:3], 2),
  list("Standardised risk, all 0", function(m) gcv(m, "平均风险：所有人 0 分钟"), 1), list("Standardised risk, all 15", function(m) gcv(m, "平均风险：所有人 15 分钟"), 1),
  list("Standardised risk, all 30", function(m) gcv(m, "平均风险：所有人 30 分钟"), 1), list("Standardised risk, all 60", function(m) gcv(m, "平均风险：所有人 60 分钟"), 1),
  list("Risk difference, 15 vs 0", function(m) gcv(m, "风险差：15 vs 0 分钟"), 1), list("Risk difference, 30 vs 0", function(m) gcv(m, "风险差：30 vs 0 分钟"), 1),
  list("Risk difference, 60 vs 0", function(m) gcv(m, "风险差：60 vs 0 分钟"), 1), list("Average risk difference", function(m) gcv(m, "平均边际风险差：每增加 10 分钟"), 1),
  list("E-value, per 10", function(m) ct_nums(1, m)[4:5], 2), list("E-value, IQR", function(m) ct_nums(2, m)[4:5], 2), list("E-value, 60 vs 0", function(m) ct_nums(3, m)[4:5], 2))
T2R <- list()
for (r in 2:nrow(DT2)) { lab <- DT2[r, 1]; mp <- T2MAP[[which(vapply(T2MAP, function(z) startsWith(lab, z[[1]]), logical(1)))]]
  for (cc in 2:3) { model <- c("样条模型", "线性模型")[cc - 1]; gmodel <- c("样条", "线性")[cc - 1]
    val <- if (grepl("^(Standardised|Risk|Average)", lab)) mp[[2]](gmodel) else mp[[2]](model)
    shown <- num_tokens(DT2[r, cc])$tok
    lab_num <- regmatches(lab, gregexpr("[0-9]+", lab))[[1]]
    for (k in seq_along(val)) { ok <- k <= length(shown) && same_disp(shown[k], val[k], mp[[3]])
      T2R[[length(T2R) + 1]] <- data.table(数值 = if (k <= length(shown)) shown[k] else "（缺）", 位置 = sprintf("Table 2：%s 行，%s 列，第 %d 个数", lab, DT2[1, cc], k),
        来源文件 = if (grepl("^(Standardised|Risk|Average)", lab)) TB("05d_gcomp") else TB("05d_contrasts"), 来源取值 = paste(if (grepl("^(Standardised|Risk|Average)", lab)) gmodel else model, mp[[1]]),
        重算值 = sprintf(paste0("%.", mp[[3]], "f"), val[k]), 是否一致 = if (ok) "一致" else "不一致", 说明 = "") } } }
T2R <- rbindlist(T2R)

# ---------- 输出 ----------
MAT <- rbind(rbindlist(ROWS), T1R, T2R)
fwrite(MAT, file.path(U9_DIR, "U9_0b_ms_matrix.csv"), bom = TRUE)
EXO <- TOK[已核对 == FALSE, .(区块 = section, 段落 = i, 数字 = tok, 类别 = fifelse(is.na(类别), "未归类", 类别))]
fwrite(EXO, file.path(U9_DIR, "U9_0b_ms_excluded.csv"), bom = TRUE)
cat(sprintf("正文模板 %d 个（稿件中未找到 %d 个）；矩阵 %d 行：一致 %d，不一致 %d，未能核对 %d\n", length(M), length(NOTFOUND), nrow(MAT), sum(MAT$是否一致 == "一致"),
            sum(MAT$是否一致 == "不一致"), sum(grepl("未能核对|未找到", MAT$是否一致))))
cat(sprintf("正文数字记号 %d 个：已核对 %d，归为非 R0 结果 %d，未归类 %d\n", nrow(TOK), sum(TOK$已核对), sum(!TOK$已核对 & !is.na(TOK$类别)), nrow(UNCL)))
if (length(NOTFOUND)) { cat("\n稿件中未找到的模板：\n"); cat(NOTFOUND, sep = "\n") }
if (any(MAT$是否一致 != "一致")) { cat("\n不一致或未能核对：\n"); print(MAT[是否一致 != "一致"], nrows = 200) }
if (nrow(UNCL)) { cat("\n未归类的数字：\n"); print(UNCL[, .(section, i, tok, 上下文)], nrows = 500) }
