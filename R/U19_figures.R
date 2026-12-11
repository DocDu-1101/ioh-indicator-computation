# ============================================================
# U19（2026-10-16）：稿件新增的图与补充表（两轮补充分析并入稿件）
# 只读取已保存的汇总结果（output_safe/ 下的 md 报告与 U9_tables/V2_moduleF_*.csv、U19_counts.txt），不读取任何行级数据，不拟合任何模型
# 输出：
#   manuscript/figures/Figure5_moduleF_heatmap.(png|pdf)      模块 F 热图（D3 的真 κ 与 RE_lin；主要情形 OR 1.10）
#   manuscript/figures/FigureS6_moduleE_E3.png                 直接复制 output_safe/V2_moduleE_results_E3.png
#   manuscript/figures/FigureS7_moduleI_forest.(png|pdf)       模块 I 森林图
#   manuscript/figures/FigureS8_moduleF_categories.(png|pdf)   模块 F 的 v1.1 三类判定比例（M1、M5）
#   manuscript/U19_supp_tables.md                              Table S5–S11 与 S13 各表（markdown；由 insert 模式原样插入 supplement.md）
# 用法：Rscript R/U19_figures.R            生成图与表
#       Rscript R/U19_figures.R insert     另外把 supplement.md 中的占位行 [[U19:名称]] 替换为对应表块（只替换占位行）
# 版式同 06_figures.R：Okabe–Ito 配色、无网格、pointsize 8、文字 ≥ 8 pt；PNG 300 dpi（U19 指令）与 PDF
# ============================================================
source("config.R")
args <- commandArgs(trailingOnly = TRUE)
U9T <- file.path(OUT_DIR, "U9_tables"); FIGD <- file.path("manuscript", "figures")
OI <- c(blue = "#0072B2", verm = "#D55E00", orange = "#E69F00", sky = "#56B4E9", green = "#009E73", grey = "#999999")
INK <- "#000000"; INK2 <- "#333333"; W2 <- 174
MINUS <- "\u2212"; GE <- "\u2265"

# ---------- 读取 md 报告中的表 ----------
md_lines <- function(f) readLines(file.path(OUT_DIR, f), encoding = "UTF-8", warn = FALSE)
md_table <- function(x, after = NULL, k = 1) {          # 第 after 行（固定字符串）之后的第 k 张表
  i0 <- if (is.null(after)) 0 else grep(after, x, fixed = TRUE)[1]
  if (is.na(i0)) stop("找不到：", after)
  tl <- grepl("^\\|", x); tl[seq_len(i0)] <- FALSE
  r <- rle(tl); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  b <- which(r$values)[k]; if (is.na(b)) stop("找不到表：", after)
  L <- x[starts[b]:ends[b]]
  cells <- lapply(strsplit(sub("^\\|", "", sub("\\|\\s*$", "", L)), "|", fixed = TRUE), function(z) trimws(gsub("\\*\\*", "", z)))
  dt <- as.data.table(do.call(rbind, cells[-(1:2)])); setnames(dt, make.unique(cells[[1]])); dt
}
cl <- function(s) {                                       # 中文括号、「至」、ASCII 负号统一为稿件写法
  s <- gsub("（", " (", s, fixed = TRUE); s <- gsub("）", ")", s, fixed = TRUE); s <- gsub(" 至 ", " to ", s, fixed = TRUE)
  s <- gsub("(^|[ (])-([0-9])", paste0("\\1", MINUS, "\\2"), s)
  s <- gsub("([0-9])–(\u2212)", "\\1 to \\2", s)          # 「−3.10–12.27」中下限为负时改写为「to」
  s <- gsub("\\(\u2212([0-9.]+)–([0-9.]+)\\)", paste0("(", MINUS, "\\1 to \\2)"), s)
  gsub("  +", " ", trimws(s))
}
expect <- function(x, y) if (!identical(as.character(x), as.character(y))) stop("标签与预期不符：\n  ", paste(x, collapse = " | "), "\n  ", paste(y, collapse = " | "))
mdt <- function(d) { d <- as.data.table(d)
  c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
    apply(as.matrix(d[, lapply(.SD, function(z) trimws(as.character(z)))]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
f3 <- function(x) sprintf("%.3f", x); f4 <- function(x) sprintf("%.4f", x)
pm <- function(x) gsub("-", MINUS, x, fixed = TRUE)
BLK <- list(); blk <- function(name, ...) BLK[[name]] <<- c(...)

POP_EN <- c(`A-MOVER` = "MOVER arterial-line population", `A-VitalDB` = "VitalDB arterial-line population",
            `MOVER R0 队列` = "Main MOVER cohort", `VitalDB 主要人群` = "VitalDB primary cohort")
GRP_EN <- c(结直肠 = "Colorectal", 胰腺 = "Pancreatic", 胃 = "Gastric", 食管 = "Oesophageal", 肝胆 = "Hepatobiliary")
CLS_EN <- c(`无差异；实际等价` = "no difference detected; practically equivalent", `无法判断` = "inconclusive",
            `有差异但在界限内` = "difference detected but within the margin", `有差异且可能重要` = "difference detected and possibly important")
H_EN <- c(H1 = "H1 Cumulative minutes < 65", H2 = "H2 Minutes beyond 15", H3 = "H3 log(1 + minutes)", H4 = "H4 Area under 65 mmHg",
          H5 = "H5 Minutes < 55", H6 = "H6 Minutes in episodes < 3 min", H7 = paste0("H7 Minutes in episodes ", GE, " 10 min"),
          H8 = "H8 Minutes < 65 in first 30 min of monitoring")

# ============================================================
# Table S5：模块 H，四个人群全部指标（含 C 统计量与似然比检验）
# ============================================================
xh <- md_lines("V2_moduleH_results.md")
hinfo <- md_table(xh)                                   # 人群、例数、事件
s5 <- rbindlist(lapply(c("A-MOVER", "A-VitalDB", "MOVER R0 队列", "VitalDB 主要人群"), function(p) {
  t <- md_table(xh, paste0("## ", p)); expect(t$指标, if (grepl("^A-", p)) paste0("H", 1:8) else paste0("H", 1:5))
  inf <- hinfo[人群 == p]
  data.table(Population = sprintf("%s (n = %s; %s events)", POP_EN[[p]], formatC(as.integer(inf$例数), format = "d", big.mark = ","), inf$事件),
             Metric = H_EN[t$指标],
             `IQR (unit)` = ifelse(grepl("IQR = 0", t$标准化), "0 (per 10 minutes)", sub("^IQR（([0-9.]+)）$", "\\1", t$标准化)),
             `OR per IQR (95% CI)` = cl(t$`OR（每 IQR）`), `ΔAIC` = pm(t$ΔAIC), `C statistic (95% CI)` = cl(t$c统计量),
             `Lowest AIC (% of resamples)` = sub("%", "", t$AIC最低比例, fixed = TRUE),
             `LR test, metric added to H1 (P)` = t$`LR 加入 k（P）`, `LR test, H1 added to metric (P)` = t$`LR 加入 H1（P）`,
             `Within 2 AIC units of best` = ifelse(t$无法区分 == "是", "yes", "no")) }))
stopifnot(all(s5$`IQR (unit)` != ""), !any(grepl("IQR", s5$`IQR (unit)`)))
blk("TableS5", "**Table S5. Module H: all hypotension metrics in the four populations**", "", mdt(s5), "",
    paste0("Each metric was entered alone as a linear term per IQR in the cohort's model (Module A model in the arterial-line populations; full model in the main MOVER cohort and the VitalDB primary cohort). ",
           "ΔAIC is the AIC of the metric's model minus that of the H1 model. C statistics with 95% bootstrap CIs. Lowest AIC: proportion of 2,000 bootstrap resamples in which the metric had the lowest AIC among the metrics compared in that population. ",
           "LR: likelihood-ratio tests of adding the metric to the H1 model and of adding H1 to the metric's model (— for H1 itself). Within 2 AIC units of best: indistinguishable from the metric with the lowest AIC (pre-specified rule). ",
           "Pre-specified rule for a preferred metric: ΔAIC ", "\u2264", " ", MINUS, "4 and lowest AIC in ", GE, " 70% of resamples; no metric met it in any population, and no preference was replicated. ",
           "H6–H8 require continuous arterial data and were computed only in the arterial-line populations. Bootstrap failures: 0.0% in all four populations (1 resample in the MOVER arterial-line population failed only the stability check)."))

# ============================================================
# Table S6：模块 F 全部情形 × 版本（线性工作模型；§3.5 指标，附 MCSE）
# ============================================================
pr <- fread(file.path(U9T, "V2_moduleF_perf_rho.csv")); ef <- fread(file.path(U9T, "V2_moduleF_efficiency.csv")); la <- fread(file.path(U9T, "V2_moduleF_lambda.csv"))
xf <- md_lines("V2_moduleF_results.md")
cap <- md_table(xf, "## 1. 完成情况")[, .(情形 = as.integer(情形), capped = β封顶 == "是", or_ach = 校准所得OR)]
stopifnot(nrow(pr) == 268, nrow(ef) == 268, nrow(la) == 268, nrow(cap) == 64)
FF <- merge(pr, ef[, .(情形, version, RE_lin, RE_lin_mcse)], by = c("情形", "version"))
FF <- merge(FF, la[, .(情形 = idx, version, abs_err)], by = c("情形", "version"))
FF <- merge(FF, cap, by = "情形"); stopifnot(nrow(FF) == 268)
FF[, vo := match(version, c("D1", "D2", "D3", "D4", "R1"))]; setorder(FF, 情形, vo)
pmc <- function(p, m) sprintf("%.3f (%.3f)", p, m)
FF[, `:=`(m0 = 机制 == "M0", gam = ifelse(gamma0 == "", "as specified", "0"))]
s6a <- FF[, .(Scenario = 情形, Population = 人群, Mechanism = 机制, `Target OR` = sprintf("%.2f", OR), `γ` = gam,
             `Achieved OR` = ifelse(m0, "—", paste0(or_ach, ifelse(capped, "*", ""))), Version = version,
             `True κ (MCSE)` = ifelse(m0, "undefined (M0)", pmc(kappa, kappa_mcse)), `True ρ` = f3(true_rho),
             `Coverage (MCSE)` = pmc(coverage, coverage_mcse), `RE_lin (MCSE)` = ifelse(m0, "undefined (M0)", pmc(RE_lin, RE_lin_mcse)),
             `λc prediction error` = f4(abs_err))]
s6b <- FF[, .(Scenario = 情形, Population = 人群, Mechanism = 机制, `Target OR` = sprintf("%.2f", OR), `γ` = gam, Version = version,
             `v1.1: changed` = pmc(p_changed, p_changed_mcse), `v1.1: negligible` = pmc(p_negligible, p_negligible_mcse),
             `v1.1: inconclusive` = pmc(p_uncertain, p_uncertain_mcse), `v2.0: equivalent` = pmc(p_equivalent, p_equivalent_mcse),
             `v2.0: difference within margin` = pmc(p_diff_within, p_diff_within_mcse), `v2.0: difference possibly important` = pmc(p_diff_important, p_diff_important_mcse),
             `v2.0: inconclusive` = pmc(p_inconclusive, p_inconclusive_mcse))]
bv <- md_table(xf, "## 8. §3.4 bootstrap")
s6c <- bv[, .(Scenario = 情形, Version = 版本, Replicates = 重复数, `Sandwich CI coverage (MCSE)` = `夹心 CI 覆盖率 (MCSE)`,
              `Bootstrap CI coverage (MCSE)` = `bootstrap CI 覆盖率 (MCSE)`, `Mean sandwich SE` = `夹心 SE 均值`,
              `Mean bootstrap SE` = `bootstrap SE 均值`)]
fb <- md_table(xf, "### 1.1 按版本的失败")
s6d <- fb[, .(Method = c(lin = "Linear (Module A procedure)", bin = paste0(GE, "15-minute model"), sp = "Spline contrasts (Module E procedure)")[方法],
              Version = version, Replicates = formatC(as.integer(重复数), format = "d", big.mark = ","), Failures = trimws(失败), `Version 1.1 rule` = trimws(v11),
              `Stability check only` = trimws(仅稳定性), `Run error (3 retries)` = trimws(运行错误))]
cs <- md_table(xf, "## 7. 跨情形")
fk <- fread(file.path(U9T, "V2_moduleF_false_reassurance_kappa.csv"))
fk0 <- fk[mech != "M0"]; pk <- sum(fk0$p_negligible * fk0$n_rep) / sum(fk0$n_rep); mk <- sqrt(pk * (1 - pk) / sum(fk0$n_rep))
s6e <- data.table(Measure = c("False reassurance, ratio scale (true ρ outside 0.95–1.05; version 1.1 rule)", "False reassurance, 60 vs 15 minutes (true ratio outside 0.95–1.05)",
                              "False reassurance, attenuation scale (true κ outside 0.90–1.10; M0 rows excluded, reported value)",
                              "False reassurance, attenuation scale, frozen-code value (includes 3 M0 rows)", "False alarm (true ρ within 0.99–1.01; declared changed)"),
                  `Scenario × version rows` = c(cs$行数[1], cs$行数[2], nrow(fk0), cs$行数[3], cs$行数[4]),
                  Replicates = formatC(c(as.integer(cs$n_rep[1]), as.integer(cs$n_rep[2]), sum(fk0$n_rep), as.integer(cs$n_rep[3]), as.integer(cs$n_rep[4])), format = "d", big.mark = ","),
                  `Proportion (MCSE)` = c("not estimable (no rows)", cs$`比例 (MCSE)`[2], sprintf("%.3f (%.3f)", pk, mk), cs$`比例 (MCSE)`[3], cs$`比例 (MCSE)`[4]))
stopifnot(trimws(cs$行数[1]) == "0", sprintf("%.3f", pk) == "0.057", nrow(fk0) == 22)
blk("TableS6", "**Table S6. Module F: performance of the version 1.1 procedure in every scenario and version**", "",
    paste0("Scenarios 1–48: six populations (P1 = MOVER arterial-line population of Module A, n = 320; P2 = VitalDB arterial-line population, n = 738; P3 and P4 = full arterial-line populations, n = 8,279 and 3,247; P3s and P4s = random subsamples of 750 drawn afresh in each replicate) × eight mechanisms (M0 no effect; M1 cumulative minutes < 65 mmHg; M2 minutes beyond 15; M3 saturating; M4 area under 65 mmHg; M5 minutes in episodes < 3 minutes; M6 minutes in episodes ", GE, " 10 minutes; M7 minutes in the first 30 minutes of arterial monitoring), target OR 1.10 per 10 minutes, covariate effects γ as specified. Scenarios 49–60: M1 and M5 at a target OR of 1.25. Scenarios 61–64: M1 and M5 in P1 and P2 with γ = 0. 1,000 replicates per scenario; R1 (per-minute series) only in the VitalDB populations, against the native signal."), "",
    "**Table S6a. True values, coverage, relative efficiency and the regression-calibration prediction**", "", mdt(s6a), "",
    paste0("True κ = θ_version / θ_reference (attenuation of the log OR per 10 minutes) and true ρ = exp(θ_version − θ_reference), from 200 stacked outcome draws per scenario; MCSE of κ is the Monte Carlo error of the true value. κ and RE_lin are undefined under M0 (protocol §3.3, §3.5). Coverage: proportion of replicates whose 95% CI (sandwich variance) covered the true ρ. RE_lin: ratio of the expected Wald χ² statistics for the association, processed over reference. λc prediction error: absolute difference between exp((λc − 1)·θ_reference) and the true ρ. Achieved OR: the OR per 10 minutes of the full-resolution linear working model after calibration; * the cap on β (the OR of the mechanism's own component at most 3.0) bound, so the target was not reached."), "",
    "**Table S6b. Proportions of replicates in each decision category (MCSE)**", "", mdt(s6b), "",
    paste0("Version 1.1 rule: changed (CI excludes 1); negligible (CI includes 1 and lies within 0.95–1.05); otherwise inconclusive. Version 2.0 rule (§2.4): CI excludes 1 or not × CI within 0.95–1.05 or not."), "",
    "**Table S6c. Bootstrap validation of the sandwich CIs (protocol §3.4)**", "", mdt(s6c), "",
    "Scenarios 2 (P1, M1) and 6 (P1, M5); 100 replicates each, 500 paired bootstrap resamples per replicate.", "",
    "**Table S6d. Model failures by method and version (all scenarios combined)**", "", mdt(s6d), "",
    "Failure columns: version 1.1 failure rule; stability check only (refit from the estimates with a stricter tolerance changed an exposure coefficient by more than 1e-6); run errors after 3 retries within the replicate.", "",
    "**Table S6e. Cross-scenario summaries**", "", mdt(s6e), "",
    "Pooled over scenario × version rows meeting each condition. κ and RE_lin are undefined under M0 (protocol §3.3); the frozen aggregation code included 3 M0 rows in the attenuation-scale summary, and the value excluding them is reported (Supplementary Material S1). Complete results for the ≥15-minute model and the spline contrasts (all reference points and comparison points) are in the CSV files released with the code.")

# ============================================================
# Table S7：模块 E 全表
# ============================================================
xe <- md_lines("V2_moduleE_results.md")
e1 <- md_table(xe, "## E1"); e2 <- md_table(xe, "## E2"); e3 <- md_table(xe, "## E3"); e5 <- md_table(xe, "## E5"); e4 <- md_table(xe, "## E4"); kn <- md_table(xe, "## 节点敏感性")
stopifnot(nrow(e1) == 18, nrow(e2) == 18, nrow(e3) == 9, nrow(e5) == 9, nrow(e4) == 9, nrow(kn) == 18, all(e1$主要界限分类 %in% names(CLS_EN)), all(e2$分类 %in% names(CLS_EN)))
s7a <- e1[, .(Cohort = 队列, Version = 版本, `c (minutes)` = c, `Ratio of ORs, c vs 15 minutes (95% CI)` = cl(`OR 之比（95% CI）`), `CI excludes 1` = ifelse(排除1 == "是", "yes", "no"),
              `Primary margin (0.95–1.05)` = CLS_EN[主要界限分类], `Sensitivity margin (0.90–1.11)` = CLS_EN[敏感性界限分类])]
s7b <- e2[, .(Cohort = 队列, Version = 版本, `c (minutes)` = c, `Risk difference, version` = cl(版本风险差), `Risk difference, reference` = cl(参照风险差),
              `Version − reference` = cl(`版本 − 参照`), `Classification (±1 percentage point)` = CLS_EN[分类])]
s7c <- e3[, .(Cohort = 队列, Version = 版本, `Maximum absolute difference (95% CI)` = cl(`最大绝对差（95% CI）`))]
s7d <- e4[, .(Cohort = 队列, Version = 版本, `30 minutes` = cl(`30 分钟`), `60 minutes` = cl(`60 分钟`))]
s7e <- e5[, .(Cohort = 队列, Version = 版本, `Reference OR per 10 minutes (95% CI)` = cl(`参照 OR（95% CI）`),
              `κ (95% CI)` = ifelse(grepl("不可估计", κ), "not estimable (CI of the reference OR includes 1)", cl(κ)))]
stopifnot(all(grepl("可估计", kn$起点节点)), !any(grepl("不可", kn$起点节点)), all(kn$参照节点 == "可估计"))
s7f <- kn[, .(Cohort = 队列, Version = 版本, `c (minutes)` = c, `Ratio of ORs, c vs 15 minutes (95% CI)` = cl(`OR 之比（95% CI）`), `Bootstrap fit failures` = bootstrap中拟合失败)]
blk("TableS7", "**Table S7. Module E: all estimands**", "",
    "**Table S7a. E1: ratio of spline-based ORs, processed version / reference (c versus 15 minutes)**", "", mdt(s7a), "",
    "Averaged over phases; 95% CIs from 2,000 paired bootstrap resamples (seed 20261009); knots at the R0 locations (1.00, 15.00 and 73.90 minutes) in every version. Primary contrast: D3, 60 versus 15 minutes. The support rule (at least 20 patients in each cohort at the comparison point) was met for c = 30 and c = 60. Bootstrap failures: 1 of 2,000 in MOVER (stability check only) and 0 in VitalDB.", "",
    "**Table S7b. E2: standardised risk difference between c and 15 minutes (percentage points)**", "", mdt(s7b), "",
    "Classification of the version-minus-reference difference against a margin of ±1 percentage point, with the same four categories as E1.", "",
    "**Table S7c. E3: maximum absolute difference between version and reference log-OR curves, 0–60 minutes (descriptive)**", "", mdt(s7c), "",
    "Pointwise differences with 95% bands are shown in Supplementary Figure S6.", "",
    "**Table S7d. E4: version 1.1 ratios of ORs per 10 minutes re-expressed at 30 and 60 minutes**", "", mdt(s7d), "",
    "Deterministic transformation (the per-10-minute ratio raised to the 3rd and 6th power, point estimates and CI limits alike); not a new test.", "",
    "**Table S7e. E5: attenuation of the log OR per 10 minutes, κ = θ_version / θ_reference**", "", mdt(s7e), "",
    "κ is reported only where the 95% CI of the reference OR excluded 1; the reference OR's CI is from the same 2,000 paired bootstrap resamples as κ.", "",
    "**Table S7f. Knot sensitivity: knots at each version's own quantiles (R0 knot algorithm)**", "", mdt(s7f), "",
    "Three distinct knots could be placed for the reference and for every version and phase.")

# ============================================================
# Table S8：模块 I（事件数为精确数；MOVER 食管、肝胆两组由 R/U19_counts.R 按同一定义重算）
# ============================================================
xi <- md_lines("V2_moduleI_results.md")
cnt <- readLines(file.path(OUT_DIR, "U19_counts.txt"), encoding = "UTF-8")
ev_oes <- as.integer(sub("^oesophageal_events ", "", grep("^oesophageal_events ", cnt, value = TRUE)))
ev_hep <- as.integer(sub("^hepatobiliary_events ", "", grep("^hepatobiliary_events ", cnt, value = TRUE)))
stopifnot(length(ev_oes) == 1, length(ev_hep) == 1)
itest <- md_table(xi)
s8a <- rbindlist(lapply(c("MOVER R0 队列", "VitalDB 主要人群", "A-MOVER", "A-VitalDB"), function(p) {
  t <- md_table(xi, paste0("## ", p)); ev <- t$事件
  ev[t$组 == "食管" & p == "MOVER R0 队列"] <- ev_oes; ev[t$组 == "肝胆" & p == "MOVER R0 队列"] <- ev_hep
  stopifnot(!any(ev %in% c("隐藏", "<11")))
  data.table(Population = POP_EN[[p]], Group = GRP_EN[t$组], n = t$n, Events = ev,
             `OR per 10 minutes (95% CI)` = ifelse(grepl("not reported", t$`OR（每 10 分钟）`), "not reported separately (no interaction term)", cl(t$`OR（每 10 分钟）`))) }))
stopifnot(sum(as.integer(s8a[Population == "Main MOVER cohort"]$Events)) == 183)
s8b <- itest[, .(Population = POP_EN[人群], Role = ifelse(角色 == "主要", "primary", "secondary"), n = formatC(as.integer(例数), format = "d", big.mark = ","),
                 `Interaction df` = 交互项df,
                 `LR χ²` = sub("^χ² = ([0-9.]+)，.*$", "\\1", 交互LR检验), P = sub("^.*P = ([0-9.]+)$", "\\1", 交互LR检验))]
het <- md_table(xi, "## 异质性判定")
s8c <- het[, .(Cohort = POP_EN[队列], `Other cohort` = POP_EN[另一队列], `(i) Interaction P < 0.05` = ifelse(`(i) 交互 P < 0.05` == "是", "yes", "no"),
               `Groups eligible for (ii)` = "colorectal, gastric, pancreatic",
               `(ii) Largest and smallest groups in the same order in the other cohort` = ifelse(`(ii) 最大与最小两组在另一队列中顺序相同` == "是", "yes", "no"), Verdict = 判定)]
stopifnot(all(het$`参与 (ii) 的合格组` == "结直肠、胃、胰腺"))
blk("TableS8", "**Table S8. Module I: association within tumour types**", "",
    "**Table S8a. Group-specific ORs per 10 minutes**", "", mdt(s8a), "",
    paste0("Exposure (linear, per 10 minutes) × tumour-type interaction added to each cohort's full model (Module A model in the arterial-line populations, which included only groups of at least 50 patients). Group-specific estimates were reported only for groups with at least 11 events and 11 non-events. Hepatobiliary resections in MOVER kept a main effect without an interaction term. Oesophageal resections were present only in MOVER and are descriptive. All counts are exact; the oesophageal (", ev_oes, ") and hepatobiliary (", ev_hep, ") event counts, suppressed in internal reports, were recounted with the same cohort and outcome definitions (Supplementary Material S1)."), "",
    "**Table S8b. Likelihood-ratio tests of the interaction**", "", mdt(s8b), "",
    "**Table S8c. Pre-specified heterogeneity rule (protocol v2.0 §2c.3)**", "", mdt(s8c), "",
    "Heterogeneity was to be claimed only if both (i) and (ii) held in a cohort; otherwise the result is \"no consistent heterogeneity\".")

# ============================================================
# Table S9：§2.6 敏感性模型
# ============================================================
xs <- md_lines("V2_sensitivity_results.md"); sm <- md_table(xs)
M_EN <- c(主模型 = "Full model", `(a) 去掉 log 手术时长` = "(a) Without log case duration", `(b) 去掉 ASA` = "(b) Without ASA class")
stopifnot(all(sm$模型 %in% names(M_EN)), all(sm$拟合 == "成功"))
p3 <- function(p) ifelse(p == "0.000", "<0.001", p)
s9 <- sm[, .(Cohort = POP_EN[人群], Model = M_EN[模型], n = formatC(as.integer(n), format = "d", big.mark = ","), Events = 事件, `OR per 10 minutes (95% CI)` = cl(`OR（每 10 分钟）`),
             `P (linear)` = p3(线性P), `Spline overall χ² (2 df)` = `样条整体检验 χ²（2 df）`, `P (spline)` = p3(样条P))]
blk("TableS9", "**Table S9. Sensitivity models without case duration or without ASA class (protocol v2.0 §2.6)**", "", mdt(s9), "",
    "Linear exposure per 10 minutes, or restricted cubic spline with knots at 1.00, 15.00 and 73.90 minutes (overall Wald test, 2 df). Full model: the cohort's primary covariates. No fit failed, including the stability check. P values are given to three decimals as in the source report.")

# ============================================================
# Table S10：全库测量误差（T8a）与第一批对比
# ============================================================
xb <- md_lines("U9b_summary.md"); tb <- md_table(xb, "**测量误差**")
spl <- function(s, k) trimws(sapply(strsplit(s, "→", fixed = TRUE), `[`, k))
s10 <- tb[, .(Cohort = 队列, Version = 版本,
              `Signed error, first batch` = pm(spl(`有符号误差：第一批 → 全库`, 1)), `Signed error, full database` = pm(spl(`有符号误差：第一批 → 全库`, 2)),
              `Mean absolute error, first batch` = spl(`平均绝对误差：第一批 → 全库`, 1), `Mean absolute error, full database` = spl(`平均绝对误差：第一批 → 全库`, 2),
              `Misclassified at 15 minutes, first batch` = spl(`≥15 分钟错分：第一批 → 全库`, 1), `Misclassified at 15 minutes, full database` = spl(`≥15 分钟错分：第一批 → 全库`, 2))]
stopifnot(nrow(s10) == 8)
blk("TableS10", "**Table S10. Measurement error in cumulative minutes with MAP below 65 mmHg: Module A populations (first batch) and full arterial-line populations**", "", mdt(s10), "",
    "Errors in minutes, version minus reference, on time observed under both series, averaged over phases. First batch: the Module A populations (MOVER n = 320; VitalDB n = 745). Full database: first adult arterial-line surgery per patient (MOVER 8,292 of 8,303 patients with exposure computable under all versions and phases; VitalDB 3,325). Exposure data only; post hoc and descriptive. Misclassified at 15 minutes: proportion of patients on the other side of a 15-minute cut-off than under the reference.")

# ============================================================
# Table S11：共线性诊断（GVIF）
# ============================================================
xg <- md_lines("U12_covariate_diagnostics.md")
T_EN <- c(年龄 = "Age", 女性 = "Female sex", `ASA（3 类）` = "ASA class (3 categories)", 手术类型 = "Procedure group", `腔镜 / 机器人` = "Laparoscopic or robotic",
          `log 手术时长` = "Log case duration", 高血压 = "Hypertension", 糖尿病 = "Diabetes", 慢性肾病 = "Chronic kidney disease", 贫血 = "Anaemia",
          `暴露（MAP<65 分钟）` = "Exposure (minutes with MAP < 65 mmHg)")
gv <- function(after, popA, popB, nameA, nameB) { t <- md_table(xg, after); stopifnot(all(t$项 %in% names(T_EN)))
  d <- data.table(Term = T_EN[t$项], t[[paste0(popA, " df")]], t[[paste0(popA, " GVIF")]], t[[paste0(popA, " GVIF^(1/(2df))")]],
                  t[[paste0(popB, " df")]], t[[paste0(popB, " GVIF")]], t[[paste0(popB, " GVIF^(1/(2df))")]])
  setnames(d, c("Term", paste(nameA, c("df", "GVIF", "GVIF^(1/(2·df))"), sep = ": "), paste(nameB, c("df", "GVIF", "GVIF^(1/(2·df))"), sep = ": "))); d }
s11a <- gv("### R0 全模型", "MOVER R0 队列", "VitalDB 主要人群", "Main MOVER cohort", "VitalDB primary cohort")
s11b <- gv("### 共同最小模型", "MOVER R0 队列", "VitalDB 主要人群", "Main MOVER cohort", "VitalDB primary cohort")
s11c <- gv("### 模块 A 模型", "A-MOVER", "A-VitalDB", "MOVER arterial-line", "VitalDB arterial-line")
blk("TableS11", "**Table S11. Collinearity diagnostics: generalised variance inflation factors (exposure and covariate data only)**", "",
    "**Table S11a. Full model (main MOVER cohort, n = 730; VitalDB primary cohort, n = 1,326)**", "", mdt(s11a), "",
    "**Table S11b. Common minimal model**", "", mdt(s11b), "",
    "**Table S11c. Module A model (MOVER arterial-line, n = 320; VitalDB arterial-line, n = 738)**", "", mdt(s11c), "",
    "GVIF following Fox and Monette; GVIF^(1/(2·df)) is comparable with the square root of the VIF for single-degree-of-freedom terms. The exposure was a restricted cubic spline (knots 1.00, 15.00 and 73.90 minutes) in the full model and linear in the other models. Pre-specified threshold: GVIF^(1/(2·df)) > 2.24 (about √5); no covariate exceeded it (largest 1.392, log case duration, full model, VitalDB primary cohort). Computed before registration of version 2.0, without outcome data.")

# ============================================================
# S13 各表：U8_results.md（v1.1 补充分析）
# ============================================================
x8 <- md_lines("U8_results.md")
a_ref <- md_table(x8, "### 参照本身的 OR"); expect(a_ref$参照, c("R1", "R-hi"))
a_sec <- md_table(x8, "### 次要估计量")
V_EN <- function(v) { v <- sub("，主要$", " (primary)", v); v <- sub("（([0-9])）", " (phase \\1)", v); v <- sub("（([0-9]–[0-9])）", " (phases \\1)", v); v }
RULE_EN <- c(`可忽略` = "negligible", `有变化（CI 不含 1）` = "changed (CI excludes 1)")
stopifnot(all(a_sec$方案规则判定 %in% names(RULE_EN)))
t131 <- a_sec[, .(Cohort = 队列, `Version (phases)` = V_EN(`版本（起点）`), `Ratio of ORs per 10 minutes (95% CI)` = cl(`OR 之比（95% CI）`), Rule = RULE_EN[方案规则判定],
                  `Bootstrap failures` = `bootstrap 失败`, `Average risk difference per 10 minutes, version − reference (95% CI)` = cl(`每 10 分钟平均风险差：版本 − 参照（95% CI）`))]
a_ph <- md_table(x8, "### 各版本、各起点")
t132 <- a_ph[, .(Cohort = 队列, Version = 版本, `Phase 0` = `起点 0`, `Phase 1` = `起点 1`, `Phase 2` = `起点 2`, `Phase 3` = `起点 3`, `Phase 4` = `起点 4`)]
b_n <- md_table(x8, "### 人数（构建 / 完整病例）")
PB_EN <- c(`主要（结直肠 + 胃 + 胰腺）` = "Primary (colorectal, gastric, pancreatic)", `次要（五组）` = "Secondary (five groups)",
           `敏感性：多次手术者随机保留一例` = "Sensitivity: one random surgery kept for patients with several", `敏感性：dx 加入「不确定」` = "Sensitivity: diagnoses classed 'uncertain' added",
           `敏感性：dx 加入「敏感性」` = "Sensitivity: diagnoses classed 'sensitivity' added", `敏感性：dx 加入「不确定」与「敏感性」` = "Sensitivity: both of the above added",
           `敏感性：opname 加入「敏感性」` = "Sensitivity: procedure names classed 'sensitivity' added", `敏感性：排除急诊（emop = 1）` = "Sensitivity: emergency surgery excluded (emop = 1)")
stopifnot(all(b_n$人群 %in% names(PB_EN)))
t133 <- b_n[, .(Population = PB_EN[人群], Built = 构建, `Complete covariates` = 完整病例)]
b_cmp <- md_table(x8, "### 主要比较")
expect(b_cmp$比较, c("主要：共同最小模型", "次要：各自全模型（分类仅供参考）", "决定 4a：共同最小模型去掉 ASA"))
t134 <- b_cmp[, .(Comparison = c("Primary: common minimal model", "Secondary: each cohort's full model (classification for reference only)", "Common minimal model without ASA class"),
                  `MOVER OR (95% CI)` = cl(`MOVER OR（95% CI）`), `VitalDB OR (95% CI)` = cl(`VitalDB OR（95% CI）`), `VitalDB / MOVER (95% CI)` = cl(`VitalDB / MOVER（95% CI）`),
                  Classification = "inconclusive")]
stopifnot(all(grepl("^\\(ii\\)", b_cmp$`方案 §4.5 分类`)))
b_main <- md_table(x8, "### VitalDB 主要分析"); expect(b_main$人群, c("主要", "次要（五组）"))
t135 <- b_main[, .(Population = c("Primary", "Secondary (five groups)"), n, `Spline overall P` = `样条整体 P`, `Non-linearity P` = `非线性 P`,
                   `OR per 10 minutes` = cl(`每 10 分钟 OR`), `10 vs 0 minutes` = cl(`10 vs 0`), `30 vs 0 minutes` = cl(`30 vs 0`), `60 vs 0 minutes` = cl(`60 vs 0`))]
b_sens <- md_table(x8, "### 敏感性人群（全模型）")
PS_EN <- c(多次手术者随机保留一例 = "One random surgery kept for patients with several", `dx 加入「不确定」` = "Diagnoses classed 'uncertain' added",
           `dx 加入「敏感性」` = "Diagnoses classed 'sensitivity' added", `dx 加入「不确定」与「敏感性」` = "Both of the above added",
           `opname 加入「敏感性」` = "Procedure names classed 'sensitivity' added", 排除急诊 = "Emergency surgery excluded")
stopifnot(all(b_sens$人群 %in% names(PS_EN)))
t136 <- b_sens[, .(Population = PS_EN[人群], n, `Spline overall P` = `样条整体 P`, `Non-linearity P` = `非线性 P`, `OR per 10 minutes (95% CI)` = cl(`每 10 分钟 OR`))]
b_adj <- md_table(x8, "### VitalDB 独有的调整")
expect(b_adj$调整, c("(a) 术前血红蛋白、肌酐（连续）", "(b) 术中失血 log(1 + mL)（有记录者）", "(c) 输血、麻黄碱、去氧肾上腺素、肾上腺素"))
t137 <- b_adj[, .(Adjustment = c("(a) Preoperative haemoglobin and creatinine (continuous)", "(b) Intraoperative blood loss, log(1 + mL) (surgeries with a record)",
                                 "(c) Transfusion, ephedrine, phenylephrine and epinephrine (possible mediators)"),
                  n, `Spline overall P` = `样条整体 P`, `Non-linearity P` = `非线性 P`, `OR per 10 minutes (95% CI)` = cl(`每 10 分钟 OR`))]
b_noasa <- md_table(x8, "### 不含 ASA 的模型")
t138 <- b_noasa[, .(Model = c("VitalDB primary cohort, full model without ASA class", "MOVER primary analysis (operating-room window), without ASA class",
                              "(Reference) MOVER primary model with ASA class, as reported"),
                    n, `Spline overall P` = `样条整体 P`, `Non-linearity P` = `非线性 P`, `OR per 10 minutes (95% CI)` = cl(`每 10 分钟 OR`))]
stopifnot(nrow(b_noasa) == 3)
sc_v <- md_table(x8, "### VitalDB 规格曲线"); sc_m <- md_table(x8, "- 汇总：")
t139 <- rbind(sc_v[, .(Set = c("VitalDB, all specifications", "VitalDB, excluding weighted specifications with SMD ≥ 0.1 after weighting"),
                       Specifications = 规格数, `Median OR` = `中位 OR`, `P (median)` = P, `Significant in the direction of the median` = 同向显著个数, `P (number)` = P.1,
                       `Stouffer Z` = `Stouffer Z`, `P (Z)` = P.2)],
              sc_m[, .(Set = c("MOVER, 384-specification subset, per SD (comparison with VitalDB)", "MOVER, 384-specification subset, per IQR (reference)",
                               "(Reference) MOVER, all 576 specifications, per SD, as reported"),
                       Specifications = 规格数, `Median OR` = `中位 OR`, `P (median)` = P, `Significant in the direction of the median` = 同向显著个数, `P (number)` = P.1,
                       `Stouffer Z` = `Stouffer Z`, `P (Z)` = P.2)])
c1 <- md_table(x8, "### C1."); c2 <- md_table(x8, "### C2.")
t1310 <- data.table(Cohort = c("MOVER (primary model)", "VitalDB (Module B primary model)"), n = c1$n, Events = c1$事件数, `Spline overall P` = c1$`样条整体 P`,
                    `OR per 10 minutes (95% CI)` = cl(c1$`每 10 分钟 OR`))
t1311 <- c2[, .(Cohort = 队列, Reference = 参照, Included = 纳入, `Excluded (truncated episode)` = 因截断而排除, Events = 事件数, `OR per 5 minutes of the longest episode (95% CI)` = cl(`最长段每 5 分钟 OR`))]
d1 <- md_table(x8, "## 模块 D")
t1312 <- data.table(Cohort = c("MOVER (primary model, n = 730)", "VitalDB (Module B primary model, n = 1,326)"),
                    `E-value, linear OR per 10 minutes (confidence limit)` = cl(d1[[2]]), `E-value, 60 vs 0 minutes (confidence limit)` = cl(d1[[3]]))
d2 <- md_table(x8, "**测得协变量的强度**")
D_EN <- c(年龄高于中位 = "Age above median", 女性 = "Female sex", `ASA 3–5` = "ASA class 3–5", 非结直肠 = "Non-colorectal procedure", 腔镜或机器人 = "Laparoscopic or robotic",
          时长高于中位 = "Case duration above median", 高血压 = "Hypertension", 糖尿病 = "Diabetes",
          `慢性肾病（MOVER 诊断）/ eGFR <60（VitalDB）` = "Chronic kidney disease (MOVER, diagnosis) / eGFR < 60 (VitalDB)", `贫血（MOVER 诊断）/ 贫血化验（VitalDB）` = "Anaemia (MOVER, diagnosis; VitalDB, laboratory)")
stopifnot(all(d2$协变量 %in% names(D_EN)))
t1313 <- d2[, .(Covariate = D_EN[协变量], MOVER, VitalDB)]
blk("S13tables",
    "**Module A: secondary estimands**", "", mdt(t131), "",
    paste0("Reference ORs per 10 minutes (point estimates): MOVER ", a_ref[1][["每 10 分钟 OR"]], " (", a_ref[1][["≥15 vs <15 分钟 OR"]], " for ≥ 15 versus < 15 minutes); VitalDB ", a_ref[2][["每 10 分钟 OR"]], " (", a_ref[2][["≥15 vs <15 分钟 OR"]], "). Reference: per-minute series (MOVER) or native signal (VitalDB). Ratios to four decimals for MOVER D1 and D2 because the upper CI limit is 1.000 at three decimals. Risk differences are proportions (0.0010 = 0.1 percentage point), by g-computation within the same paired bootstrap."), "",
    "**Module A: OR for ≥ 15 versus < 15 minutes by version and phase (point estimates)**", "", mdt(t132), "",
    "Reference: MOVER 1.25; VitalDB 1.09. Pre-specified as point estimates only, not averaged and without CIs.", "",
    "**Module B: numbers of surgeries (built / complete covariates)**", "", mdt(t133), "",
    "**Module B: primary comparison (linear OR per 10 minutes)**", "", mdt(t134), "",
    "MOVER used the anaesthesia window (n = 730); VitalDB the primary cohort (n = 1,326). The CI of the ratio assumes independent cohorts. Pre-specified classification (ii): same direction, VitalDB CI including 1 with an upper limit at or above the MOVER estimate.", "",
    "**Module B: VitalDB primary analysis (full model; spline knots 1.00, 15.00 and 73.90 minutes)**", "", mdt(t135), "",
    "**Module B: sensitivity populations (full model)**", "", mdt(t136), "",
    "**Module B: adjustments available only in VitalDB**", "", mdt(t137), "",
    "**Module B: models without ASA class**", "", mdt(t138), "",
    "**Module B: specification curves restricted to the 384 specifications reproducible in VitalDB (continuous exposures per SD; 2,000 null replicates)**", "", mdt(t139), "",
    paste0("The verification of the MOVER subset's null distribution against the archived 2,000 replicates was not performed by the frozen code because of a scoping error; a separate check in a new process, without changing the frozen code or rerunning the analysis, found the replicates identical (Supplementary Material S1)."), "",
    "**Module C: day-14 outcome (stay longer than 14 days or in-hospital death)**", "", mdt(t1310), "",
    "**Module C: longest continuous episode with MAP below 65 mmHg (per 5 minutes; adjusted for cumulative minutes and the Module A covariates; reference series)**", "", mdt(t1311), "",
    "**Module D: E-values (common outcome)**", "", mdt(t1312), "",
    "**Module D: strength of measured covariates (risk-ratio scale; association with exposure / with outcome / bias factor B)**", "", mdt(t1313))

# ---------- 写出表块 ----------
tab_file <- file.path("manuscript", "U19_supp_tables.md")
out <- c("# U19 生成的补充表（R/U19_figures.R；只读汇总结果）", "")
for (nm in names(BLK)) out <- c(out, paste0("[[U19:", nm, "]]"), BLK[[nm]], paste0("[[/U19:", nm, "]]"), "")
writeLines(out, tab_file, useBytes = TRUE)

# ============================================================
# 图
# ============================================================
dir.create(FIGD, showWarnings = FALSE)
draw <- function(stem, w_mm, h_mm, fun) {
  for (ext in c("pdf", "png")) {
    f <- file.path(FIGD, paste0(stem, ".", ext))
    if (ext == "pdf") cairo_pdf(f, width = w_mm / 25.4, height = h_mm / 25.4, pointsize = 8)
    else png(f, width = w_mm / 25.4, height = h_mm / 25.4, units = "in", res = 300, pointsize = 8, type = "cairo")
    par(family = "sans", ps = 8, cex = 1, cex.axis = 1, cex.lab = 1, cex.main = 1, col.axis = INK2, col.lab = INK, fg = INK2,
        mgp = c(2, 0.5, 0), tcl = -0.3, las = 1)
    fun(); dev.off()
  }
}
mix <- function(a, b, t) { A <- col2rgb(a) / 255; B <- col2rgb(b) / 255; t <- pmin(pmax(t, 0), 1)
  rgb(A[1] + (B[1] - A[1]) * t, A[2] + (B[2] - A[2]) * t, A[3] + (B[3] - A[3]) * t) }
divcol <- function(v, lo, hi) ifelse(v < 1, mix("white", OI[["verm"]], (1 - v) / (1 - lo)), mix("white", OI[["blue"]], (v - 1) / (hi - 1)))

# ---------- Figure 5：模块 F 热图 ----------
POPS <- c("P1", "P2", "P3", "P3s", "P4", "P4s"); MECH <- paste0("M", 1:7)
MECH_LAB <- c(M1 = "M1 cumulative minutes", M2 = "M2 minutes beyond 15", M3 = "M3 saturating", M4 = "M4 area under 65 mmHg",
              M5 = "M5 episodes < 3 min", M6 = paste0("M6 episodes ", GE, " 10 min"), M7 = "M7 first 30 min of monitoring")
POP_N <- c(P1 = "MOVER\nn = 320", P2 = "VitalDB\nn = 738", P3 = "MOVER\nn = 8,279", P3s = "MOVER\nn = 750", P4 = "VitalDB\nn = 3,247", P4s = "VitalDB\nn = 750")
H <- FF[OR == 1.1 & gamma0 == "" & version == "D3" & 机制 %in% MECH]
stopifnot(nrow(H) == 42, uniqueN(H[, .(人群, 机制)]) == 42)
cell <- function(p, m, col) H[人群 == p & 机制 == m][[col]]
heat <- function(col, lo, hi, sub = NULL, title, legend_lab) {
  par(mar = c(6.4, 13, 3.4, 0.6))
  plot(NA, xlim = c(0.5, 6.5), ylim = c(7.5, 0.5), axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
  xleft <- grconvertX(0.01, "nfc", "user")
  for (i in seq_along(MECH)) for (j in seq_along(POPS)) {
    v <- cell(POPS[j], MECH[i], col); capd <- cell(POPS[j], MECH[i], "capped")
    rect(j - 0.5, i - 0.5, j + 0.5, i + 0.5, col = divcol(v, lo, hi), border = "white", lwd = 1.5)
    text(j, if (is.null(sub)) i else i - 0.16, paste0(sprintf("%.3f", v), if (capd) "*" else ""), font = 2, col = INK, cex = 1)
    if (!is.null(sub)) text(j, i + 0.2, sprintf("%.2f", cell(POPS[j], MECH[i], sub)), col = INK2, cex = 1)
  }
  axis(2, at = seq_along(MECH), labels = MECH_LAB[MECH], lwd = 0, line = -0.1, cex.axis = 1)
  axis(3, at = seq_along(POPS), labels = POPS, lwd = 0, line = -0.4, font = 2)
  mtext(POP_N[POPS], side = 1, at = seq_along(POPS), line = 1.2, cex = 1, col = INK2)
  mtext(title, side = 3, line = 1.9, adj = 0, at = xleft, font = 2, cex = 1)
  # 色标（画在人群标注之下）
  ln <- (par("mai")[1] / par("mar")[1]) * 7 / par("pin")[2]       # 1 行文字高度折合的 y 单位（y 轴反向：向下为增大）
  xs <- seq(lo, hi, length.out = 120); x0 <- 1.5; x1 <- 5.5; yb <- 7.5 + 3.2 * ln; bh <- 0.7 * ln
  par(xpd = NA)
  xx <- x0 + (xs - lo) / (hi - lo) * (x1 - x0)
  rect(head(xx, -1), yb, tail(xx, -1), yb + bh, col = divcol(head(xs, -1) + diff(xs) / 2, lo, hi), border = NA)
  rect(x0, yb, x1, yb + bh, border = INK2)
  tk <- unique(round(c(lo, seq(ceiling(lo * 20 - 1e-9) / 20, hi + 1e-9, by = 0.05)), 2))
  segments(x0 + (tk - lo) / (hi - lo) * (x1 - x0), yb + bh, x0 + (tk - lo) / (hi - lo) * (x1 - x0), yb + bh + 0.3 * ln, col = INK2)
  text(x0 + (tk - lo) / (hi - lo) * (x1 - x0), yb + bh + 0.95 * ln, sprintf("%.2f", tk), cex = 1, col = INK2)
  text(x0 - 0.08, yb + bh / 2, legend_lab, adj = 1, cex = 1)
  par(xpd = FALSE)
}
draw("Figure5_moduleF_heatmap", W2, 200, function() {
  layout(matrix(1:2, 2)); par(cex = 1)
  heat("kappa", 0.75, 1.10, sub = "p_negligible", title = "A  True attenuation of the log OR per 10 minutes (κ), five-minute medians (D3)", legend_lab = "κ")
  heat("RE_lin", 0.70, 1.10, sub = NULL, title = "B  Relative efficiency (RE_lin), five-minute medians (D3)", legend_lab = "RE_lin")
})

# ---------- Figure S6：直接复制模块 E 的 E3 图 ----------
stopifnot(file.copy(file.path(OUT_DIR, "V2_moduleE_results_E3.png"), file.path(FIGD, "FigureS6_moduleE_E3.png"), overwrite = TRUE))

# ---------- Figure S7：模块 I 森林图 ----------
fp <- s8a[Population %in% c("Main MOVER cohort", "VitalDB primary cohort") & !grepl("not reported", `OR per 10 minutes (95% CI)`)]
num3 <- function(s) { z <- regmatches(s, gregexpr("[0-9]+\\.[0-9]+", s))[[1]]; as.numeric(z[1:3]) }
fp[, c("or", "lo", "hi") := transpose(lapply(`OR per 10 minutes (95% CI)`, num3))]
pint <- s8b[Role == "primary"]
draw("FigureS7_moduleI_forest", W2, 70, function() {
  par(mfrow = c(1, 2)); par(cex = 1)
  for (p in c("Main MOVER cohort", "VitalDB primary cohort")) {
    d <- fp[Population == p]; k <- nrow(d); xl <- c(0.7, 1.6)
    par(mar = c(6.2, 12.5, 2.2, 0.8))
    plot(NA, xlim = log(xl), ylim = c(k + 0.6, 0.4), axes = FALSE, xlab = "", ylab = "", yaxs = "i")
    xleft <- grconvertX(0.02, "nfc", "user")
    abline(v = 0, col = OI[["grey"]], lty = 2)
    segments(log(d$lo), seq_len(k), log(d$hi), seq_len(k), col = INK, lwd = 1.2)
    points(log(d$or), seq_len(k), pch = 15, cex = 1.1, col = OI[["blue"]])
    tk <- c(0.75, 1, 1.25, 1.5); axis(1, at = log(tk), labels = sprintf("%.2f", tk))
    mtext("OR per 10 minutes (95% CI)", side = 1, line = 2, cex = 1)
    axis(2, at = seq_len(k), labels = sprintf("%s (%s; %s events)", d$Group, d$n, d$Events), lwd = 0, line = -0.6)
    mtext(if (grepl("MOVER", p)) "Main MOVER cohort (n = 730)" else "VitalDB primary cohort (n = 1,326)", side = 3, line = 0.6, adj = 0, at = xleft, font = 2, cex = 1)
    q <- pint[Population == p]
    mtext(sprintf("Interaction: LR χ² = %s, %s df, P = %s", q$`LR χ²`, q$`Interaction df`, q$P), side = 1, line = 3.4, adj = 0, at = xleft, cex = 1)
    if (grepl("MOVER", p)) mtext(sprintf("Hepatobiliary (14; %d events): no interaction term", ev_hep), side = 1, line = 4.6, adj = 0, at = xleft, cex = 1, col = INK2)
  }
})

# ---------- Figure S8：v1.1 三类判定比例（M1、M5；主要情形）----------
S8 <- FF[OR == 1.1 & gamma0 == "" & 机制 %in% c("M1", "M5") & version %in% c("D1", "D2", "D3", "D4")]
stopifnot(nrow(S8) == 48)
draw("FigureS8_moduleF_categories", W2, 120, function() {
  layout(matrix(1:3, 3), heights = c(1, 1, 0.28)); par(cex = 1)
  for (m in c("M1", "M5")) {
    par(mar = c(3.2, 4.2, 2, 0.6))
    d <- S8[机制 == m][order(match(人群, POPS), version)]
    Mx <- rbind(changed = d$p_changed, negligible = d$p_negligible, inconclusive = d$p_uncertain)
    sp <- rep(c(1.2, 0.15, 0.15, 0.15), length(POPS))
    bp <- barplot(Mx, col = c(OI[["verm"]], OI[["blue"]], OI[["grey"]]), border = NA, space = sp, axes = FALSE, ylim = c(0, 1), names.arg = rep("", nrow(d)), mgp = c(2, 0.2, 0))
    mtext(d$version, side = 1, at = bp, line = 0.2, cex = 1, col = INK2)
    axis(2, at = seq(0, 1, 0.25), labels = sprintf("%.2f", seq(0, 1, 0.25)))
    mtext("Proportion of replicates", side = 2, line = 2.7, las = 0, cex = 1)
    g <- tapply(bp, rep(POPS, each = 4), mean)[POPS]
    mtext(POPS, side = 1, at = g, line = 1.4, font = 2, cex = 1)
    mtext(if (m == "M1") "M1: harm from cumulative minutes below 65 mmHg" else "M5: harm from minutes in episodes shorter than 3 minutes",
          side = 3, line = 0.5, adj = 0, font = 2, cex = 1)
  }
  par(mar = c(0, 0, 0, 0)); plot.new()
  legend("center", c("changed (CI excludes 1)", "negligible (CI includes 1, within 0.95–1.05)", "inconclusive"), fill = c(OI[["verm"]], OI[["blue"]], OI[["grey"]]),
         border = NA, bty = "n", horiz = TRUE, cex = 1, text.width = strwidth(c("changed (CI excludes 1)", "negligible (CI includes 1, within 0.95–1.05)", "inconclusive")) + strwidth("MM"))
})

# ---------- 插入 supplement.md（只替换占位行） ----------
if ("insert" %in% args) {
  sp <- readLines(file.path("manuscript", "supplement.md"), encoding = "UTF-8", warn = FALSE)
  for (nm in names(BLK)) { i <- which(sp == paste0("[[U19:", nm, "]]")); if (length(i) != 1) stop("占位行不唯一或不存在：", nm)
    sp <- c(sp[seq_len(i - 1)], BLK[[nm]], if (i < length(sp)) sp[(i + 1):length(sp)]) }
  stopifnot(!any(grepl("^\\[\\[/?U19:", sp)))
  con <- file(file.path("manuscript", "supplement.md"), open = "wb"); writeLines(enc2utf8(sp), con, useBytes = TRUE); close(con)
  message("已插入：", paste(names(BLK), collapse = "、"))
}
message("完成：", paste(list.files(FIGD, "^(Figure5|FigureS[678])"), collapse = "、"), "；", tab_file)
