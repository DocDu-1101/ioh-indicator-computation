# ============================================================
# U29 结果报告（2026-10-23）：把冻结代码真实运行的汇总结果（derived_local/U29_real/run1 的 CSV）排成表 → output_safe/U29_results.md
#   只读汇总文件，不读每台一行的 *_cases.csv；先断言两次运行一致（output_safe/U29/compare.txt）
#   output_safe 的规则：人数与事件数取值 1–10 显示为 <11（0 照写）；「O1 风险」字符串（事件 / 人数）同样处理
#   Holm 阈值由 C1_estimates.csv 的状态与 P 按方案 §4 的程序在报告时算出（不改任何结果）；不做方案外的分析
# ============================================================
source("config.R")
A <- file.path(LOCAL_DIR, "U29_real", "run1")
cmpf <- file.path(OUT_DIR, "U29", "compare.txt"); stopifnot(file.exists(cmpf), any(readLines(cmpf, encoding = "UTF-8") == "结论：两次运行一致"))
rd <- function(f) fread(file.path(A, f), encoding = "UTF-8")
CNT <- c("n", "events", "事件", "ref_flag", "comp_flag", "flag_to_not", "not_to_flag", "near_n", "near_flag_to_not", "near_not_to_flag", "一定标记", "一定不标记", "无法确定",
         "规格失败_gt15", "规格失败_ge15", "O2 事件", "O3 事件", "O4 事件", "病例", "规格时间窗无定义", "动脉线", "有不在整分钟上记录的病例",
         "O1_unc_dead", "O1_unc_excl", "O2_dead", "O2_dispo_missing", "O3_missing", "O4_missing")
mk <- function(v) ifelse(is.na(v), "—", ifelse(v >= 1 & v <= 10, "<11", format(v, big.mark = ",", trim = TRUE)))
mks <- function(s) vapply(s, function(x) { if (is.na(x)) return("—"); p <- regmatches(x, regexec("^([0-9]+) / ([0-9]+)$", x))[[1]]
  if (length(p) != 3) return(x); paste(mk(as.numeric(p[2])), "/", mk(as.numeric(p[3]))) }, "", USE.NAMES = FALSE)
f3 <- function(x) ifelse(is.na(x), "—", sprintf("%.3f", x)); f2 <- function(x) ifelse(is.na(x), "—", sprintf("%.2f", x))
fp <- function(x) ifelse(is.na(x), "—", ifelse(x < 0.001, sprintf("%.2e", x), sprintf("%.3f", x)))
ci <- function(e, lo, hi, f = f2) ifelse(is.na(e), "—", sprintf("%s (%s–%s)", f(e), f(lo), f(hi)))
yn <- function(x) ifelse(is.na(x), "—", ifelse(x, "是", "否"))
md <- function(d) { d <- as.data.table(d)
  for (v in names(d)) { x <- d[[v]]
    d[[v]] <- if (v %in% CNT && is.numeric(x)) mk(x) else if (v == "O1 风险") mks(x) else if (is.logical(x)) yn(x) else if (v %in% c("p", "p_overall")) fp(x)
      else if (is.integer(x)) ifelse(is.na(x), "—", format(x, big.mark = ",", trim = TRUE)) else if (is.numeric(x)) ifelse(is.na(x), "—", ifelse(abs(x - round(x)) < 1e-12 & abs(x) >= 1, format(round(x), big.mark = ",", trim = TRUE), f3(x))) else ifelse(is.na(x) | x == "", "—", x) }
  c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep(" --- |", ncol(d))), apply(as.matrix(d), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
L <- c("# U29：OSF v3.0 登记之后的真实运行结果（人群 C、R0、VitalDB）", "",
  sprintf("生成时间：%s。登记 https://osf.io/u49w2（2026-10-23 16:28 台北时间）。分析代码为 tag v3-prereal-freeze-r2（597159d）的冻结版本，真实模式，两次独立运行（%s），本报告取自 run1。", format(Sys.time(), "%Y-%m-%d %H:%M"), readLines(cmpf, encoding = "UTF-8")[3]),
  "计数 1–10 显示为 <11（output_safe 的规则；0 照写）。OR 为每 10 分钟（CH2 为线性分钟项），两位小数；P 值三位小数（< 0.001 时用科学计数）。", "")
# ---------- 1. 事件清点 ----------
est <- rd("C1_estimates.csv"); sets <- rd("C1_sets.csv"); oc <- rd("C1_outcome_counts.csv")
L <- c(L, "## 1. 事件清点（方案 §4；tag c1-eventcount-r1）", "", md(est[hyp %in% c("CH1", "CH3a", "CH3b", "O4"), .(结局 = c(CH1 = "O1", CH3a = "O2", CH3b = "O3", O4 = "O4")[hyp], n, events, `按事件数选定的调整集` = sets$set[match(hyp, sets$hyp)])]), "",
  "排除原因（人数）：", "", md(oc), "", md(sets[, .(假设 = hyp, 调整集 = set)]), "")
# ---------- 2. C1 主表 ----------
ord <- c("CH1", "CH2", "CH3a", "CH3b", "O4"); est <- est[match(ord, hyp)]
holm <- setNames(rep("—", 5), ord); holm["CH1"] <- "0.05（守门）"
if (identical(est[hyp == "CH1"]$state, "confirmed")) {
  fam <- est[hyp %in% c("CH2", "CH3a", "CH3b") & state != "skipped"]
  if (nrow(fam)) { p <- ifelse(is.na(fam$p) | !fam$fit_ok, 1, fam$p); o <- order(p); k <- length(p)
    for (j in seq_len(k)) holm[fam$hyp[o[j]]] <- sprintf("0.05 / %d = %.4f（第 %d 小）", k - j + 1, 0.05 / (k - j + 1), j) } }
st_cn <- c(confirmed = "确认", not_confirmed = "未确认", skipped = "跳过", not_tested = "未检验")
t2 <- est[, .(假设 = hyp, 状态 = ifelse(hyp == "O4", "次要分析 1", st_cn[state]), 调整集 = set, `按事件数本应跳过` = skip_by_event_count, 方法 = method, 改用Firth = fallback,
             df, n, events, `OR (95% CI)` = ci(or, lo, hi), P = fp(p), `Holm 阈值` = holm[hyp], `相容性比值 (95% CI)` = ci(compat_ratio, compat_lo, compat_hi), 相容性 = compat_reading)]
L <- c(L, "## 2. C1：四个确认性假设（CH1 守门 + Holm）与 O4", "",
  "Holm 阈值：CH1 确认之后，CH2、CH3a、CH3b 中未被跳过的假设按 P 由小到大逐个与 0.05 / (k − j + 1) 比较（严格小于），拟合失败的 P 记为 1；CH1 未确认时其余记为未检验。", "",
  md(t2), "", "CH3b 跳过时报告的是 Firth + 核心集的探索性估计；O4 为次要分析 1。", "")
# ---------- 3. 次要分析与 AIC ----------
L <- c(L, "## 3. C1 次要分析 1–7 与 AIC 比较", "",
  "**AIC 比较（O1）**：AIC(指示) − AIC(线性)，≥ 2 读为可区分；bootstrap 2,000 次。", "", md(rd("C1_aic.csv")), "",
  "**次要分析 1（O4）**：见第 2 节 O4 一行。", "",
  "**次要分析 2（样条，节点 1、15、73.9 分钟）**：", "", md(rd("C1_spline.csv")), "",
  "**次要分析 3（≥30 分钟指示 vs 线性分钟，ΔAIC）**：", "", md(rd("C1_i30.csv")), "",
  "**次要分析 4（亚组，O1）**：", "", md(rd("C1_subgroups.csv")), "",
  "**次要分析 5（规格分钟代替引擎分钟）**：", "", md(rd("C1_spec_exposure.csv")), "",
  "**次要分析 6（E 值）**：", "", md(rd("C1_evalues.csv")), "",
  "**次要分析 7（排除 N4/N5 的 33 人）**：", "", md(rd("C1_excl33.csv")), "")
# ---------- 4. 模块 M ----------
PN <- c(R0 = "R0（MOVER 胃肠肿瘤，n = 730）", C = "人群 C（MOVER，n = 1,690）", VDB = "VitalDB（主要人群，n = 1,363）")
L <- c(L, "## 4. 模块 M（方案 §5；只用暴露数据）", "",
  "重新分类表的列：n；参照与比较规则下标记的人数；标记 → 不标记、不标记 → 标记；重新分类比例；净差（比较 − 参照的标记比例）与 bootstrap 95% CI；kappa；10–20 分钟子集的人数与两向重新分类。", "")
for (p in names(PN)) L <- c(L, sprintf("### %s", PN[p]), "", md(rd(sprintf("M_%s_meta.csv", p))), "",
  "**第 1 项：规格组合 vs 引擎组合**", "", md(rd(sprintf("M_%s_item1.csv", p))), "", md(rd(sprintf("M_%s_item1_minutes.csv", p))), "",
  "**第 2 项：五分钟中位数（D3，动脉线病例）**", "", md(rd(sprintf("M_%s_item2.csv", p))), "",
  "**第 3 项：8 种组合各自与规格组合**", "", md(rd(sprintf("M_%s_item3_vs_spec.csv", p))), "",
  "**第 3 项：12 条只改变一个规则的路径**", "", md(rd(sprintf("M_%s_item3_paths.csv", p))), "",
  "**第 4 项：H／U 上下界（一定标记、一定不标记、无法确定）**", "", md(rd(sprintf("M_%s_item4.csv", p))), "",
  "**第 5 项：按监测方式**", "", md(rd(sprintf("M_%s_item5.csv", p))), "")
L <- c(L, "### 第 6 项：两库并列（R0、人群 C 与 VitalDB）", "", md(rd("M6_side_by_side.csv")), "")
# ---------- 5. 模块 L ----------
L <- c(L, "## 5. 模块 L（方案 §6；不报 P 值）", "",
  "主要对比：参照 = 引擎组合（>15 分钟），比较 = 规格组合；次要对比：参照 = 规格全分辨率，比较 = 五分钟中位数起点 0。描述项按四组；标准化风险只对达到门槛（≥40 人且 ≥10 个事件）的组报告；两个标记的 OR 及两者之比用 bootstrap（配对）。", "")
for (p in names(PN)) for (ct in c(primary = "主要对比", secondary = "次要对比")) {
  k <- names(which(c(primary = "主要对比", secondary = "次要对比") == ct))
  L <- c(L, sprintf("### %s：%s", PN[p], ct), "", "**四组的描述项**", "", md(rd(sprintf("L_%s_%s_describe.csv", p, k))), "",
    "**标准化风险（g 计算）**", "", md(rd(sprintf("L_%s_%s_adjusted.csv", p, k))), "",
    "**两个标记的 OR 及两者之比**", "", md(rd(sprintf("L_%s_%s_flag_or.csv", p, k))), "") }
writeLines(L, file.path(OUT_DIR, "U29_results.md"), useBytes = TRUE)
cat("written:", file.path(OUT_DIR, "U29_results.md"), length(L), "lines\n")
