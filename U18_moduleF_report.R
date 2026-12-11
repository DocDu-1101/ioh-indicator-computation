# ============================================================
# U18（U17b 第 17 项）：模块 F 正式试跑的汇总报告。只用模拟结局；只调用冻结代码 U13_T5_run.R 的 aggregate_scen()、cross_scenario()、bootval_summary()，
#   不改任何计算。在全部 64 个情形与 §3.4 bootstrap 验证完成之后运行（U18_progress.md 出现 DRIVER_DONE）
# 输出：
#   output_safe/V2_moduleF_results.md：完成情况与失败（按情形、按版本三列）、§3.5 全部指标及 MCSE、效率指标、λc 预测误差、
#     跨情形 false reassurance / false alarm、§3.4 bootstrap 验证、真值的蒙特卡洛误差、β 校准；以及 §3.8 对照用的事实表
#   output_safe/U9_tables/V2_moduleF_*.csv：完整表（含 E1 全部 r、c）
#   output_safe/U9_tables/V2F_agg_run1/、V2F_agg_run2/：两轮独立汇总的逐情形对象（只有汇总量，不含逐行数据）
# 计数都是模拟重复的次数，不是患者计数
# ============================================================
# 本机 R 进程连续读入大量文件时偶有瞬时读取错误与内部错误（方案 §0.4；第一次整体汇总时出现，结果文件本身逐个核查都完整）。因此分段汇总，
#   每段一个新的 R 进程（由调用者重试，最多 3 次），两轮各自独立完成后逐个比较，全部相同才采用：
#   Rscript U18_moduleF_report.R scen <run> <i>   单个情形 aggregate_scen()，写 output_safe/U9_tables/V2F_agg_<run>/S<i>.rds（safe_save 写后读回）
#   Rscript U18_moduleF_report.R boot <run>       bootval_summary()（情形 2、6），写 V2F_agg_<run>/boot.rds
#   Rscript U18_moduleF_report.R compare          逐个比较 run1 与 run2 的对象（identical），全部相同退出码 0，否则 3
#   Rscript U18_moduleF_report.R report <run>     读入该轮的对象，cross_scenario()，写报告与 CSV
#   读取类警告（压缩数据不完整、读取连接出错等）一律当作错误
Sys.setenv(U13F_LIB_ONLY = "1"); source("U13_T5_run.R")
ARG <- commandArgs(TRUE); MODE <- ARG[1]; RUN <- ARG[2]
DIR <- file.path(U9_DIR, "U13F_parts"); OUT <- file.path("output_safe", "V2_moduleF_results.md"); TB <- U9_DIR
strict <- function(expr) withCallingHandlers(expr, warning = function(w) if (grepl("compressed|reading from connection|corrupt|truncat|unknown input format|error reading", conditionMessage(w), ignore.case = TRUE)) stop(w))
AD <- function(run) file.path(TB, paste0("V2F_agg_", run))
if (identical(MODE, "scen")) { i <- as.integer(ARG[3]); dir.create(AD(RUN), FALSE, TRUE)
  a <- strict(aggregate_scen(i, DIR)); safe_save(a, file.path(AD(RUN), sprintf("S%02d.rds", i))); cat("SCEN_DONE", i, "\n"); quit(save = "no", status = 0) }
if (identical(MODE, "boot")) { dir.create(AD(RUN), FALSE, TRUE)
  bv <- rbindlist(lapply(BOOTVAL_SCEN, function(i) strict(bootval_summary(i, DIR)))); safe_save(bv, file.path(AD(RUN), "boot.rds")); cat("BOOT_DONE\n"); quit(save = "no", status = 0) }
if (identical(MODE, "compare")) { f1 <- sort(list.files(AD("run1"), "[.]rds$")); f2 <- sort(list.files(AD("run2"), "[.]rds$"))
  same_f <- vapply(f1, function(f) identical(strict(readRDS(file.path(AD("run1"), f))), strict(readRDS(file.path(AD("run2"), f)))), logical(1))
  same <- identical(f1, f2) && all(same_f)
  cat(sprintf("COMPARE: run1 %d 个文件、run2 %d 个文件；逐项相同 %d / %d；结论：%s\n", length(f1), length(f2), sum(same_f), length(f1), if (same) "一致" else "不一致"))
  if (!all(same_f)) cat("不同的文件：", paste(f1[!same_f], collapse = "、"), "\n")
  quit(save = "no", status = if (same) 0 else 3) }
if (!identical(MODE, "report")) stop("用法：Rscript U18_moduleF_report.R scen <run> <i> | boot <run> | compare | report <run>")
f3 <- function(x, s = NULL, d = 3) { v <- ifelse(is.na(x), "—", formatC(x, format = "f", digits = d)); if (is.null(s)) v else ifelse(is.na(x), "—", paste0(v, " (", formatC(s, format = "f", digits = d), ")")) }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- |", ncol(d)), collapse = "")),
  apply(d, 1, function(r) paste0("| ", paste(ifelse(is.na(r), "—", r), collapse = " | "), " |"))) }
lab <- function(a) a$scen[, .(情形 = idx, 人群 = pop, 机制 = mech, OR = or, gamma0 = ifelse(gamma0, "γ = 0", ""))]
# ---------- 汇总 ----------
AGG <- lapply(seq_len(nrow(SCEN)), function(i) { p <- file.path(AD(RUN), sprintf("S%02d.rds", i)); if (file.exists(p)) strict(readRDS(p)) else NULL })
names(AGG) <- seq_len(nrow(SCEN)); ok <- !vapply(AGG, is.null, logical(1)); A <- AGG[ok]
CS <- cross_scenario(A)
BV <- if (file.exists(file.path(AD(RUN), "boot.rds"))) strict(readRDS(file.path(AD(RUN), "boot.rds"))) else data.table()
# ---------- 1 完成情况与失败 ----------
COMP <- rbindlist(lapply(A, function(a) cbind(lab(a), data.table(重复数 = a$n_rep, 线性失败 = a$fail_lin, `线性：仅稳定性` = a$fail_lin_stab, `线性：运行错误` = a$fail_lin_error,
  样条失败 = a$fail_sp, `样条：仅稳定性` = a$fail_sp_stab, `样条：运行错误` = a$fail_sp_error, β封顶 = ifelse(isTRUE(a$cal$capped), "是", "否"),
  校准所得OR = f3(a$cal$achieved_or)))))
FV <- rbindlist(lapply(A, function(a) cbind(lab(a), a$fail_version)))
FVT <- FV[, .(重复数 = sum(n_rep), 失败 = sum(失败), v11 = sum(v11), 仅稳定性 = sum(仅稳定性), 运行错误 = sum(运行错误)), by = .(方法, version)]
# ---------- 2 §3.5 主要指标（线性工作模型，ρ）----------
PL <- rbindlist(lapply(A, function(a) { tr <- a$truth; km <- if ("kappa_mcse" %in% names(tr)) tr[, .(version, kappa, kappa_mcse, truth_mcse)] else tr[, .(version, kappa, kappa_mcse = NA_real_, truth_mcse)]
  cbind(lab(a), merge(a$perf, km, by = "version")) }))
T2 <- PL[, .(情形, 人群, 机制, OR, gamma0, 版本 = version, `真 κ (MCSE)` = ifelse(机制 == "M0", "不定义（M0）", f3(kappa, kappa_mcse)), 真ρ = f3(true_rho), n = n_rep, `偏倚 log ρ (MCSE)` = f3(bias, bias_mcse, 4),
  `经验 SE (MCSE)` = f3(emp_se, emp_se_mcse, 4), `模型 SE (MCSE)` = f3(mod_se, mod_se_mcse, 4), `SE 之比 (MCSE)` = f3(se_ratio, se_ratio_mcse), `覆盖率 (MCSE)` = f3(coverage, coverage_mcse),
  `v1.1 changed` = f3(p_changed, p_changed_mcse), `v1.1 negligible` = f3(p_negligible, p_negligible_mcse), `v1.1 uncertain` = f3(p_uncertain, p_uncertain_mcse),
  `§2.4 equivalent` = f3(p_equivalent, p_equivalent_mcse), `§2.4 diff within` = f3(p_diff_within, p_diff_within_mcse), `§2.4 diff important` = f3(p_diff_important, p_diff_important_mcse),
  `§2.4 inconclusive` = f3(p_inconclusive, p_inconclusive_mcse), 极端值 = n_extreme_10mad)]
# ---------- 3 ψ（≥15 分钟）与 E1（r = 15；全部 r、c 见 CSV）----------
PS <- rbindlist(lapply(A, function(a) if (is.null(a$perf_psi)) NULL else cbind(lab(a), a$perf_psi)))
E1 <- rbindlist(lapply(A, function(a) if (is.null(a$perf_e1)) NULL else cbind(lab(a), a$perf_e1)))
short <- function(d, extra = NULL) d[, c(list(情形 = 情形, 人群 = 人群, 机制 = 机制, OR = OR, gamma0 = gamma0, 版本 = version), extra, list(真比值 = f3(true_rho), n = n_rep,
  `偏倚 (MCSE)` = f3(bias, bias_mcse, 4), `经验 SE (MCSE)` = f3(emp_se, emp_se_mcse, 4), `SE 之比 (MCSE)` = f3(se_ratio, se_ratio_mcse), `覆盖率 (MCSE)` = f3(coverage, coverage_mcse),
  `v1.1 changed` = f3(p_changed, p_changed_mcse), `v1.1 negligible` = f3(p_negligible, p_negligible_mcse), `§2.4 equivalent` = f3(p_equivalent, p_equivalent_mcse),
  `§2.4 inconclusive` = f3(p_inconclusive, p_inconclusive_mcse), 极端值 = n_extreme_10mad))]
T3a <- if (nrow(PS)) short(PS) else NULL
T3b <- if (nrow(E1)) short(E1[r == 15], list(c = E1[r == 15]$c)) else NULL
# ---------- 4 效率（RE_lin、逐起点 RE_lin、样条对比效率、经验 SE 之比）与 λc ----------
RE <- rbindlist(lapply(A, function(a) { x <- merge(a$re_lin[version != "ref"], a$re_lin_phase, by = "version", all.x = TRUE)
  s <- if (is.null(a$re_spline)) NULL else dcast(a$re_spline[version != "ref" & r == 15], version ~ c, value.var = c("RE", "RE_mcse"))
  if (!is.null(s)) x <- merge(x, s, by = "version", all.x = TRUE); cbind(lab(a), x) }), fill = TRUE)
T4 <- RE[, .(情形, 人群, 机制, OR, gamma0, 版本 = version, `RE_lin (MCSE)` = ifelse(机制 == "M0", "不定义（M0）", f3(RE_lin, RE_lin_mcse)), `逐起点 RE_lin (MCSE)` = ifelse(机制 == "M0", "不定义（M0）", f3(RE_lin_phase, RE_lin_phase_mcse)),
  `样条 RE c=30 (MCSE)` = if ("RE_30" %in% names(RE)) f3(RE_30, RE_mcse_30) else "—", `样条 RE c=60 (MCSE)` = if ("RE_60" %in% names(RE)) f3(RE_60, RE_mcse_60) else "—",
  `经验 SE 之比` = f3(se_ratio), θ之比 = f3(theta_ratio))]
LA <- CS$lambda; T5 <- LA[, .(情形 = idx, 人群 = pop, 机制 = mech, OR = or, 版本 = version, λc = f3(lambda_c), 真ρ = f3(true_rho), 预测ρ = f3(pred_rho), 绝对误差 = f3(abs_err, d = 4), `绝对误差（log）` = f3(abs_err_log, d = 4))]
# ---------- 5 跨情形 ----------
pooled <- rbindlist(lapply(c("false_reassurance_rho", "false_reassurance_e1_c60", "false_reassurance_kappa", "false_alarm"), function(k) cbind(指标 = k, CS[[k]]$pooled)))
pooled[, `比例 (MCSE)` := f3(比例, MCSE)][, c("比例", "MCSE") := NULL]
# ---------- 6 真值蒙特卡洛误差（§3.3：相对经验 SE 可忽略）----------
TM <- PL[, .(行数 = .N, `truth_mcse / 经验 SE 最大值` = f3(max(truth_mcse / emp_se, na.rm = TRUE)), `中位数` = f3(median(truth_mcse / emp_se, na.rm = TRUE)))]
# ---------- 写 CSV ----------
fwrite(PL, file.path(TB, "V2_moduleF_perf_rho.csv")); if (nrow(PS)) fwrite(PS, file.path(TB, "V2_moduleF_perf_psi.csv")); if (nrow(E1)) fwrite(E1, file.path(TB, "V2_moduleF_perf_e1.csv"))
fwrite(RE, file.path(TB, "V2_moduleF_efficiency.csv")); fwrite(LA, file.path(TB, "V2_moduleF_lambda.csv")); fwrite(FV, file.path(TB, "V2_moduleF_fail_by_version.csv"))
for (k in c("false_reassurance_rho", "false_reassurance_e1_c60", "false_reassurance_kappa", "false_alarm")) fwrite(CS[[k]]$rows, file.path(TB, paste0("V2_moduleF_", k, ".csv")))
if (nrow(BV)) fwrite(BV, file.path(TB, "V2_moduleF_bootval.csv"))
# ---------- 写报告 ----------
md <- c("# 模块 F：plasmode 模拟正式试跑结果（方案 v2.0 §3）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U18_moduleF_report.R`（调用冻结代码 `U13_T5_run.R` 的 aggregate_scen、cross_scenario、bootval_summary）"), "",
  sprintf("汇总的情形：%d / %d；每个情形计划 n_sim = 1,000。括号内为蒙特卡洛 SE（MCSE）。所有计数都是模拟重复的次数，不是患者计数。", sum(ok), nrow(SCEN)),
  if (any(!ok)) paste0("**未能汇总的情形**：", paste(names(AGG)[!ok], collapse = "、")) else "", "",
  "## 1. 完成情况、模型失败与 β 校准（§3.7）", "", mdt(COMP), "",
  "### 1.1 按版本的失败（三列：v1.1 规则 / 仅因稳定性检查 / 运行错误；全部情形合计，逐情形见 V2_moduleF_fail_by_version.csv）", "", mdt(FVT), "",
  "## 2. 线性工作模型（Module A 程序；ρ = exp(θ_v − θ_ref)）：§3.5 全部指标", "",
  "真 κ = θ_v / θ_ref（M0 下不定义）；覆盖率为 95% CI 覆盖真 ρ；决策类别为各类的重复比例（v1.1 三类规则与 §2.4 四类规则）；极端值 = |估计 − 中位数| > 10 × MAD 的重复数（U16c 附加，只报告）。", "",
  mdt(T2), "",
  "## 3. ≥15 分钟二分模型（ψ 比值）", "", if (is.null(T3a)) "（无）" else mdt(T3a), "",
  "## 4. Module E 的样条程序（E1，r = 15；c = 30、60；其余 r 见 V2_moduleF_perf_e1.csv）", "", if (is.null(T3b)) "（无）" else mdt(T3b), "",
  "## 5. 相对效率（RE_lin 为主要效率指标；逐起点 RE_lin、样条对比效率与经验 SE 之比为次要、描述性）", "", mdt(T4), "",
  "## 6. 回归校准预测 exp((λc − 1)·θ_ref) 与真 ρ 的绝对误差（§3.4 第 4 项）", "", mdt(T5), "",
  "## 7. 跨情形：false reassurance 与 false alarm（§3.5；逐行见 CSV）", "",
  "false reassurance（ρ）：真 ρ 在 0.95–1.05 之外的情形 × 版本中，v1.1 规则判 negligible 的比例；E1（c = 60）：同一规则用于 E1 比值；κ 尺度：真 κ 在 0.90–1.10 之外时 v1.1 规则判 negligible 的比例；false alarm：真 ρ 在 0.99–1.01 之内时判 changed 的比例。", "",
  mdt(pooled), "", "**说明**：方案 §3.3 规定 M0 下 κ 不定义（§3.5 的 RE_lin 同样不定义）。冻结代码按真 θ_ref 是否严格为 0 判断，M0 下真 θ_ref 只是接近 0，所以第 2、5 节的 M0 行显示为「不定义（M0）」（原始数值保留在 CSV 中，不解读）；上表 κ 尺度的 false reassurance 由冻结代码 cross_scenario() 计算，包含了 3 个 M0 行，排除这 3 行的结果见 V2_moduleF_s38_facts.md，用哪一个由作者决定（U18_待决定.md）。", "",
  "## 8. §3.4 bootstrap 验证（情形 2 = P1–M1、6 = P1–M5；各 100 个重复，每个重复 500 次配对 bootstrap）", "",
  if (nrow(BV)) mdt(BV[, .(情形 = scen, 版本 = version, 重复数 = n_rep, `夹心 CI 覆盖率 (MCSE)` = f3(cover_sandwich, cover_sandwich_mcse), `bootstrap CI 覆盖率 (MCSE)` = f3(cover_boot, cover_boot_mcse),
    `夹心 SE 均值` = f3(mean_se_sandwich, d = 4), `bootstrap SE 均值` = f3(mean_se_boot, d = 4), SE之比 = f3(se_ratio), 最少成功重抽样 = min_boot_ok, 线性失败重复 = reps_fail_lin, 失败重抽样合计 = boot_fail_total)]) else "（无）", "",
  "## 9. 真值的蒙特卡洛误差（§3.3：相对于经验 SE 应可忽略）", "", mdt(TM), "")
writeLines(md, OUT); cat("完成：", OUT, "；汇总情形", sum(ok), "个\n")
