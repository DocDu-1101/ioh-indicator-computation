# ============================================================
# U18：方案 §3.8「事先写下的预期」逐条对照用的事实表（只读；只用两轮一致的汇总对象 output_safe/U9_tables/V2F_agg_run1/）
# 不做方案之外的检验，只把 §3.8 每条预期涉及的量列出来；方案规定 M0 下 κ 与 RE_lin 不定义，这里一律不使用 M0 的 κ 与 RE_lin
# 另列：冻结代码 cross_scenario() 的 κ 尺度 false reassurance 包含了 M0 行（方案规定 M0 下 κ 不定义），给出排除 M0 行后的同一合并公式结果供作者决定
# 输出 output_safe/V2_moduleF_s38_facts.md
# ============================================================
suppressMessages(library(data.table))
D <- file.path("output_safe", "U9_tables", "V2F_agg_run1")
strict <- function(expr) withCallingHandlers(expr, warning = function(w) if (grepl("compressed|reading|corrupt|truncat", conditionMessage(w), ignore.case = TRUE)) stop(w))
A <- lapply(sprintf("S%02d.rds", 1:64), function(f) strict(readRDS(file.path(D, f))))
lab <- function(a) a$scen[, .(idx, pop, mech, or, gamma0)]
PL <- rbindlist(lapply(A, function(a) cbind(lab(a), merge(a$perf, a$truth[, .(version, kappa)], by = "version"))))
RE <- rbindlist(lapply(A, function(a) cbind(lab(a), a$re_lin[version != "ref", .(version, RE_lin, RE_lin_mcse)])))
f3 <- function(x) formatC(x, format = "f", digits = 3)
mdt <- function(d) c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep(" --- |", ncol(d))), apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
main <- function(d) d[or == 1.10 & !gamma0]
out <- c("# 模块 F：§3.8 对照用的事实表", "", paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U18_moduleF_s38_facts.R`（读两轮一致的汇总对象）"), "")
# M0
m0 <- PL[mech == "M0"]
out <- c(out, "## M0", "", sprintf("情形 × 版本 %d 行。真 ρ：最小 %s、最大 %s（|log 真 ρ| 最大 %.2e）。覆盖率：%s–%s。v1.1 判 changed：%s–%s（最大值所在：%s）。", nrow(m0),
  f3(min(m0$true_rho)), f3(max(m0$true_rho)), max(abs(log(m0$true_rho))), f3(min(m0$coverage)), f3(max(m0$coverage)), f3(min(m0$p_changed)), f3(max(m0$p_changed)),
  m0[which.max(p_changed), paste0(pop, " ", version, "，MCSE ", f3(p_changed_mcse))]), "")
# M1 κ_D3
k1 <- PL[mech == "M1" & version == "D3", .(情形 = idx, 人群 = pop, OR = or, γ0 = ifelse(gamma0, "是", ""), 真κ_D3 = f3(kappa), changed = f3(p_changed), negligible = f3(p_negligible))]
out <- c(out, "## M1：真 κ_D3", "", mdt(k1), "")
# false alarm：P1 的 D1、D2
fa <- PL[pop == "P1" & version %in% c("D1", "D2") & mech != "M0", .(情形 = idx, 机制 = mech, OR = or, γ0 = ifelse(gamma0, "是", ""), 版本 = version, 真ρ = f3(true_rho), changed = f3(p_changed))]
out <- c(out, "## false alarm：P1 的 D1、D2（真 ρ 与 v1.1 判 changed 的比例；M0 以外）", "", mdt(fa), "",
  sprintf("全部情形中 D1、D2（M0 以外）v1.1 判 changed 的比例：%s–%s。", f3(min(PL[version %in% c("D1", "D2") & mech != "M0"]$p_changed)), f3(max(PL[version %in% c("D1", "D2") & mech != "M0"]$p_changed))), "")
# RE_lin
r1 <- main(RE)[mech != "M0" & version == "D1"]
out <- c(out, "## RE_lin", "", sprintf("D1（主要情形，OR 1.10、γ 按 §3.2，M0 以外，%d 行）：%s–%s。", nrow(r1), f3(min(r1$RE_lin)), f3(max(r1$RE_lin))), "")
rm <- dcast(main(RE)[mech != "M0" & version %in% c("D3", "D4")], pop + version ~ mech, value.var = "RE_lin")
mc <- setdiff(names(rm), c("pop", "version"))
rm[, `:=`(M1小于1 = ifelse(M1 < 1, "是", "否"), 最低的机制 = apply(.SD, 1, function(x) mc[which.min(x)])), .SDcols = mc]
for (m in mc) set(rm, j = m, value = f3(rm[[m]]))
out <- c(out, "D3、D4 的 RE_lin（主要情形，按人群 × 机制）：", "", mdt(rm), "")
# M5
m5 <- PL[mech == "M5" & version %in% c("D3", "D4"), .(情形 = idx, 人群 = pop, OR = or, γ0 = ifelse(gamma0, "是", ""), 版本 = version, 真κ = f3(kappa), changed = f3(p_changed), negligible = f3(p_negligible))]
out <- c(out, "## M5：真 κ_D3、D4 与 v1.1 判断", "", mdt(m5), "")
# κ 尺度 false reassurance（真 κ 在 0.90–1.10 之外）
fk <- PL[!is.na(kappa) & (kappa < 0.90 | kappa > 1.10)]
pool <- function(d) { n <- sum(d$n_rep); q <- sum(d$n_rep * d$p_negligible) / n; sprintf("%d 行，%d 个重复，比例 %s（MCSE %s）", nrow(d), n, f3(q), f3(sqrt(q * (1 - q) / n))) }
out <- c(out, "## κ 尺度的 false reassurance（真 κ 在 0.90–1.10 之外的情形 × 版本中 v1.1 判 negligible 的比例）", "",
  paste0("- 冻结代码 cross_scenario() 的合并结果（含 M0 行）：", pool(fk)),
  paste0("- 其中 M0 行：", nrow(fk[mech == "M0"]), " 行（方案 §3.3 规定 M0 下 κ 不定义）"),
  paste0("- 排除 M0 行、同一合并公式：", pool(fk[mech != "M0"])), "",
  "逐行（M0 以外）：", "", mdt(fk[mech != "M0", .(情形 = idx, 人群 = pop, 机制 = mech, OR = or, γ0 = ifelse(gamma0, "是", ""), 版本 = version, 真κ = f3(kappa), negligible = f3(p_negligible))][order(-as.numeric(negligible))]), "")
# M6
m6 <- PL[mech == "M6" & version == "D3", .(情形 = idx, 人群 = pop, 真κ_D3 = f3(kappa))]
cap <- rbindlist(lapply(A, function(a) data.table(idx = a$scen$idx, mech = a$scen$mech, capped = isTRUE(a$cal$capped))))
out <- c(out, "## M6：真 κ_D3 与 β 是否封顶", "", mdt(merge(m6, cap[, .(情形 = idx, β封顶 = ifelse(capped, "是", "否"))], by = "情形")), "",
  paste0("β 封顶的情形：", paste(cap[capped == TRUE, paste0(idx, "（", mech, "）")], collapse = "、")), "")
writeLines(out, file.path("output_safe", "V2_moduleF_s38_facts.md")); cat("完成：output_safe/V2_moduleF_s38_facts.md\n")
