# ============================================================
# C0b-2 报告（2026-10-21）：汇总 R/UC0b_power.R 的 32 个情形（derived_local/c0b_power/sc_XX.rds）→ output_safe/C0b_power.md
# 只有模拟汇总，没有任何真实结局
# ============================================================
source("config.R")
suppressPackageStartupMessages(library(data.table))
fs <- sprintf(file.path(LOCAL_DIR, "c0b_power", "sc_%02d.rds"), 1:32); stopifnot(all(file.exists(fs)))
S <- rbindlist(lapply(fs, function(f) { x <- readRDS(f); R <- x$R
  data.table(dropped = if (length(x$dropped)) paste(x$dropped, collapse = "、") else "无", pop = x$sc$pop, outcome = x$sc$outcome, or = x$sc$or, n = x$n, alpha = x$alpha, nsim = x$nsim, ev = mean(R[, "ev"]),
             power = mean(R[, "sig"]), fail = sum(R[, "fail"]), aic_ok = sum(!is.na(R[, "aic_lin"]) & !is.na(R[, "aic_bin"])),
             aic_win = mean((R[, "aic_lin"] <= R[, "aic_bin"] - 2)[!is.na(R[, "aic_lin"]) & !is.na(R[, "aic_bin"])])) }))
stopifnot(all(S$nsim == 2000))                                                    # 计时试跑留下的 20 次结果必须已被重算覆盖
OL <- c(O1 ="O1 Prolonged stay or death (25%)", O2 = "O2 Non-home discharge (8.8%)", O3 = "O3 Return to OR (29/730 = 4.0%; Firth)", O3b = "O3 Return to OR (6%; Firth)")
mdt <- function(d) c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
pw <- dcast(S[, .(outcome = OL[outcome], pop = paste0(pop, " (n = ", format(n, big.mark = ","), ")"), or = sprintf("OR %.2f", or),
                  v = sprintf("%.0f%%", 100 * power))], outcome + pop ~ or, value.var = "v")
ac <- dcast(S[, .(outcome = OL[outcome], pop = paste0(pop, " (n = ", format(n, big.mark = ","), ")"), or = sprintf("OR %.2f", or),
                  v = sprintf("%.0f%%", 100 * aic_win))], outcome + pop ~ or, value.var = "v")
det <- S[, .(Population = pop, Outcome = outcome, `OR per 10 min` = sprintf("%.2f", or), n = format(n, big.mark = ","), `Mean events` = sprintf("%.1f", ev),
             `Power (MC SE)` = sprintf("%.1f%% (%.1f)", 100 * power, 100 * sqrt(power * (1 - power) / nsim)), `Fit failures` = fail,
             `AIC: linear ≥2 lower than ≥15-min binary` = sprintf("%.1f%% (of %d)", 100 * aic_win, aic_ok))]
out <- c("# C0b-2 把握度模拟（不用确认人群的任何结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/UC0b_power.R`（模拟）、`R/UC0b_power_report.R`（汇总）　　每个情形 ", S$nsim[1], " 次，种子 20261021 + 情形编号"), "",
  "- 数据生成：每次模拟用候选人群的真实暴露与协变量，logit P = α + β × (累计 MAP<65 分钟 / 10)，α 按目标事件率校准；协变量在生成中不起作用。",
  "- 拟合：协变量 = R0 的 COVS + 肿瘤诊断（C0：消化道恶性肿瘤，R0 的定义；C0b：任何恶性肿瘤）+ 择期与否；O1、O2 为 logistic（Wald CI），O3 为 Firth（logistf 1.26.1，轮廓似然 CI）。",
  "- 把握度 = 每 10 分钟 OR 的 95% CI 不含 1 的比例（拟合失败计为不显著）。AIC 一栏：数据按线性生成时，线性模型的 AIC 比「≥15 分钟二分」模型低至少 2 的比例（两个 logistic 模型，协变量相同）。",
  paste0("- 该人群中取值不变、因而不进入模型的协变量：", paste(unique(S[, sprintf("%s：%s", pop, dropped)]), collapse = "；"),
         "（第一次运行时 C0 的肿瘤诊断全为 0，信息矩阵奇异，每次拟合都失败；2026-10-21 11:20 修正后重算 C0 的 16 个情形。C0b 没有常数协变量，结果不受影响、未重算）。"), "",
  "## 把握度（每 10 分钟 OR 的 95% CI 不含 1 的比例）", "", mdt(pw), "",
  "## 线性模型的 AIC 比 ≥15 分钟二分模型低至少 2 的比例", "", mdt(ac), "",
  "## 明细", "", mdt(det), "",
  "参照：R0 中主要结局每 10 分钟 OR 1.10；非回家出院 1.12；回手术室（H2c，Firth）1.14。这些是 R0 的估计，确认人群中的真实效应可能更小（赢家诅咒）。")
writeLines(out, file.path(OUT_DIR, "C0b_power.md"), useBytes = TRUE)
message("完成：output_safe/C0b_power.md")
