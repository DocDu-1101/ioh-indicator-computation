# ============================================================
# 方案 v2 草稿模块 F 的开发运行（2026-10-12，方案 v2 登记与代码冻结之前）
# 只允许：P1（A-MOVER）中的 M0 与 M1，每个情形 50 次重复（方案草稿 §3.6 的开发阶段）；不运行其他情形，不做正式计时试跑
# 种子：开发用 20261112 + 情形序号 × 1000 + 重复序号（与方案为正式试跑预留的 20261012 + 情形序号分开）
# 结局为模拟（γ 暂取 0，见 U10_待决定.md），不读取真实结局
# 输出：output_safe/U10_T5_dev.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R")
NREP <- 50; P <- load_P("P1"); stopifnot(nrow(P$d) == 320)
ROWS <- list()
for (k in seq_along(c("M0", "M1"))) { m <- c("M0", "M1")[k]; t0 <- Sys.time()
  cal <- calibrate_beta(P, m)
  prob <- plogis(cal$alpha + cal$beta * comp_vec(P, m))
  tr <- truth_stack(P, prob, K = 200, seed = 20261199 + k)
  est <- rbindlist(lapply(seq_len(NREP), function(s) { e <- estimate_rho(P, gen_y(prob, 20261112 + k * 1000 + s)); if (is.null(e)) NULL else e[, rep := s] }))
  pf <- performance(est, tr)
  # λc 预测（方法 4）：参照暴露对版本暴露与协变量回归的斜率，预测 ρ = exp((λc − 1)·θ_ref 真值)
  lam <- rbindlist(lapply(names(P$fams), function(fm) data.table(version = fm,
    lambda_c = mean(vapply(P$fams[[fm]], function(v) lambda_c(P$d[[P$ref]], P$d[[v]], P$Z), numeric(1))))))
  tt <- merge(tr, lam, by = "version"); tt[, pred_rho := exp((lambda_c - 1) * theta_ref)]
  ROWS[[m]] <- list(cal = cal, truth = tt, perf = pf, n_ok = uniqueN(est$rep), mean_risk = mean(prob), secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}
f3 <- function(x, d = 3) formatC(x, format = "f", digits = d)
md <- c("# U10 模块 F：开发运行（P1 中的 M0、M1，各 50 次；模拟结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U10_T5_dev.R`（函数在 `U10_T5_lib.R`）"), "",
  "**只是开发运行**：用于检查代码，不是方案的正式试跑；结果不用于任何推断。γ（协变量效应）暂取 0。CI 用夹心方差（按患者聚类的叠加估计方程），工作模型为线性 logistic（协变量 + 暴露/10），起点平均。", "")
for (m in names(ROWS)) { R <- ROWS[[m]]
  md <- c(md, paste0("## ", m), "",
    sprintf("β = %s（%s）；α = %s；平均风险 %s；参照工作模型的大样本 OR（校准用叠加 100 份）= %s；成功的重复 %d / %d；用时 %.0f 秒。",
            f3(R$cal$beta, 4), if (isTRUE(R$cal$capped)) "**达到上限**" else "未达上限", f3(R$cal$alpha), f3(R$mean_risk), if (is.na(R$cal$achieved_or)) "—" else f3(R$cal$achieved_or, 4),
            R$n_ok, NREP, R$secs), "",
    "### 真值（叠加 200 份结局）与 λc 预测", "",
    mdt(R$truth[, .(版本 = version, 真值_rho = f3(exp(log_rho), 4), 真值MCSE_log = f3(truth_mcse, 4), 真值_kappa = if (m == "M0") "—（M0 不定义）" else f3(kappa),
                    参照theta真值 = f3(theta_ref, 4), lambda_c = f3(lambda_c), lambda_c预测rho = f3(pred_rho, 4))]), "",
    "### 表现（50 次重复）", "",
    mdt(R$perf[, .(版本 = version, 重复 = n_rep, 偏倚_log = f3(bias, 4), 偏倚MCSE = f3(bias_mcse, 4), 经验SE = f3(emp_se, 4), 模型SE均值 = f3(mod_se, 4), SE比 = f3(se_ratio),
                   覆盖率 = f3(coverage), 覆盖率MCSE = f3(coverage_mcse), v11_changed = f3(p_changed), v11_negligible = f3(p_negligible), v11_uncertain = f3(p_uncertain))]), "")
}
writeLines(md, file.path(OUT_DIR, "U10_T5_dev.md")); message("完成：output_safe/U10_T5_dev.md")
