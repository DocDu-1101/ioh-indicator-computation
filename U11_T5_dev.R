# ============================================================
# 方案 v2 第 2 稿模块 F 的开发运行（U11 第 5 项；2026-10-12，方案 v2 登记与代码冻结之前）
# 与 U10_T5_dev.R 相同，只改两处：(1) 协变量效应 γ 改用方案第 2 稿 §3.2 的事先确定值（唯一定义在 U11_gamma.R）；
# (2) 增加「相对效率」：每个版本自身的样条对比（c = 60、30 对 r；r 取候选 5、10、15）的经验 SE ÷ 参照版本的经验 SE
# 只允许：P1（A-MOVER）中的 M0 与 M1，每个情形 50 次重复，只用来确认代码；不运行其他情形，不做计时试跑
# 种子与 U10 开发运行相同：校准 20261012；真值 20261199 + 情形序号；重复 20261112 + 情形序号 × 1000 + 重复序号
# 结局为模拟，不读取真实结局。输出：output_safe/U11_T5_dev.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R")
NREP <- 50; P <- load_P("P1"); stopifnot(nrow(P$d) == 320)
G <- gamma_for(colnames(P$Z)); eta0 <- drop(P$Z %*% G)
ROWS <- list()
for (k in seq_along(c("M0", "M1"))) { m <- c("M0", "M1")[k]; t0 <- Sys.time()
  cal <- calibrate_beta(P, m, gamma = G)
  prob <- plogis(cal$alpha + eta0 + cal$beta * comp_vec(P, m))
  tr <- truth_stack(P, prob, K = 200, seed = 20261199 + k)
  est <- list(); sp <- list()
  for (s in seq_len(NREP)) { y <- gen_y(prob, 20261112 + k * 1000 + s)
    e <- estimate_rho(P, y); if (!is.null(e)) est[[s]] <- e[, rep := s]
    c2 <- spline_contrasts(P, y); if (!is.null(c2)) sp[[s]] <- c2[, rep := s] }
  est <- rbindlist(est); sp <- rbindlist(sp)
  pf <- performance(est, tr)
  lam <- rbindlist(lapply(names(P$fams), function(fm) data.table(version = fm,
    lambda_c = mean(vapply(P$fams[[fm]], function(v) lambda_c(P$d[[P$ref]], P$d[[v]], P$Z), numeric(1))))))
  tt <- merge(tr, lam, by = "version"); tt[, pred_rho := exp((lambda_c - 1) * theta_ref)]
  ROWS[[m]] <- list(cal = cal, truth = tt, perf = pf, re = rel_efficiency(sp), n_ok = uniqueN(est$rep), n_ok_sp = uniqueN(sp$rep), mean_risk = mean(prob),
                    secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}
f3 <- function(x, d = 3) formatC(x, format = "f", digits = d)
md <- c("# U11 模块 F：开发运行（P1 中的 M0、M1，各 50 次；模拟结局；方案第 2 稿的 γ）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U11_T5_dev.R`（函数在 `U10_T5_lib.R`，γ 在 `U11_gamma.R`）"), "",
  "**只是开发运行**：用于确认代码，不是方案的正式试跑；结果不用于任何推断。", "",
  sprintf("γ（方案第 2 稿 §3.2，每单位 log OR）：%s。", paste(sprintf("%s %s", names(G), f3(G, 4)), collapse = "；")),
  "CI 用夹心方差（按患者聚类的叠加估计方程），线性工作模型为 logistic（协变量 + 暴露/10），起点平均。相对效率 = 版本自身样条对比（节点 1.00 / 15.00 / 73.90，起点平均）在 50 次重复间的经验 SE ÷ 参照版本的经验 SE；> 1 表示版本的曲线更不精确；MCSE 由对重复的 500 次 bootstrap 得到。", "")
for (m in names(ROWS)) { R <- ROWS[[m]]
  md <- c(md, paste0("## ", m), "",
    sprintf("β = %s（%s）；α = %s；平均风险 %s；参照工作模型的大样本 OR（校准用叠加 100 份）= %s；线性模型成功的重复 %d / %d，样条模型成功的重复 %d / %d；用时 %.0f 秒。",
            f3(R$cal$beta, 4), if (isTRUE(R$cal$capped)) "**达到上限**" else "未达上限", f3(R$cal$alpha), f3(R$mean_risk), if (is.na(R$cal$achieved_or)) "—" else f3(R$cal$achieved_or, 4),
            R$n_ok, NREP, R$n_ok_sp, NREP, R$secs), "",
    "### 真值（叠加 200 份结局）与 λc 预测", "",
    mdt(R$truth[, .(版本 = version, 真值_rho = f3(exp(log_rho), 4), 真值MCSE_log = f3(truth_mcse, 4), 真值_kappa = if (m == "M0") "—（M0 不定义）" else f3(kappa),
                    参照theta真值 = f3(theta_ref, 4), lambda_c = f3(lambda_c), lambda_c预测rho = f3(pred_rho, 4))]), "",
    "### 表现（50 次重复）", "",
    mdt(R$perf[, .(版本 = version, 重复 = n_rep, 偏倚_log = f3(bias, 4), 偏倚MCSE = f3(bias_mcse, 4), 经验SE = f3(emp_se, 4), 模型SE均值 = f3(mod_se, 4), SE比 = f3(se_ratio),
                   覆盖率 = f3(coverage), 覆盖率MCSE = f3(coverage_mcse), v11_changed = f3(p_changed), v11_negligible = f3(p_negligible), v11_uncertain = f3(p_uncertain))]), "",
    "### 相对效率（样条对比的经验 SE，版本 ÷ 参照）", "",
    mdt(R$re[version != "ref"][order(r, c, version), .(r, c, 版本 = version, 版本经验SE_log = f3(emp_se), 参照经验SE_log = f3(ref_emp_se), 相对效率 = f3(rel_eff), MCSE = f3(rel_eff_mcse), 重复 = n_rep)]), "")
}
writeLines(md, file.path(OUT_DIR, "U11_T5_dev.md")); message("完成：output_safe/U11_T5_dev.md")
