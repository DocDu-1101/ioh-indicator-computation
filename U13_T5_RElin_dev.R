# ============================================================
# U13 第 2 项：模块 F 主要效率指标 RE_lin 的开发运行（方案 v2 第 4 稿 §3.5；登记与代码冻结之前，只用模拟结局）
# 只运行 P1（A-MOVER）中的 M1，50 次重复；不运行其他情形，不做计时试跑
# 设定与 U11_T5_dev.R / U12_T5_RE_dev.R 的 M1 相同：γ 为 §3.2 的值；β 校准种子 20261012；重复种子 20261112 + 2 × 1000 + 重复序号；
#   真值叠加 200 份（种子 20261199 + 2；线性真值与样条真值来自同一组叠加结局）
# 主要：RE_lin = (θ_v / SE_v)² ÷ (θ_ref / SE_ref)²（线性工作模型每 10 分钟 log OR）；次要：样条对比的 RE（r = 15，c = 30 / 60）与 SE 之比
# 输出：output_safe/U13_T5_RElin_dev.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R")
NREP <- 50; k <- 2; m <- "M1"; t0 <- Sys.time()
P <- load_P("P1"); stopifnot(nrow(P$d) == 320)
G <- gamma_for(colnames(P$Z)); eta0 <- drop(P$Z %*% G)
cal <- calibrate_beta(P, m, gamma = G)
prob <- plogis(cal$alpha + eta0 + cal$beta * comp_vec(P, m))
TR <- truth_stack(P, prob, K = 200, seed = 20261199 + k); TS <- spline_truth(P, prob, K = 200, seed = 20261199 + k)
EST <- list(); SP <- list()
for (s in seq_len(NREP)) { y <- gen_y(prob, 20261112 + k * 1000 + s)
  e <- estimate_rho(P, y, sandwich = FALSE); if (!is.null(e)) EST[[s]] <- e[, rep := s]
  c2 <- spline_contrasts(P, y); if (!is.null(c2)) SP[[s]] <- c2[, rep := s] }
EST <- rbindlist(EST); SP <- rbindlist(SP)
RL <- rel_eff_lin(EST, TR); RS <- rel_eff_wald(SP, TS)
f3 <- function(x, d = 3) formatC(x, format = "f", digits = d)
md <- c("# U13 模块 F：主要效率指标 RE_lin 的开发运行（P1 中的 M1，50 次；模拟结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U13_T5_RElin_dev.R`（函数在 `U10_T5_lib.R`：rel_eff_lin、rel_eff_wald）"), "",
  "**只是开发运行**：用于确认代码，不是方案的正式试跑；结果不用于任何推断。", "",
  sprintf("β = %s（%s）；校准后参照工作模型的 OR = %s；线性模型成功的重复 %d / %d，样条模型 %d / %d；用时 %.0f 秒。", f3(cal$beta, 4), if (isTRUE(cal$capped)) "达到上限" else "未达上限",
          f3(cal$achieved_or, 4), uniqueN(EST$rep), NREP, uniqueN(SP$rep), NREP, as.numeric(difftime(Sys.time(), t0, units = "secs"))), "",
  "## 主要指标：RE_lin（线性工作模型，每 10 分钟，起点平均）", "",
  "RE_lin = (θ_v / SE_v)² ÷ (θ_ref / SE_ref)²：θ 为真值（叠加 200 份结局），SE 为 50 次重复间的经验 SE。Wald 统计量不随暴露的平移和缩放而变，所以 RE_lin 只反映处理造成的信息损失；RE_lin = 0.8 约相当于用全分辨率数据时 80% 的患者所含的信息。MCSE 由对重复的 500 次 bootstrap 得到（θ 视为已知）。", "",
  mdt(RL[version != "ref"][order(version), .(版本 = version, 真值θ = f3(theta_true, 4), θ之比 = f3(theta_ratio), 经验SE = f3(emp_se, 4), SE之比 = f3(se_ratio), RE_lin = f3(RE_lin), MCSE = f3(RE_lin_mcse), 重复 = n_rep)]), "",
  sprintf("参照：真值 θ = %s，经验 SE = %s。", f3(RL[version == "ref"]$theta_true, 4), f3(RL[version == "ref"]$emp_se, 4)), "",
  "## 次要指标：样条对比的 RE 与 SE 之比（r = 15）", "",
  "样条对比的 RE 可以大于 1：处理改变了暴露的尺度，固定分钟数的对比（15 对 c 分钟）在处理后对应曲线的另一段（方案第 4 稿 §0.4、§3.5）。只作描述。", "",
  mdt(RS[version != "ref" & r == 15][order(c, version), .(r, c, 版本 = version, ψ之比 = f3(psi_ratio), SE之比 = f3(se_ratio), 样条对比RE = f3(RE), MCSE = f3(RE_mcse))]))
writeLines(md, file.path(OUT_DIR, "U13_T5_RElin_dev.md")); message("完成：output_safe/U13_T5_RElin_dev.md")
