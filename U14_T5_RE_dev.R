# ============================================================
# U14 第 4 项：逐起点 RE_lin 的开发运行（方案 v2 第 5 / 6 稿 §3.5；登记与代码冻结之前，只用模拟结局）
# 只运行 P1（A-MOVER）中的 M1，50 次重复；设定、种子与 U13_T5_RElin_dev.R 相同（γ 为 §3.2 的值；β 校准种子 20261012；
#   重复种子 20261112 + 2 × 1000 + 重复序号；真值叠加 200 份，种子 20261199 + 2）
# 报告：主要指标 RE_lin（起点平均的估计）与次要指标逐起点 RE_lin（每个起点单独计算后取平均）
# 输出：output_safe/U14_T5_RE_dev.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R"); source("U10_outcome_guard.R")
source("U10_T5_lib.R"); source("U11_gamma.R"); source("U14_T5_lib.R")
NREP <- 50; k <- 2; t0 <- Sys.time()
P <- load_P("P1"); stopifnot(nrow(P$d) == 320)
G <- gamma_for(colnames(P$Z)); eta0 <- drop(P$Z %*% G)
cal <- calibrate_beta(P, "M1", gamma = G); prob <- plogis(cal$alpha + eta0 + cal$beta * comp_vec(P, "M1"))
TR <- truth_stack(P, prob, K = 200, seed = 20261199 + k)
set.seed(20261199 + k); n <- nrow(P$d); Y <- rbinom(n * 200, 1, rep(prob, 200))                 # 与 truth_stack 同一组叠加结局
PS <- P; PS$d <- P$d[rep(seq_len(n), 200)]; PS$Z <- P$Z[rep(seq_len(n), 200), , drop = FALSE]
TCOL <- attr(estimate_rho(PS, Y, sandwich = FALSE), "theta_col")
EST <- list(); ECOL <- list()
for (s in seq_len(NREP)) { e <- estimate_rho(P, gen_y(prob, 20261112 + k * 1000 + s), sandwich = FALSE)
  if (!is.null(e)) { ECOL[[s]] <- as.list(attr(e, "theta_col")); EST[[s]] <- e[, rep := s] } }
EST <- rbindlist(EST); ECOL <- rbindlist(ECOL)
RL <- rel_eff_lin(EST, TR); RP <- rel_eff_lin_phase(ECOL, TCOL, P)
f3 <- function(x, d = 3) formatC(x, format = "f", digits = d)
TB <- merge(RL[version != "ref", .(版本 = version, θ之比 = f3(theta_ratio), SE之比 = f3(se_ratio), RE_lin = sprintf("%s（%s）", f3(RE_lin), f3(RE_lin_mcse)))],
            RP[, .(版本 = version, 起点数 = n_phase, 逐起点RE_lin = sprintf("%s（%s）", f3(RE_lin_phase), f3(RE_lin_phase_mcse)))], by = "版本")
md <- c("# U14 模块 F：RE_lin 与逐起点 RE_lin 的开发运行（P1 中的 M1，50 次；模拟结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U14_T5_RE_dev.R`（函数在 `U10_T5_lib.R::rel_eff_lin`、`U14_T5_lib.R::rel_eff_lin_phase`）"), "",
  "**只是开发运行**：用于确认代码，不是方案的正式试跑；结果不用于任何推断。", "",
  sprintf("β = %s；线性模型成功的重复 %d / %d；用时 %.0f 秒。", f3(cal$beta, 4), uniqueN(EST$rep), NREP, as.numeric(difftime(Sys.time(), t0, units = "secs"))), "",
  "- **RE_lin（主要）**：起点平均的 θ（模块 A 实际使用的估计）的期望 Wald χ² 之比；起点平均本身降低 SE，所以可能接近或略高于 1。",
  "- **逐起点 RE_lin（次要）**：每个起点的 θ 单独计算 (θ_vp / SE_vp)² ÷ (θ_ref / SE_ref)²，再对起点取平均，只反映处理造成的信息损失。", "括号内为 MCSE（对重复的 500 次 bootstrap）。", "",
  mdt(TB))
writeLines(md, file.path(OUT_DIR, "U14_T5_RE_dev.md")); message("完成：output_safe/U14_T5_RE_dev.md")
