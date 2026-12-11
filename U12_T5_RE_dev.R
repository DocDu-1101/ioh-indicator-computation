# ============================================================
# U12 第 4 项：模块 F 主要效率指标 RE_v 的开发运行（方案 v2 第 3 稿 §3.5；登记与代码冻结之前，只用模拟结局）
# 只运行 P1（A-MOVER）中的 M1，50 次重复；不运行其他情形，不做计时试跑
# 设定与 U11_T5_dev.R 的 M1 相同：γ 为 §3.2 的值（U11_gamma.R），β 按参照工作模型 OR 1.10 校准（种子 20261012）；
#   重复的种子 20261112 + 2 × 1000 + 重复序号；真值叠加 200 份（种子 20261199 + 2，与 U11 的线性真值为同一组叠加结局）
# RE_v = (ψ_v / SE_v)² ÷ (ψ_ref / SE_ref)²；SE 之比为辅助指标。r = 5、10、15 都报告（r = 15 为 U11 选定值）；c = 30、60
# 输出：output_safe/U12_T5_RE_dev.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R")
NREP <- 50; k <- 2; m <- "M1"; t0 <- Sys.time()
P <- load_P("P1"); stopifnot(nrow(P$d) == 320)
G <- gamma_for(colnames(P$Z)); eta0 <- drop(P$Z %*% G)
cal <- calibrate_beta(P, m, gamma = G)
prob <- plogis(cal$alpha + eta0 + cal$beta * comp_vec(P, m))
TR <- spline_truth(P, prob, K = 200, seed = 20261199 + k)
SP <- rbindlist(lapply(seq_len(NREP), function(s) { c2 <- spline_contrasts(P, gen_y(prob, 20261112 + k * 1000 + s)); if (is.null(c2)) NULL else c2[, rep := s] }))
RE <- rel_eff_wald(SP, TR)
f3 <- function(x, d = 3) formatC(x, format = "f", digits = d)
md <- c("# U12 模块 F：主要效率指标 RE 的开发运行（P1 中的 M1，50 次；模拟结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U12_T5_RE_dev.R`（函数在 `U10_T5_lib.R`：spline_truth、rel_eff_wald）"), "",
  "**只是开发运行**：用于确认代码，不是方案的正式试跑；结果不用于任何推断。", "",
  sprintf("β = %s（%s）；校准后参照工作模型的 OR = %s；样条模型成功的重复 %d / %d；用时 %.0f 秒。", f3(cal$beta, 4), if (isTRUE(cal$capped)) "达到上限" else "未达上限", f3(cal$achieved_or, 4), uniqueN(SP$rep), NREP,
          as.numeric(difftime(Sys.time(), t0, units = "secs"))), "",
  "**RE_v = (ψ_v / SE_v)² ÷ (ψ_ref / SE_ref)²**（方案第 3 稿 §3.5，主要效率指标）：ψ 为版本自身样条对比（log OR，c 对 r，起点平均）的真值，由叠加 200 份结局得到；SE 为 50 次重复间的经验 SE。RE < 1 表示处理后的数据所含信息少于参照（RE = 0.8 约相当于保留 80% 的患者）。MCSE 由对重复的 500 次 bootstrap 得到（ψ 视为已知）。SE 之比（版本 ÷ 参照）为辅助指标；ψ 之比 = 对比被压缩的程度。", "",
  mdt(RE[version != "ref"][order(-r, c, version), .(r, c, 版本 = version, 真值ψ = f3(psi), 参照真值ψ = f3(psi / psi_ratio), ψ之比 = f3(psi_ratio), 经验SE = f3(emp_se), SE之比_辅助 = f3(se_ratio),
                                                    RE = f3(RE), RE_MCSE = f3(RE_mcse), 重复 = n_rep)]), "",
  "读法：RE ≈ (ψ 之比)² ÷ (SE 之比)²。U11 中 SE 之比都小于 1；RE 同时计入对比被压缩的程度。")
writeLines(md, file.path(OUT_DIR, "U12_T5_RE_dev.md")); message("完成：output_safe/U12_T5_RE_dev.md")
