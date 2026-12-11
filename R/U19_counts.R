# U19（2026-10-16，作者决定稿件写精确数）：模块 I 中 MOVER 食管组与肝胆组的事件数（内部报告中被 <11 规则隐藏）
# 队列与结局定义与 U12_moduleI.R 完全相同（U12_lib.R::pop_R0(TRUE)，主要结局 primary）；不拟合任何模型
# 只输出两个整数到 output_safe/U19_counts.txt；须在命令进程中设置 U12_MODE=real 与 U_REAL_OUTCOME=YES_AFTER_OSF_V2
# 核对：其余三组与总数须等于已报告的 V2_moduleI_results.md（结直肠 107、胰腺 47、胃 13；合计 183），否则停止、不输出
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
stopifnot(u12_mode() == "real")
d <- pop_R0(TRUE)
ev <- tapply(d$primary, d$proc, sum)
stopifnot(sum(ev) == 183, ev[["结直肠"]] == 107, ev[["胰腺"]] == 47, ev[["胃"]] == 13, sum(d$proc == "食管") == 50, sum(d$proc == "肝胆") == 14)
out <- c("# U19：模块 I 两组事件数（MOVER R0 队列，同 U12_moduleI.R 的定义；作者决定稿件写精确数）",
         paste0("oesophageal_events ", ev[["食管"]]), paste0("hepatobiliary_events ", ev[["肝胆"]]))
writeLines(out, file.path(OUT_DIR, "U19_counts.txt"), useBytes = TRUE)
