# ============================================================
# U28 事件清点（OSF v3.0 §4「Event count」）：Rscript R/U28_eventcount.R
#   只把人群 C 中 O1–O4 的边际总数（及各结局排除的人数）写入带日期的日志；不涉及任何暴露或协变量
#   U28 中只在遮蔽演练里运行（结局量打乱，总数与真实相同，所以不看）；U29（登记之后）在 real 模式下运行，提交日志并打 tag c1-eventcount-r1
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
source("R/U28_lib_c1.R"); source("R/U28_data.R")
mode <- u28_mode()
d <- load_C()[, .(LOG_ID, MRN, g8)]
Q <- mover_quantities(d$LOG_ID); if (mode == "masked") Q <- c_permute(Q)
oc <- c_outcomes(Q, d$g8)
f <- u28_out(sprintf("eventcount_%s.log", format(Sys.Date(), "%Y-%m-%d")))
writeLines(c(sprintf("事件清点（%s 模式；%s）", mode, format(Sys.Date(), "%Y-%m-%d")), "", "O1–O4 的边际总数（人群 C，n = 1,690）："), f)
fwrite(c_eventcount(oc$Y, oc$cnt), f, append = TRUE, col.names = TRUE); write("", f, append = TRUE); fwrite(oc$cnt, f, append = TRUE, col.names = TRUE)
u28_done("EVENTCOUNT")
