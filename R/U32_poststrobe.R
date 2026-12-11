# ============================================================
# U32 第 4 项：事后描述性补充（STROBE 16(a) 与 14(c)；计划 protocol/U32_plan.md，tag u32-plan-r1）
#   4a 未调整的估计：确认队列中 C1 的每个假设（CH1、CH2、CH3a、CH3b 的探索性估计）与 O4，用同一结局、同一暴露（每 10 分钟），不加协变量再拟合一次：
#      CH2 只放 ≥15 分钟指示与分钟数，做似然比检验（冻结的 fit_ch2，协变量矩阵为 0 列）；CH3b 与原分析一样用 Firth；其余 logistic（失败时 Firth，同冻结的 fit_hyp）
#      与登记的调整后估计（v3-real-r1 的 C1_estimates.csv）并列；不加 Holm，不作确认性解读
#   4b 住院时间：三个队列各报告术后住院天数的中位数（四分位间距），起算点与 O1 相同（MOVER：出手术室；VitalDB：手术结束 opend），
#      在院内存活且住院时间可计算的病人中计算；院内死亡单独计数
#   只调用冻结的函数（R/U28_lib_c1.R、R/U28_data.R），不修改；读取结局量：须在运行命令的进程中设置 U28_MODE=real 与口令（u28_mode()），同 U29
#   输出目录 = 环境变量 U28_OUT（derived_local/U32/run1 或 run2）：U32_unadjusted.csv、U32_los.csv；只写汇总
#   运行：U28_MODE=real U_REAL_OUTCOME=… U28_OUT=derived_local/U32/run1 Rscript R/U32_poststrobe.R（两个独立进程各一次）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
source("R/U28_lib_c1.R"); source("R/U28_data.R")
mode <- u28_mode(); stopifnot(mode == "real")
# ---------- 4a ----------
d <- load_C(); DS <- c_design(d); Q <- mover_quantities(d$LOG_ID); oc <- c_outcomes(Q, d$g8); Y <- oc$Y
X0 <- matrix(numeric(0), nrow = nrow(d), ncol = 0)
est <- fread(file.path(LOCAL_DIR, "U29_real", "run1", "C1_estimates.csv"))       # 登记的调整后估计（v3-real-r1）
rows <- function(y) intersect(which(!is.na(y)), which(!is.na(DS$x10)))            # 同 c1_analyze 的 one()：结局与暴露都不缺失
fo <- function(h) h == "CH3b" || isTRUE(est[hyp == h]$skip_by_event_count)         # CH3b 与原分析一样只用 Firth；按事件数跳过的假设原分析也只用 Firth
one <- function(h, y, firth_only) { i <- rows(y); r <- fit_hyp(X0[i, , drop = FALSE], cbind(x10 = DS$x10[i]), y[i], "x10", firth_only)
  data.table(hyp = h, method = r$method, fallback = isTRUE(r$fallback), fit_ok = isTRUE(r$ok), n = length(i), events = sum(y[i]),
             or = if (isTRUE(r$ok)) exp(r$b) else NA_real_, lo = if (isTRUE(r$ok)) exp(r$lo) else NA_real_, hi = if (isTRUE(r$ok)) exp(r$hi) else NA_real_, p = if (isTRUE(r$ok)) r$p else NA_real_) }
i1 <- which(!is.na(Y$O1)); c2 <- fit_ch2(X0[i1, , drop = FALSE], DS$i15[i1], DS$x10[i1], Y$O1[i1])
U <- rbind(one("CH1", Y$O1, fo("CH1")),
           data.table(hyp = "CH2", method = c2$method, fallback = isTRUE(c2$fallback), fit_ok = isTRUE(c2$ok), n = length(i1), events = sum(Y$O1[i1]),
                      or = if (isTRUE(c2$ok)) exp(c2$b) else NA_real_, lo = if (isTRUE(c2$ok)) exp(c2$lo) else NA_real_, hi = if (isTRUE(c2$ok)) exp(c2$hi) else NA_real_, p = if (isTRUE(c2$ok)) c2$p else NA_real_),
           one("CH3a", Y$O2, fo("CH3a")), one("CH3b", Y$O3, fo("CH3b")), one("O4", Y$O4, fo("O4")))
stopifnot(identical(U$n, est[match(U$hyp, hyp)]$n), identical(U$events, est[match(U$hyp, hyp)]$events))   # 与登记分析同一人群、同一事件数
U <- merge(U, est[, .(hyp, adj_set = set, adj_method = method, adj_or = or, adj_lo = lo, adj_hi = hi, adj_p = p)], by = "hyp", sort = FALSE)
fwrite(U, u28_out("U32_unadjusted.csv"))
# ---------- 4b ----------
los <- function(cohort, days, death) { s <- days[death == 0 & !is.na(days)]; q <- quantile(s, c(.5, .25, .75), names = FALSE, type = 7)
  data.table(cohort = cohort, n = length(days), survivors_with_stay = length(s), median = q[1], q1 = q[2], q3 = q[3], deaths = sum(death == 1, na.rm = TRUE),
             stay_missing_survivors = sum(death == 0 & is.na(days))) }
a <- r0_ids(); QR <- mover_quantities(a$LOG_ID)
v <- vdb_main(); QV <- vdb_quantities(v$ids$caseid)
L <- rbind(los("C", Q$stay_h / 24, Q$death), los("R0", QR$stay_h / 24, QR$death), los("VDB", QV$stay_d, QV$death))
stopifnot(L[cohort == "C"]$n == 1690, L[cohort == "R0"]$n == 730, L[cohort == "VDB"]$n == 1363)
fwrite(L, u28_out("U32_los.csv"))
u28_done("U32")
message("U32 4a/4b written")
