# ============================================================
# 方案 v2 草稿模块 F 开发版的单元测试与故障注入测试（模拟结局；不读取真实结局）
#   T1 M0 的真值 ρ = 1：各版本 |log ρ 真值| ≤ 3 × 真值的蒙特卡洛 SE，且 < 0.02
#   T2 M1 的校准能重现 OR 1.10：用叠加 100 份（种子 A）校准 β，在另一组叠加 200 份（种子 B）上参照工作模型的 OR 与 1.10 之差 ≤ 3 × MCSE
#   T3 夹心方差与 500 次配对 bootstrap 在同一数据集上接近：各版本 SE 之比在 0.85–1.15 内
#   T4 成分的内部一致性：短发作 + 长发作 ≤ 总分钟数；前 30 分钟 ≤ min(总分钟数, 30)；总分钟数 = 模块 A 参照指标
#   F1 故障注入：协变量读取中混入结局列（primary）必须被拦截；F2 校准的故障注入：目标改为 1.20 时，T2 的检查必须报不一致
# 输出：output_safe/U9_tables/U10_T5_tests.txt
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R")
P <- load_P("P1")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
# T1
cal0 <- calibrate_beta(P, "M0"); tr0 <- truth_stack(P, plogis(cal0$alpha + 0 * comp_vec(P, "M0")), K = 200, seed = 20261301)
rec("T1", "M0 的真值 ρ = 1", all(abs(tr0$log_rho) <= 3 * tr0$truth_mcse & abs(tr0$log_rho) < 0.02),
    sprintf("最大 |log ρ| = %.4f；对应 3×MCSE = %.4f", max(abs(tr0$log_rho)), 3 * tr0$truth_mcse[which.max(abs(tr0$log_rho))]))
# T2
cal1 <- calibrate_beta(P, "M1", K = 100, seed = 20261302)
check_or <- function(cal, target) { pr <- plogis(cal$alpha + cal$beta * comp_vec(P, "M1"))
  set.seed(20261303); n <- nrow(P$d); K <- 200; Y <- rbinom(n * K, 1, rep(pr, K)); X <- design(P, P$ref)[rep(seq_len(n), K), , drop = FALSE]
  f <- fitw(X, Y); th <- unname(f$coef[ncol(X)]); W <- f$mu * (1 - f$mu); se <- sqrt(solve(crossprod(X, X * W))[ncol(X), ncol(X)])
  list(ok = abs(th - log(target)) <= 3 * se, or = exp(th), se = se) }
c2 <- check_or(cal1, 1.10)
rec("T2", "M1 的校准能重现 OR 1.10（独立的叠加数据上核对）", c2$ok, sprintf("β = %.4f；独立叠加数据上 OR = %.4f（log 尺度 SE %.4f）", cal1$beta, c2$or, c2$se))
# F2：校准目标改为 1.20，再按 1.10 核对，必须报不一致
calx <- calibrate_beta(P, "M1", target_or = 1.20, K = 100, seed = 20261302)
rec("F2", "故障注入：校准目标改为 1.20 后按 1.10 核对，必须报不一致", !check_or(calx, 1.10)$ok, sprintf("OR = %.4f", check_or(calx, 1.10)$or))
# T3
pr1 <- plogis(cal1$alpha + cal1$beta * comp_vec(P, "M1")); y <- gen_y(pr1, 20261304)
e <- estimate_rho(P, y)
set.seed(20261305); n <- nrow(P$d); idx <- matrix(sample.int(n, n * 500, replace = TRUE), n, 500)
bt <- rbindlist(lapply(seq_len(500), function(b) { r <- estimate_rho(P, y, rows = idx[, b], sandwich = FALSE); if (is.null(r)) NULL else r[, .(version, log_rho, b = b)] }))
cmp <- merge(e[, .(version, se)], bt[, .(boot_se = sd(log_rho), n_ok = .N), by = version], by = "version")
cmp[, ratio := se / boot_se]
rec("T3", "夹心 SE 与 500 次配对 bootstrap SE 接近（比值 0.85–1.15）", all(cmp$ratio >= 0.85 & cmp$ratio <= 1.15),
    paste(sprintf("%s %.3f", cmp$version, cmp$ratio), collapse = "；"))
# T4
met <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))$metrics[version == "R1" & phase == 0]
d <- P$d
rec("T4", "成分的内部一致性", all(d$short + d$long <= d$total + 1e-9) && all(d$early <= pmin(d$total, 30) + 1e-9) &&
    same_num(d$total, met[match(d$LOG_ID, LOG_ID)]$min_below, 1e-9))
# F1
blocked <- tryCatch({ assert_no_outcome(c("LOG_ID", "age", "primary"), OUTCOME_COLS_ANALYSIS); FALSE }, error = function(e) TRUE)
rec("F1", "故障注入：协变量读取中混入结局列 primary，必须被拦截", blocked)
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("模块 F 开发版单元测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)),
           file.path(U9_DIR, "U10_T5_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
