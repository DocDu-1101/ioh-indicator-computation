# ============================================================
# U16 的单元测试（冻结前最后改动；合成数据或已报告的 v1.1 结果，不读取任何结局）
#   E1 E4：MOVER D3 的 60 分钟换算四舍五入到 3 位小数 = 0.971 (0.908–1.027)，且这组数写在方案 v2.0 §0.2；30 分钟 = 同一底数的 3 次方（点估计与 CI 端点）
#   E2 报告措辞：节点不可估计用 "not estimable (the R0 knot algorithm could not give three distinct knots)"；E5 表注 "95% CI of the reference OR from the same 2,000 paired bootstrap resamples"
#   E3 E3 图的英文标签：横轴 "Minutes with MAP < 65 mmHg"，纵轴 "Difference in log OR, version − reference (relative to r = 15 min)"
#   I2 模块 I 条件 (ii) 只用两个队列都满足报告条件的组（方案 v2.0 §2c.3）：
#      (a) 某组在一个队列不满足报告条件 → 被排除；构造的例子排除前判为 heterogeneity、排除后不是；
#      (b) 只有一组合格 → not assessable；(c) 一个队列的交互模型失败 → not assessable；(d) 正好两组合格 → 顺序判定正常
#   I3 原 I1 的三种情况（不传报告条件时三组都合格）结论不变
#   P1 方案文件：protocol/U4_supplementary_protocol_v2.0.md 与 protocol/U10_protocol_v2_draft.md 从「# Supplementary analysis plan, version 2.0」那一行起逐字相同，且不含中文字符
# 待决定第 1–3 项的改动（作者确认，2026-10-13）：
#   S4 稳定性检查：再拟合出错时 stab_ok() 抛出错误、不计为稳定性失败；瞬时错误经 retry_call 重试后通过；持续错误 3 次后为 retry_fail
#   I4 小格子：small_cells() 的 <11、非事件 <11、互补隐藏、VitalDB 原样、单格；模块 I / H / §2.6 报告代码使用它；肝胆组的措辞
#   H3 模块 H 的 "replicated"：两个主要队列都 preferred 才是 replicated；任一队列模型失败 → not assessable
#   F1 模块 F：≥15 分钟模型与 E1 的夹心 SE 与 400 次配对 bootstrap 的稳健 SE（MAD）接近（比值 0.85–1.15；合成结局，方案的效应量 OR 1.10 与 §3.2 的 γ；SD 之比另报）
#   F2 模块 F：失败按版本计数——某版本一列为常数 → 线性与样条在该版本记 v11、其余版本不计；ψ 在全部版本记同一原因；运行错误 → 全部版本记运行错误
#   F3 performance()：§2.4 四类与 v1.1 三类各自相加为 1；MCSE 公式；NA 行不计入；按 (version, r, c) 分组
#   F4 真值：κ 的 MCSE（delta 法）与展开式一致；ψ 与 E1 的 MCSE 上界 = 各起点 SE 的平均 + 参照 SE
#   F5 cross_scenario()：false reassurance（ρ、κ、E1）与 false alarm 的筛选与合并比例
#   F6 bootstrap 验证：结局与正式运行的同一重复相同；同一输入两次结果逐位相同；只允许情形 2、6；bootval_summary 的覆盖率
# 输出：output_safe/U9_tables/U16_tests.txt
# ============================================================
source("config.R"); source("U_vitaldb_prep.R"); source("U_retry.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U11_gamma.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
Sys.setenv(U11E_LIB_ONLY = "1"); EE <- new.env(); sys.source("U11_moduleE.R", envir = EE); Sys.unsetenv("U11E_LIB_ONLY")
Sys.setenv(U13I_LIB_ONLY = "1"); EI <- new.env(); sys.source("U12_moduleI.R", envir = EI); Sys.unsetenv("U13I_LIB_ONLY")
pr <- paste(readLines("protocol/U10_protocol_v2_draft.md", encoding = "UTF-8"), collapse = "\n")
# ---------- E ----------
E4 <- EE$e4_table(); d3 <- E4[队列 == "MOVER" & 版本 == "D3"]
s60 <- sprintf("%.3f (%.3f–%.3f)", d3$r60, d3$r60_lo, d3$r60_hi)
ok30 <- max(abs(c(d3$r30, d3$r30_lo, d3$r30_hi) - exp(3 * c(d3$lr10_pt, d3$lr10_lo, d3$lr10_hi)))) < 1e-12
rec("E1", "E4：MOVER D3 60 分钟换算 = 0.971 (0.908–1.027)（方案 §0.2 已写），30 分钟 = 同一底数的 3 次方",
    s60 == "0.971 (0.908–1.027)" && grepl("For MOVER D3 this is 0.971 (0.908–1.027)", pr, fixed = TRUE) && ok30, s60)
src <- paste(readLines("U15_moduleE_full.R", encoding = "UTF-8"), collapse = "\n")
rec("E2", "报告措辞：节点不可估计与 E5 表注", grepl("not estimable (the R0 knot algorithm could not give three distinct knots)", src, fixed = TRUE) &&
      grepl("95% CI of the reference OR from the same 2,000 paired bootstrap resamples", src, fixed = TRUE) && !grepl("节点重合）\"", src, fixed = TRUE))
rec("E3", "E3 图的英文标签", grepl('xlab = "Minutes with MAP < 65 mmHg"', src, fixed = TRUE) && grepl('ylab = "Difference in log OR, version − reference (relative to r = 15 min)"', src, fixed = TRUE))
# ---------- I ----------
A <- c(结直肠 = 0.10, 胃 = 0.30, 胰腺 = 0.05); B <- c(结直肠 = 0.01, 胃 = 0.20, 胰腺 = 0.02)
all_ok <- c(结直肠 = TRUE, 胃 = TRUE, 胰腺 = TRUE); no_gastric <- c(结直肠 = TRUE, 胃 = FALSE, 胰腺 = TRUE)
h_before <- EI$het_decision(A, B, 0.01, all_ok, all_ok); h_after <- EI$het_decision(A, B, 0.01, all_ok, no_gastric)
okA <- h_before$label == "heterogeneity" && h_after$label == "no consistent heterogeneity" && identical(h_after$groups, c("结直肠", "胰腺")) && isFALSE(h_after$ii)
only_one <- c(结直肠 = TRUE, 胃 = FALSE, 胰腺 = FALSE); h_one <- EI$het_decision(A, B, 0.01, all_ok, only_one)
okB <- h_one$label == "no consistent heterogeneity (not assessable)" && is.na(h_one$ii) && identical(h_one$groups, "结直肠")
h_fail <- EI$het_decision(A, B, 0.01, all_ok, all_ok, fit_ok = FALSE); okC <- h_fail$label == "no consistent heterogeneity (not assessable)" && is.na(h_fail$ii)
B2 <- c(结直肠 = 0.15, 胃 = 0.20, 胰腺 = 0.02); h_two <- EI$het_decision(A, B2, 0.01, all_ok, no_gastric); h_two_p <- EI$het_decision(A, B2, 0.30, all_ok, no_gastric)
okD <- h_two$label == "heterogeneity" && h_two$gmax == "结直肠" && h_two$gmin == "胰腺" && isTRUE(h_two$ii) && h_two_p$label == "no consistent heterogeneity"
rec("I2", "模块 I 条件 (ii) 只用合格组：(a) 排除不合格组改变结论；(b) 只有一组合格 → not assessable；(c) 模型失败 → not assessable；(d) 正好两组合格时判定正常",
    okA && okB && okC && okD, sprintf("(a) %s → %s；(b) %s；(c) %s；(d) %s", h_before$label, h_after$label, h_one$label, h_fail$label, h_two$label))
A1 <- c(结直肠 = 0.10, 胃 = 0.30, 胰腺 = 0.05, 食管 = 0.9); Bs <- c(结直肠 = 0.08, 胃 = 0.20, 胰腺 = 0.02); Br <- c(结直肠 = 0.08, 胃 = 0.01, 胰腺 = 0.20)
rec("I3", "原 I1 的三种情况（不传报告条件）结论不变", EI$het_decision(A1, Bs, 0.01)$label == "heterogeneity" && EI$het_decision(A1, Br, 0.01)$label == "no consistent heterogeneity" &&
      EI$het_decision(A1, Bs, 0.20)$label == "no consistent heterogeneity")
# ---------- 方案文件 ----------
a <- readLines("protocol/U10_protocol_v2_draft.md", encoding = "UTF-8"); b <- readLines("protocol/U4_supplementary_protocol_v2.0.md", encoding = "UTF-8")
i0 <- which(startsWith(a, "# Supplementary analysis plan, version 2.0"))
same <- length(i0) == 1 && identical(a[i0:length(a)], b); cjk <- sum(grepl("[一-鿿　-〿＀-￯]", b))
rec("P1", "方案文件：英文登记稿与第 8 稿从「# Supplementary analysis plan, version 2.0」起逐字相同，且不含中文字符", same && cjk == 0,
    sprintf("起始行 %s；行数 %d / %d；含中文字符的行 %d", paste(i0, collapse = ","), if (length(i0) == 1) length(a) - i0 + 1 else NA, length(b), cjk))
# ================= 待决定第 1–3 项的改动 =================
# ---------- S4 稳定性检查的错误处理 ----------
set.seed(20261601); n <- 300; x <- rnorm(n); y0 <- rbinom(n, 1, plogis(0.3 * x)); X0 <- cbind(1, x); f0 <- glm.fit(X0, y0, family = binomial())
b_stab <- STAB$n_fail_stab
errA <- tryCatch({ stab_ok(X0, y0, c(f0$coefficients, 0), 2); "无错误" }, error = function(e) "报错")             # 起点长度不对 → 再拟合报错
okA <- errA == "报错" && STAB$n_fail_stab == b_stab
calls <- 0L; e2 <- new.env(parent = globalenv()); e2$glm.fit <- function(...) { calls <<- calls + 1L; if (calls == 1L) stop("模拟的瞬时错误"); stats::glm.fit(...) }
s2 <- stab_ok; environment(s2) <- e2; rt0 <- RETRY_STATS$retries
resB <- retry_call(s2, X0, y0, f0$coefficients, 2); okB <- isTRUE(resB) && RETRY_STATS$retries == rt0 + 1L && STAB$n_fail_stab == b_stab
e3 <- new.env(parent = globalenv()); e3$glm.fit <- function(...) stop("持续错误"); s3 <- stab_ok; environment(s3) <- e3
resC <- retry_call(s3, X0, y0, f0$coefficients, 2); okC <- is_retry_fail(resC) && STAB$n_fail_stab == b_stab
srcS <- paste(deparse(stab_ok), collapse = "\n")
rec("S4", "稳定性检查：再拟合出错 → 抛出错误、不计稳定性失败；瞬时错误重试后通过；持续错误 → retry_fail",
    okA && okB && okC && !grepl("tryCatch", srcS, fixed = TRUE), sprintf("直接调用 %s；瞬时错误 %s；持续错误 %s", errA, isTRUE(resB), is_retry_fail(resC)))
# ---------- I4 小格子 ----------
c1 <- small_cells(c(100, 40, 9), n = c(429, 184, 53)); c2 <- small_cells(c(100, 40, 12), n = c(429, 184, 14)); c3 <- small_cells(c(100, 5, 9), n = c(429, 184, 53))
c4 <- small_cells(c(100, 5, 9), n = c(429, 184, 53), mover = FALSE); c5 <- c(small_cells(183, 730), small_cells(8, 730), small_cells(725, 730)); c6 <- small_cells(c(429, 184, 53, 50, 14))
okI <- identical(c1, c("100", "隐藏", "<11")) && identical(c2, c("100", "隐藏", "隐藏")) && identical(c3, c("100", "<11", "<11")) && identical(c4, c("100", "5", "9")) &&
  identical(c5, c("183", "<11", "隐藏")) && identical(c6, c("429", "184", "53", "50", "14"))
srcI <- paste(readLines("U12_moduleI.R", encoding = "UTF-8"), collapse = "\n"); srcH <- paste(readLines("U12_moduleH.R", encoding = "UTF-8"), collapse = "\n")
srcSe <- paste(readLines("U13_sensitivity.R", encoding = "UTF-8"), collapse = "\n")
okI2 <- grepl("small_cells(事件, n, mover = mv)", srcI, fixed = TRUE) && grepl("not reported separately (no interaction term)", srcI, fixed = TRUE) &&
  grepl("small_cells(r$ev, r$n", srcH, fixed = TRUE) && grepl("small_cells(e, nn", srcSe, fixed = TRUE)
rec("I4", "小格子：<11、非事件 <11、互补隐藏、VitalDB 原样、单格；模块 I / H / §2.6 报告使用；肝胆组措辞", okI && okI2,
    paste(c(paste(c1, collapse = "/"), paste(c2, collapse = "/"), paste(c3, collapse = "/"), paste(c5, collapse = "/")), collapse = "；"))
# ---------- H3 replicated ----------
hh <- c("H2", "H5", "H7")
r1 <- h_replicated(list(c(H2 = TRUE, H5 = TRUE, H7 = FALSE), c(H2 = TRUE, H5 = FALSE, H7 = TRUE)), hh); r2 <- h_replicated(list(NULL, c(H2 = TRUE, H5 = TRUE, H7 = TRUE)), hh)
rec("H3", "模块 H：两个主要队列都 preferred 才是 replicated；模型失败 → not assessable",
    identical(r1, c("replicated", "not replicated", "not replicated")) && all(r2 == "not assessable（模型失败）") && grepl("h_replicated(pref, hh)", srcH, fixed = TRUE), paste(r1, collapse = "/"))
# ---------- F 模块 F ----------
Sys.setenv(U13F_LIB_ONLY = "1"); EF <- new.env(); sys.source("U13_T5_run.R", envir = EF); Sys.unsetenv("U13F_LIB_ONLY")
P1 <- load_P("P1"); G <- gamma_for(colnames(P1$Z)); eta <- drop(P1$Z %*% G); cm <- comp_vec(P1, "M1")
al <- alpha_for(eta + log(1.10) * cm); pr <- plogis(al + eta + log(1.10) * cm); y <- gen_y(pr, 20261611)   # 合成结局：方案的效应量（每 10 分钟 OR 1.10）与 §3.2 的 γ
e <- estimate_rho(P1, y); sp <- spline_contrasts(P1, y)
set.seed(20261612); nP <- nrow(P1$d); B <- 400; ix <- matrix(sample.int(nP, nP * B, replace = TRUE), nP, B)
BT <- lapply(seq_len(B), function(b) { r <- estimate_rho(P1, y, rows = ix[, b], sandwich = FALSE); s <- spline_contrasts(P1, y, rows = ix[, b], sandwich = FALSE)
  list(psi = if (is.null(r)) NULL else r[, .(version, v = log_psi_ratio)],
       e1 = if (is.null(s)) NULL else merge(s[version != "ref"], s[version == "ref", .(r, c, lr = lor)], by = c("r", "c"))[, .(version, r, c, v = lor - lr)]) })
bp <- rbindlist(lapply(BT, `[[`, "psi"))[, .(bse = mad(v, na.rm = TRUE), bsd = sd(v, na.rm = TRUE)), by = version]; be <- rbindlist(lapply(BT, `[[`, "e1"))[, .(bse = mad(v), bsd = sd(v)), by = .(version, r, c)]   # 稳健的 bootstrap SE（MAD）；SD 另报
cp <- merge(e[, .(version, se_psi)], bp, by = "version")[, `:=`(ratio = se_psi / bse, ratio_sd = se_psi / bsd)]; ce <- merge(sp[version != "ref", .(version, r, c, se_e1)], be, by = c("version", "r", "c"))[, `:=`(ratio = se_e1 / bse, ratio_sd = se_e1 / bsd)]
rec("F1", "模块 F：≥15 分钟模型与 E1 的夹心 SE 与 400 次配对 bootstrap 的稳健 SE（MAD）接近（比值 0.85–1.15；OR 1.10）",
    nrow(cp) == 4 && nrow(ce) == 24 && all(cp$ratio >= 0.85 & cp$ratio <= 1.15) && all(ce$ratio >= 0.85 & ce$ratio <= 1.15),
    sprintf("对 MAD：ψ %.3f–%.3f，E1 %.3f–%.3f；对 SD：ψ %.3f–%.3f，E1 %.3f–%.3f", min(cp$ratio), max(cp$ratio), min(ce$ratio), max(ce$ratio),
            min(cp$ratio_sd), max(cp$ratio_sd), min(ce$ratio_sd), max(ce$ratio_sd)))
Pf <- P1; Pf$d <- copy(P1$d); v3 <- Pf$fams$D3[2]; set(Pf$d, j = v3, value = 0)                     # 故障注入：D3 的一个起点暴露为常数 → 暴露系数 NA
rr <- EF$rep_estimates(Pf, y, seq_len(nrow(Pf$d)), 1L); fv <- EF$fail_by_version(list(rr), Pf)
rr2 <- EF$rep_estimates(P1, y[-1], seq_len(nrow(P1$d)), 2L); fv2 <- EF$fail_by_version(list(rr2), P1)   # 故障注入：结局长度不对 → 运行错误
okF2 <- rr$fail_lin && rr$reason_lin == "v11" && identical(names(rr$fail_cols_lin), v3) && fv[方法 == "lin" & version == "D3"]$v11 == 1 && all(fv[方法 == "lin" & version != "D3"]$失败 == 0) &&
  all(fv[方法 == "bin"]$v11 == 1) && fv[方法 == "sp" & version == "D3"]$v11 == 1 && all(fv[方法 == "sp" & version != "D3"]$失败 == 0) &&
  rr2$reason_lin == "error" && rr2$reason_sp == "error" && all(fv2$运行错误 == 1)
rec("F2", "模块 F：失败按版本计数（常数列 → 只在该版本记 v11；ψ 全部版本同一原因；运行错误 → 全部版本）", okF2,
    sprintf("线性失败列 %s（%s）；运行错误：线性 %s、样条 %s", paste(names(rr$fail_cols_lin), collapse = ","), paste(rr$fail_cols_lin, collapse = ","), rr2$reason_lin, rr2$reason_sp))
set.seed(20261614); est <- data.table(version = "D1", log_rho = rnorm(200, 0.01, 0.02), se = 0.02); est <- rbind(est, data.table(version = "D1", log_rho = 0.01, se = NA_real_))
pf <- performance(est, data.table(version = "D1", log_rho = 0)); cv <- pf$coverage
est2 <- rbind(copy(est)[, `:=`(r = 15, c = 60)], copy(est)[, `:=`(r = 15, c = 30)])[!is.na(se)]
pf2 <- performance(est2, data.table(version = "D1", r = 15, c = c(60, 30), log_rho = 0), by = c("version", "r", "c"))
okF3 <- pf$n_rep == 200 && abs(pf$p_equivalent + pf$p_diff_within + pf$p_diff_important + pf$p_inconclusive - 1) < 1e-12 &&
  abs(pf$p_changed + pf$p_negligible + pf$p_uncertain - 1) < 1e-12 && abs(pf$coverage_mcse - sqrt(cv * (1 - cv) / 200)) < 1e-15 &&
  abs(pf$emp_se_mcse - pf$emp_se / sqrt(2 * 199)) < 1e-15 && nrow(pf2) == 2 && all(pf2$n_rep == 200)
rec("F3", "performance()：四类与三类各自相加为 1；MCSE 公式；NA 行不计入；按 (version, r, c) 分组", okF3,
    sprintf("n = %d；四类 %.3f/%.3f/%.3f/%.3f", pf$n_rep, pf$p_equivalent, pf$p_diff_within, pf$p_diff_important, pf$p_inconclusive))
TD <- file.path(LOCAL_DIR, "U16_test_tmp"); unlink(TD, recursive = TRUE); dir.create(TD, recursive = TRUE); ST <- truth_steps_list(P1)
for (i in seq_len(nrow(ST))) truth_step(P1, pr, 10, 20261613, ST$kind[i], ST$col[i], TD, "T")
A <- truth_assemble(P1, TD, "T"); rd <- function(k, v) readRDS(file.path(TD, sprintf("T_truth_%s_%s.rds", k, v)))
vs <- P1$fams$D3; th <- vapply(c(P1$ref, vs), function(v) rd("lin", v)$theta, numeric(1)); ph <- lapply(c(P1$ref, vs), function(v) rd("lin", v)$phi)
pv <- Reduce(`+`, ph[-1]) / length(vs); pr0 <- ph[[1]]; k <- mean(th[-1]) / th[1]
mc_exp <- sqrt(sum(pv^2) - 2 * k * sum(pv * pr0) + k^2 * sum(pr0^2)) / abs(th[1])                 # 展开式
bnd <- mean(vapply(vs, function(v) rd("bin", v)$se, numeric(1))) + rd("bin", P1$ref)$se
e1b <- rowMeans(do.call(cbind, lapply(vs, function(v) rd("spl", v)$se))) + rd("spl", P1$ref)$se
okF4 <- abs(A$truth[version == "D3"]$kappa_mcse - mc_exp) / mc_exp < 1e-10 && abs(A$truth[version == "D3"]$psi_mcse_bound - bnd) < 1e-12 &&
  max(abs(A$spline_truth[version == "D3"]$e1_mcse_bound - e1b)) < 1e-12 && all(is.finite(A$truth$kappa_mcse)) && all(A$truth$psi_mcse_bound > 0)
rec("F4", "真值：κ 的 MCSE（delta 法）与展开式一致；ψ、E1 的 MCSE 上界", okF4,
    sprintf("D3：κ MCSE %.2e（展开式 %.2e）；ψ 上界 %.2e", A$truth[version == "D3"]$kappa_mcse, mc_exp, A$truth[version == "D3"]$psi_mcse_bound))
mk <- function(i, tr, pn, pc, kap, e1t, e1n) list(scen = data.table(idx = i, pop = "P1", mech = "M1", or = 1.10, gamma0 = FALSE),
  perf = data.table(version = c("D1", "D3"), n_rep = 100L, true_rho = tr, p_negligible = pn, p_negligible_mcse = 0, p_changed = pc, p_changed_mcse = 0),
  truth = data.table(version = c("D1", "D3"), kappa = kap), perf_e1 = data.table(version = c("D1", "D3"), r = 15, c = 60, n_rep = 100L, true_rho = e1t, p_negligible = e1n, p_negligible_mcse = 0),
  lambda_err = data.table(version = c("D1", "D3"), abs_err = c(0.01, 0.02)))
CS <- EF$cross_scenario(list(mk(1, c(0.90, 1.005), c(0.2, 0.9), c(0.1, 0.05), c(0.80, 1.00), c(0.90, 1.00), c(0.3, 0.8)), mk(2, c(1.20, 0.97), c(0.4, 0.6), c(0.5, 0.2), c(1.20, 0.95), c(1.10, 0.97), c(0.1, 0.7))))
okF5 <- CS$false_reassurance_rho$pooled$行数 == 2 && abs(CS$false_reassurance_rho$pooled$比例 - 0.3) < 1e-12 && CS$false_alarm$pooled$行数 == 1 &&
  abs(CS$false_alarm$pooled$比例 - 0.05) < 1e-12 && CS$false_reassurance_kappa$pooled$行数 == 2 && abs(CS$false_reassurance_kappa$pooled$比例 - 0.3) < 1e-12 &&
  CS$false_reassurance_e1_c60$pooled$行数 == 2 && abs(CS$false_reassurance_e1_c60$pooled$比例 - 0.2) < 1e-12 && nrow(CS$lambda) == 4
rec("F5", "cross_scenario()：false reassurance（ρ、κ、E1）与 false alarm 的筛选与合并比例", okF5,
    sprintf("ρ %.2f；κ %.2f；E1 %.2f；false alarm %.2f", CS$false_reassurance_rho$pooled$比例, CS$false_reassurance_kappa$pooled$比例, CS$false_reassurance_e1_c60$pooled$比例, CS$false_alarm$pooled$比例))
sc2 <- EF$SCEN[2]; S2 <- list(prob = pr)
o1 <- EF$one_rep(sc2, P1, S2, 3L); EF$default_rng(); b1 <- EF$boot_rep(sc2, P1, S2, 3L, B = 20); EF$default_rng(); b2 <- EF$boot_rep(sc2, P1, S2, 3L, B = 20); EF$default_rng()
blk <- tryCatch({ EF$run_bootval_chunk(3L, 1, 1, TD); "未拦截" }, error = function(e) "拦截")
dv <- file.path(TD, "bv"); dir.create(dv); saveRDS(list(truth = A$truth), file.path(dv, "S02_setup.rds")); saveRDS(list(reps = list(b1)), file.path(dv, "S02_boot_0003-0003.rds"))
bs <- EF$bootval_summary(2L, dv)
rt <- function(x) unserialize(serialize(x, NULL))                                    # 去掉 data.table 的内存指针属性后再比较
okF6 <- identical(o1$est$log_rho, b1$est$log_rho) && identical(rt(b1), rt(b2)) && blk == "拦截" && nrow(bs) == 4 && all(bs$cover_boot %in% c(0, 1)) && all(bs$min_boot_ok <= 20)
rec("F6", "bootstrap 验证：结局同正式运行；两次逐位相同；只允许情形 2、6；汇总表", okF6, sprintf("bootstrap 成功 %d / 20；%s", min(bs$min_boot_ok), blk))
unlink(TD, recursive = TRUE)
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U16 单元测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)), file.path(U9_DIR, "U16_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
