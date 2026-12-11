# ============================================================
# 方案 v2 第 3 稿模块 H（§2b）：哪种低血压指标拟合最好——代码（2026-10-12，登记之前；只在置换结局或模拟结局下运行）
# 人群与指标：主要 A-MOVER（320）、A-VitalDB（738），H1–H8，模块 A 协变量模型；次要 MOVER R0 队列（730）、VitalDB 主要人群（1,326），H1–H5，各自全模型
# 每个指标单独以线性项进入模型，按该人群的 IQR 标准化（IQR = 0 时改按每 10 单位并标记）；结局为该人群的主要结局（住院延长或死亡）
# 报告：每 IQR 的 OR（95% CI）；ΔAIC = AIC_k − AIC_H1；c 统计量及其 bootstrap 百分位 CI；bootstrap 中「AIC 最低」的比例；
#       似然比检验：H1 模型加入指标 k，以及指标 k 模型加入 H1
# 判读（§2b.4）：与最佳指标的 AIC 差 ≤ 2 → 无法区分；「preferred」= AIC 比 H1 低 ≥ 4 且在 ≥ 70% 的 bootstrap 中 AIC 最低；两个主要队列都成立才算「重复」
# 运行模式（U12_MODE；结局保护见 U12_lib.R::u12_mode）：
#   permuted（默认）：真实结局在患者间整体置换，全部数值打码，只报告能否运行与 bootstrap 失败比例 → output_safe/U12_moduleH_dryrun.md
#   simulated：不读取真实结局；结局按 §3.2 的 γ（合并症取 0，见 U12_lib.R::gamma_sim）+ H1 的 OR 1.10 / 10 分钟生成，边际风险 0.25；
#              U12H_NSIM 次（默认 50），每次 bootstrap U12H_NBOOT_SIM 次（默认 200）→ output_safe/U12_moduleH_simcheck.md
#   real：须 U_REAL_OUTCOME=YES_AFTER_OSF_V2（方案 v2 登记之后），bootstrap 2,000 次 → output_safe/U12_moduleH_results.md
# 种子：bootstrap 20261009；置换 20261011；模拟结局 20261601 + 人群序号 × 1000 + 模拟序号
# U16 改动（待决定第 1–3 项，作者确认）：全样本拟合与 LR 检验的拟合经 retry_call（运行错误重试，3 次都失败记为运行错误）；报告中 MOVER 人群的事件数按 <11 规则保护；
#   bootstrap 失败 > 5% 标为「不稳定」（同模块 E）；增加两个主要队列的 "replicated" 判定（§2b.4）。只改错误处理与报告，不改任何估计
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R"); source("U9b_lib.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
MODE <- u12_mode()                                                               # real 且口令不对 → 在读取任何数据之前停止
OUTH <- Sys.getenv("U12H_OUT", "U12_moduleH")                                    # U15：输出文件名前缀（默认同 U12）
NBOOT <- as.integer(Sys.getenv("U12H_NBOOT", "2000")); NSIM <- as.integer(Sys.getenv("U12H_NSIM", "50")); NBOOT_SIM <- as.integer(Sys.getenv("U12H_NBOOT_SIM", "200"))
SEED_BOOT <- 20261009; SEED_PERM <- 20261011; SEED_SIM <- 20261601
PSPEC <- list(`A-MOVER` = list(load = function(o) pop_A("P1", o), covs = COV_A, h = H_ALL, primary = TRUE),
              `A-VitalDB` = list(load = function(o) pop_A("P2", o), covs = COV_A, h = H_ALL, primary = TRUE),
              `MOVER R0 队列` = list(load = function(o) pop_R0(o), covs = COV_FULL, h = H_RES, primary = FALSE),
              `VitalDB 主要人群` = list(load = function(o) pop_VDB(o), covs = COV_FULL, h = H_RES, primary = FALSE))

# ---------- 一个数据集上的全部估计 ----------
h_fit_all <- function(Z, Xh, y, rows = seq_len(nrow(Z))) {
  lapply(colnames(Xh), function(h) fit_glm(cbind(Z[rows, , drop = FALSE], Xh[rows, h]), y[rows]))
}
h_analysis <- function(d, y, covs, hs, nboot, seed) {
  Z <- zmat(d, covs); sc <- lapply(setNames(hs, hs), function(h) h_scale(d[[h]]))
  Xh <- sapply(hs, function(h) d[[h]] / sc[[h]]$s); colnames(Xh) <- hs
  b0 <- stab_snapshot(); F <- retry_call(h_fit_all, Z, Xh, y); if (is_retry_fail(F)) return(list(ok = FALSE, reason = "error"))   # U16：运行错误交给重试
  F <- setNames(F, hs); if (any(vapply(F, is.null, logical(1)))) return(list(ok = FALSE, reason = stab_reason(b0)))   # U15：失败原因
  est <- rbindlist(lapply(hs, function(h) { f <- F[[h]]; X <- cbind(Z, Xh[, h]); W <- f$mu * (1 - f$mu)
    se <- sqrt(solve(crossprod(X, X * W))[ncol(X), ncol(X)]); b <- f$coef[ncol(X)]
    data.table(指标 = h, 标准化 = sc[[h]]$note, 单位 = sc[[h]]$s, logOR = b, se = se, AIC = f$aic, c = cstat(f$mu, y)) }))
  est[, dAIC := AIC - AIC[指标 == "H1"]]
  # 似然比检验：H1 + k 对 H1（加入 k），以及 H1 + k 对 k（加入 H1）
  lr <- rbindlist(lapply(setdiff(hs, "H1"), function(h) { f2 <- retry_call(fit_glm, cbind(Z, Xh[, "H1"], Xh[, h]), y, n_expo = 2); if (is_retry_fail(f2)) f2 <- NULL   # U16
    if (is.null(f2)) return(data.table(指标 = h, LR_add_k = NA_real_, p_add_k = NA_real_, LR_add_H1 = NA_real_, p_add_H1 = NA_real_))
    a <- F[["H1"]]$dev - f2$dev; b <- F[[h]]$dev - f2$dev
    data.table(指标 = h, LR_add_k = a, p_add_k = pchisq(a, 1, lower.tail = FALSE), LR_add_H1 = b, p_add_H1 = pchisq(b, 1, lower.tail = FALSE)) }))
  est <- merge(est, lr, by = "指标", all.x = TRUE)
  # bootstrap（指标的标准化单位固定为全样本的 IQR）
  set.seed(seed); n <- nrow(d); idx <- matrix(sample.int(n, n * nboot, replace = TRUE), n, nboot)
  BT <- lapply(seq_len(nboot), function(b) { b0 <- stab_snapshot(); r <- retry_call(h_fit_all, Z, Xh, y, idx[, b])
    if (is_retry_fail(r) || any(vapply(r, is.null, logical(1)))) return(list(fail = TRUE, reason = if (is_retry_fail(r)) "error" else stab_reason(b0)))   # U15：失败原因
    list(fail = FALSE, aic = vapply(r, `[[`, numeric(1), "aic"), c = vapply(seq_along(r), function(j) cstat(r[[j]]$mu, y[idx[, b]]), numeric(1))) })
  ok <- !vapply(BT, `[[`, logical(1), "fail"); rs <- vapply(BT, function(x) if (x$fail) x$reason else "none", character(1))
  A <- do.call(rbind, lapply(BT[ok], `[[`, "aic")); C <- do.call(rbind, lapply(BT[ok], `[[`, "c"))
  low <- table(factor(hs[apply(A, 1, which.min)], levels = hs)) / nrow(A)
  est[, p_lowest := as.numeric(low[指标])]
  est[, `:=`(c_lo = apply(C, 2, quantile, .025)[match(指标, hs)], c_hi = apply(C, 2, quantile, .975)[match(指标, hs)])]
  best <- min(est$AIC)
  est[, `:=`(无法区分 = AIC - best <= 2, preferred = (指标 != "H1") & (AIC <= AIC[指标 == "H1"] - 4) & (p_lowest >= 0.70))]
  est <- est[order(match(指标, hs))]
  list(ok = TRUE, est = est, fail = mean(!ok), fail_stab = sum(rs == "stab"), fail_v11 = sum(rs == "v11"), nboot = nboot, n = n, ev = sum(y))
}

# ================= 运行 =================
f2 <- function(x) formatC(x, format = "f", digits = 2); f3 <- function(x) formatC(x, format = "f", digits = 3)
if (MODE %in% c("permuted", "real")) {
  RES <- lapply(names(PSPEC), function(nm) { S <- PSPEC[[nm]]; d <- S$load(TRUE); y <- d$primary
    if (MODE == "permuted") { set.seed(SEED_PERM); y <- y[sample.int(length(y))] }      # 结局在患者间整体置换
    r <- h_analysis(d, y, S$covs, S$h, NBOOT, SEED_BOOT); r$pop <- nm; r$h <- S$h; r })
  u14_save(RES, "moduleH_results")                                                # U14：双次运行时另存全精度结果（本地）
  mask <- MODE == "permuted"; m <- function(x) if (mask) "▪" else x
  rows <- rbindlist(lapply(RES, function(r) data.table(人群 = r$pop, 例数 = r$n %||% NA_integer_, 事件 = m(if (is.null(r$ev)) "—" else small_cells(r$ev, r$n, mover = grepl("MOVER", r$pop))),   # U16：<11 保护
    指标 = paste(r$h, collapse = "、"),
    全样本拟合 = if (r$ok) "全部成功" else if (identical(r$reason, "stab")) "有失败（仅因稳定性检查）" else if (identical(r$reason, "error")) "失败（运行错误，重试 3 次）" else "有失败",
    bootstrap次数 = r$nboot %||% NA_integer_, bootstrap失败比例 = if (r$ok) sprintf("%.1f%%", 100 * r$fail) else "—", 其中仅因稳定性检查 = if (r$ok) r$fail_stab else NA_integer_,
    不稳定 = if (r$ok) (if (r$fail > 0.05) "是（失败 > 5%）" else "否") else "—")))                                   # U16：与模块 E 相同的 5% 规则
  md <- c(if (mask) "# U12 模块 H：置换结局试跑（全部估计值打码）" else "# U12 模块 H：结果（真实结局）", "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U12_moduleH.R`（U12_MODE=", MODE, "）　　bootstrap ", NBOOT, " 次（种子 20261009）"), "",
    if (mask) "**模式：置换结局**（真实结局在患者间整体随机置换；所有估计值都没有意义，已打码，事件数也打码）。目的只是确认代码在四个人群、全部指标上能运行，并记录 bootstrap 失败比例。" else "", "",
    mdt(rows), "")
  for (r in RES) if (r$ok) md <- c(md, paste0("## ", r$pop), "",
    mdt(r$est[, .(指标, 名称 = H_LAB[指标], 标准化 = paste0(标准化, "（", f2(单位), "）"), `OR（每 IQR）` = m(sprintf("%s (%s–%s)", f2(exp(logOR)), f2(exp(logOR - 1.96 * se)), f2(exp(logOR + 1.96 * se)))),
                  ΔAIC = m(f2(dAIC)), c统计量 = m(sprintf("%s (%s–%s)", f3(c), f3(c_lo), f3(c_hi))), AIC最低比例 = m(sprintf("%.1f%%", 100 * p_lowest)),
                  `LR 加入 k（P）` = m(ifelse(is.na(p_add_k), "—", sprintf("%.3f", p_add_k))), `LR 加入 H1（P）` = m(ifelse(is.na(p_add_H1), "—", sprintf("%.3f", p_add_H1))),
                  无法区分 = m(ifelse(无法区分, "是", "")), preferred = m(ifelse(preferred, "是", "")))]), "")
  # U16（待决定第 3 项 B 组）：§2b.4 的 "replicated"——某指标在两个主要队列（A-MOVER、A-VitalDB）中都是 preferred；H1 是比较基准，不参与
  PR <- RES[vapply(RES, function(r) isTRUE(PSPEC[[r$pop]]$primary), logical(1))]
  if (length(PR) == 2) {
    pref <- lapply(PR, function(r) if (r$ok) setNames(r$est$preferred, r$est$指标) else NULL); hh <- setdiff(H_ALL, "H1")
    REP <- data.table(指标 = hh, 名称 = unname(H_LAB[hh]))
    for (k in seq_along(PR)) set(REP, j = paste0("preferred：", PR[[k]]$pop), value = if (is.null(pref[[k]])) "模型失败" else m(ifelse(pref[[k]][hh], "是", "否")))
    REP[, 判定 := if (any(vapply(pref, is.null, logical(1)))) h_replicated(pref, hh) else m(h_replicated(pref, hh))]
    md <- c(md, "## 两个主要队列的判定（§2b.4）", "", "「replicated」= 该指标在两个主要队列中都是 preferred（AIC 比 H1 低 ≥ 4，且在 ≥ 70% 的 bootstrap 中 AIC 最低）。", "", mdt(REP), "")
  }
  writeLines(md, file.path(OUT_DIR, paste0(OUTH, if (mask) "_dryrun.md" else "_results.md"))); message("完成：模块 H（", MODE, "）")
} else {
  # ---------- 模拟结局：只检查代码 ----------
  SIM <- list(); t0 <- Sys.time()
  for (ip in seq_along(PSPEC)) { nm <- names(PSPEC)[ip]; S <- PSPEC[[nm]]; d <- S$load(FALSE)
    Z <- zmat(d, S$covs); g <- gamma_sim(Z); lin <- drop(Z[, -1, drop = FALSE] %*% g) + log(1.10) / 10 * d$H1
    alpha <- uniroot(function(a) mean(plogis(a + lin)) - 0.25, c(-15, 10), tol = 1e-10)$root; pr <- plogis(alpha + lin)
    out <- lapply(seq_len(NSIM), function(s) { set.seed(SEED_SIM + ip * 1000 + s); y <- rbinom(length(pr), 1, pr)
      r <- h_analysis(d, y, S$covs, S$h, NBOOT_SIM, SEED_BOOT + s); if (!r$ok) return(NULL)
      r$est[, `:=`(sim = s, fail = r$fail, fail_stab = r$fail_stab)][] })
    E <- rbindlist(out); SIM[[nm]] <- list(E = E, n = nrow(d), nsim_ok = uniqueN(E$sim), h = S$h)
    message(format(Sys.time(), "%H:%M:%S"), " ", nm, " 完成 ", uniqueN(E$sim), " / ", NSIM) }
  tab <- rbindlist(lapply(names(SIM), function(nm) { E <- SIM[[nm]]$E; ns <- uniqueN(E$sim)
    lowest_full <- E[, .SD[which.min(AIC)], by = sim]$指标
    E[, .(人群 = nm, 有效模拟 = ns, 全样本AIC最低的比例 = mean(lowest_full == 指标[1]), 平均ΔAIC = mean(dAIC), 平均AIC最低比例_bootstrap = mean(p_lowest),
          被判为preferred的次数 = sum(preferred), 与最佳无法区分的比例 = mean(无法区分), 平均c = mean(c)), by = 指标] }))
  anyp <- vapply(names(SIM), function(nm) SIM[[nm]]$E[, any(preferred), by = sim][, sum(V1)], numeric(1))
  repl <- { a <- SIM[["A-MOVER"]]$E[preferred == TRUE, .(sim, 指标)]; b <- SIM[["A-VitalDB"]]$E[preferred == TRUE, .(sim, 指标)]; nrow(merge(a, b, by = c("sim", "指标"))) }
  md <- c("# U12 模块 H：模拟结局的代码检查（不是结果；不使用真实结局）", "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U12_moduleH.R`（U12_MODE=simulated）"), "",
    sprintf("**设定**：暴露与协变量为真实值，结局为模拟：logit P = α + γ'Z + log(1.10) × H1 / 10，边际风险 0.25。γ 为方案 §3.2 的值（U11_gamma.R）；§3.2 未列出的合并症（全模型中的高血压、糖尿病、慢性肾病、贫血）在本检查中取 0。每个人群 %d 次模拟（种子 20261601 + 人群序号 × 1000 + 序号），每次 bootstrap %d 次（正式分析为 2,000 次）。**真实的数据生成指标是 H1**，所以理想情况下 H1 应常常 AIC 最低，且没有其他指标被判为「preferred」。", NSIM, NBOOT_SIM), "",
    "## 各指标的表现", "", mdt(tab[, .(人群, 指标, 有效模拟, 全样本AIC最低的比例 = f2(全样本AIC最低的比例), 平均ΔAIC = f2(平均ΔAIC), 平均AIC最低比例_bootstrap = f2(平均AIC最低比例_bootstrap),
                                         被判为preferred的次数, 与最佳无法区分的比例 = f2(与最佳无法区分的比例), 平均c = f3(平均c))]), "",
    "## 错误判为「preferred」", "",
    mdt(data.table(人群 = names(anyp), 有任一指标被判为preferred的模拟次数 = sprintf("%d / %d", as.integer(anyp), vapply(SIM, `[[`, numeric(1), "nsim_ok")))), "",
    sprintf("两个主要队列在同一次模拟序号中同一指标都被判为 preferred（「重复」）的次数：%d（两个队列的模拟彼此独立，这里只作代码检查）。", repl), "",
    sprintf("bootstrap 失败比例（各次模拟的平均）：%s。用时 %.0f 分钟。", paste(sprintf("%s %.2f%%", names(SIM), vapply(SIM, function(s) 100 * mean(unique(s$E[, .(sim, fail)])$fail), numeric(1))), collapse = "；"),
            as.numeric(difftime(Sys.time(), t0, units = "mins"))),
    sprintf("其中仅因稳定性检查而失败的重抽样（各次模拟合计）：%s。", paste(sprintf("%s %d", names(SIM), vapply(SIM, function(s) as.integer(sum(unique(s$E[, .(sim, fail_stab)])$fail_stab)), integer(1))), collapse = "；")))
  writeLines(md, file.path(OUT_DIR, paste0(OUTH, "_simcheck.md"))); message("完成：", OUTH, "_simcheck.md")
}
