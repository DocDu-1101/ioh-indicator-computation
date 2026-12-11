# ============================================================
# 方案 v2 第 3 稿模块 I（§2c）：按肿瘤类型的关联——代码（2026-10-12，登记之前；只在置换结局或模拟结局下运行）
# 主要人群：MOVER R0 队列（730；结直肠、胰腺、胃、食管 + 肝胆作为单独水平进入模型但不单独报告）；VitalDB 主要人群（1,326；结直肠、胃、胰腺）
#   模型：该人群全模型 + 暴露（线性，每 10 分钟）× 肿瘤类型交互；其他协变量各组共用
# 次要人群：模块 A 人群（A-MOVER 320；A-VitalDB 738），参照版本，模块 A 协变量模型；只纳入人数 ≥ 50 的组（较小的组整组不进入该模型，见 U12_待决定.md）
# 报告：各组每 10 分钟 OR（95% Wald CI）；交互的似然比检验。小格子规则：组内事件或非事件 < 11 → 不报告该组估计（「not reported (small cells)」）
# 运行模式（U12_MODE）：permuted（默认，打码）→ output_safe/U12_moduleI_dryrun.md；simulated → output_safe/U12_moduleI_simcheck.md；
#   real 须 U_REAL_OUTCOME=YES_AFTER_OSF_V2 → output_safe/U12_moduleI_results.md
# 模拟：§3.2 的 γ（合并症取 0），各组真实 OR 均为 1.10 / 10 分钟，边际风险 0.25；U12I_NSIM 次（默认 50）；种子 20261701 + 人群序号 × 1000 + 模拟序号；置换种子 20261011
# U13 改动（方案第 4 稿 §2c.2；作者确认）：MOVER 肝胆组只保留主效应，不设交互项（斜率同参照组结直肠，不单独报告）；交互检验 df：MOVER 3，VitalDB 2。
#   环境变量 U13I_POPS（逗号分隔的人群名，默认全部）与 U13I_OUT（输出文件名前缀，默认 U12_moduleI）只用于选择运行的人群与输出位置
# U16 改动（待决定第 2 项，作者确认）：报告中 MOVER 的分组人数与事件数按 <11 规则隐藏并做互补隐藏（U12_lib.R::small_cells；非事件 < 11 时事件也隐藏）；
#   无交互项的组（MOVER 肝胆）OR 列写 "not reported separately (no interaction term)"；运行错误（重试 3 次）单独标出。只改报告格式
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R"); source("U9b_lib.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
MODE <- if (identical(Sys.getenv("U13I_LIB_ONLY"), "1")) "lib" else u12_mode()       # U13I_LIB_ONLY=1：只定义函数（供 tests/test_U13.R）
NSIM <- as.integer(Sys.getenv("U12I_NSIM", "50")); SEED_PERM <- 20261011; SEED_SIM <- 20261701
OUTP <- Sys.getenv("U13I_OUT", "U12_moduleI")
PSPEC <- list(`MOVER R0 队列` = list(load = function(o) pop_R0(o), covs = COV_FULL, report = c("结直肠", "胰腺", "胃", "食管"), min_grp = 0, role = "主要", no_int = "肝胆"),
              `VitalDB 主要人群` = list(load = function(o) pop_VDB(o), covs = COV_FULL, report = c("结直肠", "胃", "胰腺"), min_grp = 0, role = "主要", no_int = character()),
              `A-MOVER` = list(load = function(o) pop_A("P1", o), covs = COV_A, report = NULL, min_grp = 50, role = "次要", no_int = character()),
              `A-VitalDB` = list(load = function(o) pop_A("P2", o), covs = COV_A, report = NULL, min_grp = 50, role = "次要", no_int = character()))
POPS <- Sys.getenv("U13I_POPS", ""); if (nzchar(POPS)) { POPS <- strsplit(POPS, ",")[[1]]; stopifnot(all(POPS %in% names(PSPEC))); PSPEC <- PSPEC[POPS] }
prep_I <- function(d, S) {
  d <- copy(d); d[, proc := droplevels(factor(proc))]
  if (S$min_grp > 0) { keep <- d[, .N, by = proc][N >= S$min_grp]$proc; d <- d[proc %in% keep]; d[, proc := droplevels(proc)] }
  rep_g <- if (is.null(S$report)) levels(d$proc) else intersect(S$report, levels(d$proc))
  list(d = d, rep_g = rep_g, no_int = intersect(S$no_int, levels(d$proc)))
}
i_analysis <- function(d, y, covs, rep_g, no_int = character()) {
  Z <- zmat(d, covs); x <- d$H1 / 10; G <- levels(d$proc)
  IG <- setdiff(G[-1], no_int)                                                   # 有交互项的组（参照组与 no_int 组的斜率为主斜率）
  D <- sapply(IG, function(g) as.numeric(d$proc == g)); if (is.null(dim(D))) D <- matrix(D, ncol = length(IG))
  b0 <- stab_snapshot(); X1 <- cbind(Z, x, x * D); f1 <- fit_glm(X1, y, n_expo = length(IG) + 1); f0 <- fit_glm(cbind(Z, x), y)
  if (is.null(f1) || is.null(f0)) return(list(ok = FALSE, reason = stab_reason(b0)))          # U15：失败原因（v11 / stab）
  W <- f1$mu * (1 - f1$mu); V <- solve(crossprod(X1, X1 * W)); k <- (ncol(Z) + 1):ncol(X1)
  b <- f1$coef[k]; Vk <- V[k, k]
  grp <- rbindlist(lapply(seq_along(G), function(j) { L <- c(1, as.numeric(IG == G[j]))
    est <- sum(L * b); se <- sqrt(drop(t(L) %*% Vk %*% L)); n <- sum(d$proc == G[j]); ev <- sum(y[d$proc == G[j]])
    data.table(组 = G[j], n = n, 事件 = ev, logOR = est, se = se, 可报告 = (G[j] %in% rep_g) && ev >= MIN_CELL && (n - ev) >= MIN_CELL) }))
  LR <- f0$dev - f1$dev; df <- length(IG)
  list(ok = TRUE, grp = grp, LR = LR, df = df, p = pchisq(LR, df, lower.tail = FALSE), n = nrow(d), ev = sum(y))
}
f2 <- function(x) formatC(x, format = "f", digits = 2)
# §2c.3 的异质性判定（U15；U16 按方案 v2.0 改为只用两个队列都满足报告条件的组）
#   A、B：两个主要队列各组的 log OR（命名向量）；pA：队列 A 的交互检验 P；repA、repB：各组是否满足报告条件（事件 ≥ 11 且非事件 ≥ 11；命名逻辑向量，
#   NULL 表示全部合格）；fit_ok：两个队列的交互模型是否都拟合成功
#   (i) pA < 0.05；(ii) 在两库共有的组（结直肠、胃、胰腺）中只取两个队列都满足报告条件的组，队列 A 中 OR 最大与最小的两组，在队列 B 中 OR 的大小顺序相同。
#   两条都满足 → heterogeneity；合格组 < 2 或任一队列的交互模型失败 → (ii) not assessable，结论 "no consistent heterogeneity (not assessable)"；
#   其余 → no consistent heterogeneity
COMMON_G <- c("结直肠", "胃", "胰腺")
LAB_NA <- "no consistent heterogeneity (not assessable)"
het_decision <- function(A, B, pA, repA = NULL, repB = NULL, fit_ok = TRUE) {
  if (!isTRUE(fit_ok) || is.na(pA)) return(list(i = NA, ii = NA, label = LAB_NA, groups = character(), gmax = NA_character_, gmin = NA_character_))
  g <- COMMON_G[COMMON_G %in% names(A) & COMMON_G %in% names(B)]
  if (!is.null(repA)) g <- g[isTRUE_v(repA[g]) & isTRUE_v(repB[g])]
  g <- g[!is.na(A[g]) & !is.na(B[g])]; c1 <- pA < 0.05
  if (length(g) < 2) return(list(i = c1, ii = NA, label = LAB_NA, groups = g, gmax = NA_character_, gmin = NA_character_))
  gmax <- g[which.max(A[g])]; gmin <- g[which.min(A[g])]; c2 <- unname(B[gmax] > B[gmin])
  list(i = c1, ii = c2, label = if (c1 && c2) "heterogeneity" else "no consistent heterogeneity", groups = g, gmax = gmax, gmin = gmin) }
isTRUE_v <- function(x) !is.na(x) & x
if (MODE %in% c("permuted", "real")) {
  RES <- lapply(names(PSPEC), function(nm) { S <- PSPEC[[nm]]; Q <- prep_I(S$load(TRUE), S); y <- Q$d$primary
    if (MODE == "permuted") { set.seed(SEED_PERM); y <- y[sample.int(length(y))] }
    r <- retry_call(i_analysis, Q$d, y, S$covs, Q$rep_g, Q$no_int); if (is_retry_fail(r)) r <- list(ok = FALSE, reason = "error"); r$pop <- nm; r$role <- S$role; r })
  u14_save(RES, "moduleI_results")                                                # U14：双次运行时另存全精度结果（本地）
  mask <- MODE == "permuted"; m <- function(x) if (mask) "▪" else x
  md <- c(if (mask) paste0("# ", sub("_moduleI$", "", OUTP), " 模块 I：置换结局试跑（全部估计值打码）") else paste0("# ", sub("_moduleI$", "", OUTP), " 模块 I：结果（真实结局）"), "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U12_moduleI.R`（U12_MODE=", MODE, "）"), "",
    if (mask) "**模式：置换结局**（真实结局在患者间整体随机置换；估计值、事件数、各组是否可报告都已打码）。目的只是确认交互模型在四个人群中都能拟合。" else "", "",
    mdt(rbindlist(lapply(RES, function(r) data.table(人群 = r$pop, 角色 = r$role, 例数 = r$n %||% NA,
      拟合 = if (r$ok) "成功" else if (identical(r$reason, "stab")) "失败（仅因稳定性检查）" else if (identical(r$reason, "error")) "失败（运行错误，重试 3 次）" else "失败",
      `纳入的组（人数）` = if (r$ok) paste(sprintf("%s %s", r$grp$组, small_cells(r$grp$n, mover = grepl("MOVER", r$pop))), collapse = "、") else "—",   # U16：<11 与互补隐藏
      交互项df = if (r$ok) r$df else NA, 交互LR检验 = if (r$ok) m(sprintf("χ² = %s，df = %d，P = %.3f", f2(r$LR), r$df, r$p)) else "—")))), "",
    "MOVER 的计数按 <11 规则隐藏：人数或事件 < 11 显示「<11」；非事件（人数 − 事件）< 11 时事件显示「隐藏」；同一列只隐藏了一格时，再隐藏一格（互补隐藏）。VitalDB 报告精确数。", "")
  for (r in RES) if (r$ok) { mv <- grepl("MOVER", r$pop); ni <- PSPEC[[r$pop]]$no_int
    md <- c(md, paste0("## ", r$pop), "",
    mdt(r$grp[, .(组, n = small_cells(n, mover = mv), 事件 = m(small_cells(事件, n, mover = mv)),                 # U16（待决定第 2 项）：真实结局下的事件数也隐藏
                  `OR（每 10 分钟）` = m(ifelse(组 %in% ni, "not reported separately (no interaction term)",
                                         ifelse(可报告, sprintf("%s (%s–%s)", f2(exp(logOR)), f2(exp(logOR - 1.96 * se)), f2(exp(logOR + 1.96 * se))), "not reported (small cells)"))))]), "") }
  # U15：异质性判定（§2c.3；两个主要队列互为「另一队列」）
  RP <- RES[vapply(RES, function(r) r$pop %in% c("MOVER R0 队列", "VitalDB 主要人群"), logical(1))]; names(RP) <- vapply(RP, `[[`, "", "pop")
  if (length(RP) == 2) {
    fit_ok <- all(vapply(RP, `[[`, logical(1), "ok"))
    lo <- lapply(RP, function(r) if (r$ok) setNames(r$grp$logOR, r$grp$组) else NULL); rp <- lapply(RP, function(r) if (r$ok) setNames(r$grp$可报告, r$grp$组) else NULL)
    H <- rbindlist(lapply(names(RP), function(a) { b <- setdiff(names(RP), a)
      h <- het_decision(lo[[a]], lo[[b]], if (RP[[a]]$ok) RP[[a]]$p else NA_real_, rp[[a]], rp[[b]], fit_ok = fit_ok)
      data.table(队列 = a, 另一队列 = b, `(i) 交互 P < 0.05` = m(ifelse(is.na(h$i), "not assessable", ifelse(h$i, "是", "否"))),
                 `参与 (ii) 的合格组` = m(if (length(h$groups)) paste(h$groups, collapse = "、") else "无（不足 2 组）"),
                 `(ii) 最大与最小两组在另一队列中顺序相同` = m(ifelse(is.na(h$ii), "not assessable", ifelse(h$ii, "是", "否"))), 判定 = m(h$label)) }))
    u14_save(H, "moduleI_heterogeneity")
    md <- c(md, "## 异质性判定（§2c.3，方案 v2.0）", "",
      "两条都满足才写 heterogeneity，否则写 no consistent heterogeneity。条件 (ii) 只用两库共有的组（结直肠、胃、胰腺）中、在两个队列都满足报告条件（事件 ≥ 11 且非事件 ≥ 11）的组；合格组不足 2 组，或任一队列的交互模型拟合失败时，(ii) 为 not assessable，结论写 \"no consistent heterogeneity (not assessable)\"。", "",
      mdt(H), "", "食管组只在 MOVER 中，无法在 VitalDB 中重复，其估计只作描述（descriptive only），不进入判定。", "")
  } else md <- c(md, "## 异质性判定（§2c.3）", "", "缺少主要队列，无法判定。", "")
  writeLines(md, file.path(OUT_DIR, if (mask) paste0(OUTP, "_dryrun.md") else paste0(OUTP, "_results.md"))); message("完成：模块 I（", MODE, "）")
} else if (MODE == "simulated") {
  SIM <- list(); t0 <- Sys.time(); FR <- list()                                    # FR：每次模拟的拟合是否成功及失败原因（U15）
  for (ip in seq_along(PSPEC)) { nm <- names(PSPEC)[ip]; S <- PSPEC[[nm]]; Q <- prep_I(S$load(FALSE), S); d <- Q$d
    Z <- zmat(d, S$covs); g <- gamma_sim(Z); lin <- drop(Z[, -1, drop = FALSE] %*% g) + log(1.10) / 10 * d$H1
    alpha <- uniroot(function(a) mean(plogis(a + lin)) - 0.25, c(-15, 10), tol = 1e-10)$root; pr <- plogis(alpha + lin)
    out <- lapply(seq_len(NSIM), function(s) { set.seed(SEED_SIM + ip * 1000 + s); y <- rbinom(length(pr), 1, pr)
      r <- i_analysis(d, y, S$covs, Q$rep_g, Q$no_int); FR[[length(FR) + 1]] <<- data.table(人群 = nm, ok = r$ok, reason = r$reason %||% "none"); if (!r$ok) return(NULL); r$grp[, `:=`(sim = s, p = r$p)][] })
    E <- rbindlist(out); SIM[[nm]] <- list(E = E, role = S$role, n = nrow(d), nok = uniqueN(E$sim))
    message(format(Sys.time(), "%H:%M:%S"), " ", nm, " 完成 ", uniqueN(E$sim), " / ", NSIM) }
  W <- rbindlist(lapply(names(SIM), function(nm) SIM[[nm]]$E[, .(人群 = nm, 角色 = SIM[[nm]]$role, n = n[1], 有效模拟 = .N, 平均事件 = mean(事件), 可报告的比例 = mean(可报告),
        OR的CI期望宽度 = mean(exp(logOR + 1.96 * se) - exp(logOR - 1.96 * se)), OR的CI宽度_MCSE = sd(exp(logOR + 1.96 * se) - exp(logOR - 1.96 * se)) / sqrt(.N),
        OR均值 = mean(exp(logOR)), 覆盖率_OR1.10 = mean(abs(logOR - log(1.10)) <= 1.96 * se)), by = 组]))
  RJ <- rbindlist(lapply(names(SIM), function(nm) { p <- unique(SIM[[nm]]$E[, .(sim, p)])$p
    data.table(人群 = nm, 角色 = SIM[[nm]]$role, 有效模拟 = length(p), 交互检验拒绝比例 = mean(p < 0.05), MCSE = sqrt(mean(p < 0.05) * (1 - mean(p < 0.05)) / length(p))) }))
  md <- c(paste0("# ", sub("_moduleI$", "", OUTP), " 模块 I：模拟结局的代码检查（不是结果；不使用真实结局）"), "", "MOVER 肝胆组只保留主效应、不设交互项（方案第 4 稿 §2c.2）；交互检验 df = 有交互项的组数。次要人群中不足 50 例的组整组不纳入。", "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U12_moduleI.R`（U12_MODE=simulated）"), "",
    sprintf("**设定**：暴露与协变量为真实值，结局为模拟：logit P = α + γ'Z + log(1.10) × 暴露 / 10，**各组的真实 OR 相同（1.10 / 10 分钟，没有异质性）**，边际风险 0.25。γ 为方案 §3.2 的值；合并症取 0。每个人群 %d 次模拟（种子 20261701 + 人群序号 × 1000 + 序号）。次要人群只纳入人数 ≥ 50 的组。模拟结局不是真实数据，事件数照常显示；人数 < 11 的组只显示「<11」。", NSIM), "",
    "## 各组 OR（每 10 分钟）的 95% CI 期望宽度", "",
    mdt(W[, .(人群, 角色, 组, n = ifelse(n < MIN_CELL, "<11", as.character(n)), 有效模拟, 平均事件 = sprintf("%.1f", 平均事件), 可报告的比例 = f2(可报告的比例),
              OR的CI期望宽度 = f2(OR的CI期望宽度), MCSE = f2(OR的CI宽度_MCSE), OR均值 = f2(OR均值), `覆盖率（真值 1.10）` = f2(覆盖率_OR1.10))]), "",
    "## 没有异质性时，交互似然比检验的拒绝比例（名义水平 5%）", "", mdt(RJ[, .(人群, 角色, 有效模拟, 拒绝比例 = sprintf("%.1f%%", 100 * 交互检验拒绝比例), MCSE = sprintf("%.1f%%", 100 * MCSE))]), "",
    sprintf("50 次模拟时，拒绝比例的蒙特卡洛误差约 3 个百分点，只能粗略检查是否接近 5%%。用时 %.1f 分钟。", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  FRT <- rbindlist(FR)[, .(模拟次数 = .N, 拟合失败 = sum(!ok), 其中仅因稳定性检查 = sum(!ok & reason == "stab"), 其中v1.1规则 = sum(!ok & reason == "v11")), by = 人群]   # U15
  md <- c(md, "", "## 拟合失败（U15：v1.1 规则 + 稳定性检查）", "", mdt(FRT))
  writeLines(md, file.path(OUT_DIR, paste0(OUTP, "_simcheck.md"))); message("完成：", OUTP, "_simcheck.md")
}
