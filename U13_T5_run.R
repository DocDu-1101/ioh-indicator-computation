# ============================================================
# 方案 v2 模块 F 正式试跑的分段运行代码（U13 第 10 项、U14 补全；2026-10-12，代码冻结与方案登记之前；不运行任何正式情形，也不做计时试跑）
# 情形表（scenario index → 人群、机制、效应量、γ；方案 §3.2 / §3.6 附表）：
#   1–48：人群 P1、P2、P3、P3s、P4、P4s × 机制 M0–M7（OR 1.10，§3.2 的 γ）；序号 = (人群序号 − 1) × 8 + 机制序号 + 1
#   49–60：工作模型 OR 1.25 的附加效应量，人群 P1、P2、P3、P3s、P4、P4s × M1、M5
#   61–64：γ = 0 的敏感性分析，P1、P2 × M1、M5（OR 1.10）
# 种子（§3.6）：情形的基础种子 = 20261012 + 情形序号；第 i 个重复使用自己的 L'Ecuyer-CMRG 随机数流（由基础种子 set.seed 后 nextRNGStream 推进 i 次），
#   所以结果与怎样分段无关。β 校准用固定种子 20261012（§3.2）；真值叠加 200 份，种子 = 基础种子 + 1,000,000（线性与样条真值来自同一组叠加结局）；
#   校准与真值在默认的 Mersenne-Twister 下计算，与 U10–U12 的开发运行一致
# 每个重复：P3s、P4s 先从全人群中无放回抽 750 人（用该重复自己的随机数流），再抽结局；估计 estimate_rho（夹心 SE）与 spline_contrasts（r = 5、10、15；c = 30、60）
# 分段（§3.7）：U13F_SCEN（情形序号）、U13F_FROM、U13F_TO 指定一段；结果写 output_safe/U9_tables/<U13F_PARTS>/S<序号>_<首>-<尾>.rds（先写临时文件再改名）；
#   已存在的段不重算。U13F_LIB_ONLY=1 时只定义函数（供测试）
# 人群：P1、P2 用 load_P；P3、P3s、P4、P4s 用 load_P34（U14_T5_lib.R；P3s、P4s 的基础人群、校准与真值都用全人群 P3、P4）
# 不读取任何结局（load_P、load_P34 断言）
# U14 改动（方案第 5 / 6 稿 §3.2、§3.5、§3.7）：
#   - β 校准与叠加真值改为可续跑的步骤（每步一次模型拟合，每步存文件，已完成的不重做）：
#       U13F_TASK=setup 时，U13F_FROM–U13F_TO 为步骤序号（1 = β 校准，之后为各数据列的线性、二分、样条真值拟合），每步完成后写完成标记（含用时）；
#       U13F_TASK=reps（默认）时为重复序号；情形的准备结果（S<序号>_setup.rds）由各步骤文件汇总，未完成的步骤先补做
#     真值步骤中逐行的影响量只存在本地目录（MOVER 人群在 derived_local/U14F_truth/，VitalDB 人群在 vitaldb_local/U14F_truth/；U13F_LOCAL 可改子目录名）
#   - 每个重复另存逐列 θ；汇总时报告 RE_lin 与逐起点 RE_lin（§3.5）
#   - 冒烟测试开关（只为确认代码能跑通）：U13F_SMOKE_N（从人群中随机取该人数，种子 20261999）、U13F_KTRUTH（真值叠加份数，默认 200）
# U16 改动（待决定第 1、3 项，作者确认；代码冻结之前）：
#   - 每个重复的估计经 retry_call（运行错误重试，3 次都失败记为「运行错误」error）；记录失败的数据列及原因，按版本计数（fail_by_version）
#   - 每个重复另存 ≥15 分钟二分模型与 E1 样条对比的夹心 SE；汇总给出 §2.4 四类、各量的 MCSE、ψ 与 E1 的表现指标、λc 预测误差；
#     跨情形汇总 cross_scenario()：false reassurance（ρ 尺度、κ 尺度、E1 r = 15、c = 60）与 false alarm（方案 §3.5）
#   - §3.4 的 bootstrap 验证：U13F_TASK=bootval（只限情形 2 = P1–M1、6 = P1–M5），重复 U13F_FROM–U13F_TO（正式为 1–100）；每个重复的结局与正式运行
#     相同（同一随机数流），随后在同一流中抽 500 次配对 bootstrap 的下标；比较起点平均 log 比值的夹心 CI 与 bootstrap 百分位 CI 的覆盖率（bootval_summary）。
#     结果写 <U13F_PARTS>/S<序号>_boot_<首>-<尾>.rds
# U16c 改动（作者确认，U16 待决定第 7 项 (B)；正式试跑之前）：准备汇总、重复分段与 bootstrap 验证分段的 .rds 改用 safe_save()（U16_io.R：写后读回核对，
#   > 5 MB 不压缩，3 次不通过即报「写入失败」、该段不算完成）。只改 I/O，不改任何估计或模拟
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R"); source("U10_outcome_guard.R")
source("U_retry.R"); source("U16_io.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U14_T5_lib.R")
BOOTVAL_SCEN <- c(2L, 6L); BOOTVAL_B <- 500L
POPS_F <- c("P1", "P2", "P3", "P3s", "P4", "P4s")
SCEN <- rbind(
  CJ(pop = POPS_F, mech = MECH, sorted = FALSE)[, `:=`(or = 1.10, gamma0 = FALSE)],
  CJ(pop = POPS_F, mech = c("M1", "M5"), sorted = FALSE)[, `:=`(or = 1.25, gamma0 = FALSE)],
  CJ(pop = c("P1", "P2"), mech = c("M1", "M5"), sorted = FALSE)[, `:=`(or = 1.10, gamma0 = TRUE)])
SCEN[, `:=`(idx = .I, base_seed = 20261012L + .I, sub = pop %in% c("P3s", "P4s"))]
stopifnot(nrow(SCEN) == 64, SCEN[pop == "P1" & mech == "M1" & or == 1.10 & !gamma0]$idx == 2)
SUB_N <- 750; K_TRUTH <- as.integer(Sys.getenv("U13F_KTRUTH", "200")); SMOKE_N <- as.integer(Sys.getenv("U13F_SMOKE_N", "0"))

load_pop_F <- function(pop) {
  P <- if (pop %in% c("P1", "P2")) load_P(pop) else load_P34(sub("s$", "", pop))
  if (SMOKE_N > 0) { set.seed(20261999); k <- sort(sample.int(nrow(P$d), SMOKE_N)); P$d <- P$d[k]; P$Z <- P$Z[k, , drop = FALSE] }   # 仅冒烟测试
  P
}
local_dir_F <- function(pop) file.path(if (pop %in% c("P1", "P3", "P3s")) LOCAL_DIR else "vitaldb_local", Sys.getenv("U13F_LOCAL", "U14F_truth"))
rep_stream <- function(base, i) {                                                # 第 i 个重复的 L'Ecuyer-CMRG 流
  RNGkind("L'Ecuyer-CMRG"); set.seed(base); s <- .Random.seed
  for (j in seq_len(i)) s <- parallel::nextRNGStream(s)
  assign(".Random.seed", s, envir = globalenv()); invisible(s)
}
default_rng <- function() RNGkind("Mersenne-Twister", "Inversion", "Rejection")
# 一个情形的准备步骤：1 = β 校准；其后为每个数据列的线性、二分、样条真值各一步
setup_steps <- function(P) rbind(data.table(kind = "cal", col = NA_character_), truth_steps_list(P))[, step := .I][]
setup_prob <- function(sc, P, dir) {                                              # γ、β 校准（可续跑）与结局概率
  default_rng(); G <- gamma_for(colnames(P$Z), zero = sc$gamma0); eta0 <- drop(P$Z %*% G)
  cal <- calibrate_beta_steps(P, sc$mech, target_or = sc$or, gamma = G, dir = dir, tag = sprintf("S%02d", sc$idx))
  list(G = G, cal = cal, prob = plogis(cal$alpha + eta0 + cal$beta * comp_vec(P, sc$mech)))
}
run_setup_steps <- function(idx, from, to, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE); sc <- SCEN[idx]; P <- load_pop_F(sc$pop); ST <- setup_steps(P)
  to <- min(to, nrow(ST)); ld <- local_dir_F(sc$pop); dir.create(ld, showWarnings = FALSE, recursive = TRUE)
  for (s in seq(from, to)) { mk <- file.path(dir, sprintf("S%02d_step_%03d.done", idx, s)); if (file.exists(mk)) next
    t0 <- Sys.time(); SP <- setup_prob(sc, P, dir)                                # 步骤 1 做校准；之后的步骤读校准缓存（不再拟合）
    if (ST$kind[s] != "cal") truth_step(P, SP$prob, K_TRUTH, sc$base_seed + 1e6, ST$kind[s], ST$col[s], ld, sprintf("S%02d", idx))
    writeLines(sprintf("%s\t%s\t%.2f\t%d", ST$kind[s], ST$col[s], as.numeric(difftime(Sys.time(), t0, units = "secs")), SP$cal$n_fit), mk) }
  invisible(nrow(ST))
}
scen_setup <- function(sc, P, dir) {
  f <- file.path(dir, sprintf("S%02d_setup.rds", sc$idx)); if (file.exists(f)) return(readRDS(f))
  run_setup_steps(sc$idx, 1, nrow(setup_steps(P)), dir)                          # 未完成的步骤在这里补做（已完成的跳过）
  SP <- setup_prob(sc, P, dir); A <- truth_assemble(P, local_dir_F(sc$pop), sprintf("S%02d", sc$idx))
  lam <- rbindlist(lapply(names(P$fams), function(fm) data.table(version = fm,
    lambda_c = mean(vapply(P$fams[[fm]], function(v) lambda_c(P$d[[P$ref]], P$d[[v]], P$Z), numeric(1))))))
  S <- list(scen = sc, gamma = SP$G, cal = SP$cal, prob = SP$prob, truth = A$truth, spline_truth = A$spline_truth, theta_col = A$theta_col, lambda = lam)
  safe_save(S, f); S                                                               # U16c：写后读回核对
}
one_rep <- function(sc, P, S, i) {
  rep_stream(sc$base_seed, i); N <- nrow(P$d)
  rows <- if (sc$sub) sort(sample.int(N, SUB_N)) else seq_len(N)
  y <- numeric(N); y[rows] <- rbinom(length(rows), 1, S$prob[rows])
  rep_estimates(P, y, rows, i)
}
# 一个重复的全部估计（one_rep 与 bootstrap 验证共用）。U16：经 retry_call；失败原因 none / v11 / stab / error；失败的列（列名 → 原因）
rep_estimates <- function(P, y, rows, i) {
  b0 <- stab_snapshot(); est <- retry_call(estimate_rho, P, y, rows, sandwich = TRUE)
  r_lin <- if (is_retry_fail(est)) "error" else if (is.null(est)) stab_reason(b0) else "none"; fc_lin <- FAILREC$lin; fc_bin <- FAILREC$bin
  if (is_retry_fail(est)) { est <- NULL; fc_lin <- character(); fc_bin <- character() }
  b1 <- stab_snapshot(); sp <- retry_call(spline_contrasts, P, y, rows)
  r_sp <- if (is_retry_fail(sp)) "error" else if (is.null(sp)) stab_reason(b1) else "none"; fc_sp <- if (is_retry_fail(sp)) character() else FAILREC$sp
  if (is_retry_fail(sp)) sp <- NULL
  tc <- if (is.null(est)) NULL else attr(est, "theta_col")
  list(rep = i, est = if (is.null(est)) NULL else est[, rep := i][], sp = if (is.null(sp)) NULL else sp[, rep := i][], theta_col = tc,
       fail_lin = is.null(est), fail_sp = is.null(sp), reason_lin = r_lin, reason_sp = r_sp,
       fail_cols_lin = fc_lin, fail_cols_bin = if (is.null(est)) character() else fc_bin, fail_cols_sp = fc_sp)
}
# U16：按版本计数失败（方案 §3.7）。一个版本在某重复中「失败」= 它的任一起点或参照的拟合失败，或该方法整体运行错误；
#   ≥15 分钟模型（bin）只在线性模型成功后才拟合，线性失败的重复对 bin 记为同一原因。
#   排除规则不变（任一列失败，该重复在该方法中整体排除，计数见 aggregate_scen 的 fail_lin / fail_sp）
fail_by_version <- function(R, P) {
  why_of <- function(fc, cols) { h <- fc[names(fc) %in% cols]; if (!length(h)) "none" else if (any(h == "v11")) "v11" else "stab" }
  rbindlist(lapply(c("lin", "bin", "sp"), function(m) rbindlist(lapply(names(P$fams), function(fm) { cols <- c(P$ref, P$fams[[fm]])
    why <- vapply(R, function(r) {
      if (m == "sp") { if (identical(r$reason_sp, "error")) "error" else why_of(r$fail_cols_sp, cols) }
      else if (!identical(r$reason_lin, "none")) { if (identical(r$reason_lin, "error")) "error" else if (m == "lin") why_of(r$fail_cols_lin, cols) else r$reason_lin }
      else if (m == "lin") "none" else why_of(r$fail_cols_bin, cols) }, character(1))
    data.table(方法 = m, version = fm, n_rep = length(R), 失败 = sum(why != "none"), v11 = sum(why == "v11"), 仅稳定性 = sum(why == "stab"), 运行错误 = sum(why == "error")) }))))
}
run_chunk <- function(idx, from, to, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(dir, sprintf("S%02d_%04d-%04d.rds", idx, from, to)); if (file.exists(f)) return(invisible(readRDS(f)))
  sc <- SCEN[idx]; P <- load_pop_F(sc$pop); S <- scen_setup(sc, P, dir)
  R <- lapply(seq(from, to), function(i) one_rep(sc, P, S, i))
  default_rng()
  out <- list(idx = idx, from = from, to = to, reps = R)
  safe_save(out, f); invisible(out)                                                # U16c：写后读回核对
}
# 汇总一个情形已完成的全部段（表现指标；正式试跑之后使用）
aggregate_scen <- function(idx, dir) {
  fs <- list.files(dir, sprintf("^S%02d_[0-9]{4}-[0-9]{4}[.]rds$", idx), full.names = TRUE); S <- readRDS(file.path(dir, sprintf("S%02d_setup.rds", idx)))
  R <- unlist(lapply(fs, function(f) readRDS(f)$reps), recursive = FALSE)
  EST <- rbindlist(lapply(R, `[[`, "est")); SP <- rbindlist(lapply(R, `[[`, "sp")); ok <- !vapply(R, `[[`, logical(1), "fail_lin")
  ECOL <- as.data.table(do.call(rbind, lapply(R[ok], `[[`, "theta_col"))); P <- load_pop_F(SCEN[idx]$pop)
  cnt <- function(f) sum(vapply(R, f, logical(1)))
  list(scen = SCEN[idx], n_rep = length(R), fail_lin = sum(!ok), fail_sp = sum(vapply(R, `[[`, logical(1), "fail_sp")),
       fail_lin_stab = cnt(function(r) identical(r$reason_lin, "stab")), fail_sp_stab = cnt(function(r) identical(r$reason_sp, "stab")),   # U15
       fail_lin_error = cnt(function(r) identical(r$reason_lin, "error")), fail_sp_error = cnt(function(r) identical(r$reason_sp, "error")),   # U16
       fail_version = fail_by_version(R, P),                                                                                                 # U16
       perf = performance(EST, S$truth), perf_psi = perf_psi(EST, S$truth), perf_e1 = perf_e1(SP, S$spline_truth),                          # U16：ψ 与 E1
       re_lin = rel_eff_lin(EST, S$truth), re_lin_phase = rel_eff_lin_phase(ECOL, S$theta_col, P),
       re_spline = if (!is.null(S$spline_truth)) rel_eff_wald(SP, S$spline_truth) else NULL, se_ratio = rel_efficiency(SP), truth = S$truth,
       spline_truth = S$spline_truth, lambda = S$lambda, lambda_err = lambda_error(S$lambda, S$truth), cal = S$cal)
}
# U16：≥15 分钟二分模型（ψ 比值，起点平均）与 E1（版本 − 参照的样条对比，每个 r、c）的表现指标；真值见 truth_assemble
perf_psi <- function(EST, TR) performance(EST[, .(version, log_rho = log_psi_ratio, se = se_psi)], TR[, .(version, log_rho = log_psi_ratio)])
perf_e1 <- function(SP, ST) {
  if (is.null(ST) || !nrow(SP) || !"se_e1" %in% names(SP)) return(NULL)
  E <- merge(SP[version != "ref"], SP[version == "ref", .(rep, r, c, lor_ref = lor)], by = c("rep", "r", "c"))[, .(rep, version, r, c, log_rho = lor - lor_ref, se = se_e1)]
  T1 <- merge(ST[version != "ref"], ST[version == "ref", .(r, c, psi_ref = psi)], by = c("r", "c"))[, .(version, r, c, log_rho = psi - psi_ref)]
  performance(E, T1, by = c("version", "r", "c"))
}
# U16：回归校准预测 exp((λc − 1)·θ_ref) 与真 ρ 的绝对误差（ρ 尺度与 log 尺度；方案 §3.4 第 4 项、§3.5）
lambda_error <- function(lam, TR) {
  d <- merge(lam, TR[, .(version, log_rho, theta_ref)], by = "version")
  d[, .(version, lambda_c, true_rho = exp(log_rho), pred_rho = exp((lambda_c - 1) * theta_ref))][, `:=`(abs_err = abs(pred_rho - true_rho), abs_err_log = abs(log(pred_rho) - log(true_rho)))][]
}
# U16：跨情形汇总（方案 §3.5）。AGG：各情形 aggregate_scen() 结果的列表。合并比例 = 各行 n_rep × 比例之和 ÷ n_rep 之和；MCSE 按二项近似
#   false reassurance（ρ 尺度）：真 ρ 在 0.95–1.05 之外 → v1.1 规则判 negligible 的比例；E1：r = 15、c = 60，真 E1 比值在 0.95–1.05 之外，同一规则；
#   κ 尺度：真 κ 在 0.90–1.10 之外 → v1.1 规则（每 10 分钟）判 negligible 的比例；false alarm：真 ρ 在 0.99–1.01 之内 → 判 changed 的比例
cross_scenario <- function(AGG) {
  lab <- function(a) a$scen[, .(idx, pop, mech, or, gamma0)]
  PL <- rbindlist(lapply(AGG, function(a) cbind(lab(a), merge(a$perf, a$truth[, .(version, kappa)], by = "version"))))
  E1 <- rbindlist(lapply(AGG, function(a) if (is.null(a$perf_e1)) NULL else cbind(lab(a), a$perf_e1[r == 15 & c == 60])))
  pool <- function(d, p) { if (!nrow(d)) return(data.table(行数 = 0L, n_rep = 0L, 比例 = NA_real_, MCSE = NA_real_))
    n <- sum(d$n_rep); q <- sum(d$n_rep * d[[p]]) / n; data.table(行数 = nrow(d), n_rep = n, 比例 = q, MCSE = sqrt(q * (1 - q) / n)) }
  keep <- function(d, p) d[, c("idx", "pop", "mech", "or", "gamma0", "version", "true_rho", "n_rep", p, paste0(p, "_mcse")), with = FALSE]
  fr <- PL[true_rho < 0.95 | true_rho > 1.05]; fe <- if (nrow(E1)) E1[true_rho < 0.95 | true_rho > 1.05] else E1
  fk <- PL[!is.na(kappa) & (kappa < 0.90 | kappa > 1.10)]; fa <- PL[true_rho >= 0.99 & true_rho <= 1.01]
  list(false_reassurance_rho = list(rows = keep(fr, "p_negligible"), pooled = pool(fr, "p_negligible")),
       false_reassurance_e1_c60 = list(rows = if (nrow(fe)) keep(fe, "p_negligible") else fe, pooled = pool(fe, "p_negligible")),
       false_reassurance_kappa = list(rows = cbind(keep(fk, "p_negligible"), kappa = fk$kappa), pooled = pool(fk, "p_negligible")),
       false_alarm = list(rows = keep(fa, "p_changed"), pooled = pool(fa, "p_changed")),
       lambda = rbindlist(lapply(AGG, function(a) cbind(lab(a), a$lambda_err))))
}

# ---------- U16：§3.4 的 bootstrap 验证（P1–M1、P1–M5；每个重复 500 次配对 bootstrap）----------
# 结局与正式运行的同一重复相同（rep_stream 同一基础种子与序号）；随后在同一随机数流中抽 n × 500 的重抽样下标。
# 每次重抽样只拟合线性工作模型（estimate_rho，sandwich = FALSE、binary = FALSE；失败的重抽样不计入）；百分位 CI（R 默认第 7 型）
boot_rep <- function(sc, P, S, i, B = BOOTVAL_B) {
  rep_stream(sc$base_seed, i); N <- nrow(P$d)
  rows <- if (sc$sub) sort(sample.int(N, SUB_N)) else seq_len(N)
  y <- numeric(N); y[rows] <- rbinom(length(rows), 1, S$prob[rows])
  idx <- matrix(rows[sample.int(length(rows), length(rows) * B, replace = TRUE)], length(rows), B)
  base <- rep_estimates(P, y, rows, i)
  BT <- rbindlist(lapply(seq_len(B), function(b) { r <- retry_call(estimate_rho, P, y, idx[, b], sandwich = FALSE, binary = FALSE)
    if (is_retry_fail(r) || is.null(r)) data.table(b = b, ok = FALSE, reason = if (is_retry_fail(r)) "error" else "fail") else r[, .(b = b, ok = TRUE, reason = "none", version, log_rho)] }), fill = TRUE)
  ci <- BT[ok == TRUE, .(boot_lo = quantile(log_rho, 0.025, names = FALSE), boot_hi = quantile(log_rho, 0.975, names = FALSE), boot_se = sd(log_rho), n_ok = .N), by = version]
  list(rep = i, est = base$est, reason_lin = base$reason_lin, boot = ci, boot_fail = sum(!BT[, .(ok = all(ok)), by = b]$ok), boot_fail_error = BT[ok == FALSE & reason == "error", uniqueN(b)])
}
run_bootval_chunk <- function(idx, from, to, dir) {
  if (!idx %in% BOOTVAL_SCEN) stop("bootstrap 验证只用于情形 ", paste(BOOTVAL_SCEN, collapse = "、"), "（方案 §3.4：P1–M1、P1–M5）")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(dir, sprintf("S%02d_boot_%04d-%04d.rds", idx, from, to)); if (file.exists(f)) return(invisible(readRDS(f)))
  sc <- SCEN[idx]; P <- load_pop_F(sc$pop); S <- scen_setup(sc, P, dir)
  R <- lapply(seq(from, to), function(i) boot_rep(sc, P, S, i))
  default_rng()
  out <- list(idx = idx, from = from, to = to, B = BOOTVAL_B, reps = R)
  safe_save(out, f); invisible(out)                                                # U16c：写后读回核对
}
# 汇总：夹心 CI 与 bootstrap 百分位 CI 对真 log ρ 的覆盖率（及 MCSE）、两种 SE 的平均之比、失败数
bootval_summary <- function(idx, dir) {
  fs <- list.files(dir, sprintf("^S%02d_boot_[0-9]{4}-[0-9]{4}[.]rds$", idx), full.names = TRUE); S <- readRDS(file.path(dir, sprintf("S%02d_setup.rds", idx)))
  R <- unlist(lapply(fs, function(f) readRDS(f)$reps), recursive = FALSE)
  D <- rbindlist(lapply(R, function(r) if (is.null(r$est)) NULL else merge(r$est[, .(version, log_rho, se)], r$boot, by = "version")[, rep := r$rep]))
  D <- merge(D, S$truth[, .(version, true = log_rho)], by = "version")
  pm <- function(p, n) sqrt(p * (1 - p) / n)
  D[, .(n_rep = .N, cover_sandwich = mean(abs(log_rho - true) <= 1.96 * se), cover_boot = mean(true >= boot_lo & true <= boot_hi),
        mean_se_sandwich = mean(se), mean_se_boot = mean(boot_se), min_boot_ok = min(n_ok)), by = version][
    , `:=`(cover_sandwich_mcse = pm(cover_sandwich, n_rep), cover_boot_mcse = pm(cover_boot, n_rep), se_ratio = mean_se_sandwich / mean_se_boot)][
    , `:=`(scen = idx, reps_total = length(R), reps_fail_lin = sum(vapply(R, function(r) !identical(r$reason_lin, "none"), logical(1))),
           boot_fail_total = sum(vapply(R, `[[`, numeric(1), "boot_fail")))][]
}

if (!identical(Sys.getenv("U13F_LIB_ONLY"), "1")) {
  idx <- as.integer(Sys.getenv("U13F_SCEN")); from <- as.integer(Sys.getenv("U13F_FROM")); to <- as.integer(Sys.getenv("U13F_TO"))
  task <- Sys.getenv("U13F_TASK", "reps")
  if (anyNA(c(idx, from, to)) || idx < 1 || idx > nrow(SCEN) || from < 1 || to < from || !task %in% c("reps", "setup", "bootval")) stop("需要 U13F_SCEN、U13F_FROM、U13F_TO（及 U13F_TASK = reps / setup / bootval）")
  dir <- file.path(U9_DIR, Sys.getenv("U13F_PARTS", "U13F_parts")); t0 <- Sys.time()
  if (task == "setup") run_setup_steps(idx, from, to, dir) else if (task == "bootval") run_bootval_chunk(idx, from, to, dir) else run_chunk(idx, from, to, dir)
  message(sprintf("CHUNK_DONE %s S%02d %d-%d %.1f 秒", task, idx, from, to, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
