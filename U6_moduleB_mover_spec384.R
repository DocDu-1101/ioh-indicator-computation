# ============================================================
# 模块 B（方案 v1.1 §4.5）：MOVER 规格曲线中与 VitalDB 相同的 384 个规格子集的汇总（对照用）
# ——默认试跑：结局整体随机打乱、数值遮蔽（U_outcome_guard.R）
# 384 个规格 = R0 的 576 个去掉相对阈值 rel20、rel30（VitalDB 没有术前基线 MAP）。汇总统计量与 R0 / VitalDB 相同：
#   中位 log OR（连续暴露按每 SD，与 VitalDB 脚本和 05_main_analysis.R 的预设尺度一致）、同向显著个数、合并 Z，及其零分布 P。
# 「用已存的 R0 零分布」的实现：R0 只保存了 6 个规格组的零分布汇总（R9_null_replicates.csv），没有逐规格的零分布估计，
#   不能直接求子集的汇总。R9 的零分布由种子与重复序号唯一决定（R14 已验证可逐次重现），因此这里用与 R9 完全相同的
#   规格构建、种子（20261009）与随机数流重新生成 2,000 次零分布，同时计算原 6 个组与新的子集组；
#   真实模式下先核对原 6 个组的每一次重复与 R9_null_replicates.csv 逐一相同，不相同则停止，不报告子集结果。
# 规格构建与 R9_spec_curve.R 第 21–133 行相同（复制，未改动 R9）。环境变量 U6_NNULL（默认 2000）。
# ============================================================
source("config.R")
need_pkgs(c("arrow", "Hmisc"))
suppressPackageStartupMessages(library(arrow))
source("U_outcome_guard.R")
source("U_retry.R")
N_NULL <- as.integer(Sys.getenv("U6_NNULL", "2000")); SEED <- 20261009

# ---------- 数据与规格（与 R9 相同） ----------
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
a <- merge(a, cand, by = "LOG_ID")
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
a <- merge(a, info[, .(LOG_ID, in_or, out_or)], by = "LOG_ID")
setorder(a, LOG_ID)
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, log_dur := log(case_min)]
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
m <- droplevels(a[complete.cases(a[, c("primary", "min_below65", COVS), with = FALSE])])
m <- guard_outcome(m, "primary")                    # 试跑：打乱结局（规格构建中的事件计数与零分布都随之改变）

bp <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), pattern = "\\.parquet$", full.names = TRUE),
                       function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% m$LOG_ID]
nm <- bp$FLO_DISPLAY_NAME
bp[, is_map := grepl("MAP", nm)]
bp[, is_pair := !is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)]
bp[, source := fifelse(grepl("ART|A-line", nm, ignore.case = TRUE), "有创动脉", "无创袖带")]
bp <- bp[is_map | is_pair]
v <- bp$MEAS_VALUE
sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v)))
dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
bp[, map := fifelse(is_map, suppressWarnings(as.numeric(v)), fifelse(grepl("/", v) & sys > dia, (sys + 2 * dia) / 3, NA_real_))]
bp[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
bp <- bp[!is.na(map) & !is.na(t) & map >= 20 & map <= 200]
win <- m[, .(LOG_ID, in_or, out_or)]
X <- model.matrix(as.formula(paste("~", paste(COVS, collapse = " + "))), data = m)
y_obs <- m$primary; ids <- m$LOG_ID
engine_rd <- function(rng, carry) {
  bb <- merge(bp[map >= rng[1] & map <= rng[2]], win, by = "LOG_ID")[t >= in_or & t <= out_or]
  bb[, n_art := sum(source == "有创动脉"), by = LOG_ID]
  bb <- bb[(n_art >= 10 & source == "有创动脉") | (n_art < 10 & source == "无创袖带")]
  bb[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
  bb <- bb[keep == TRUE, .(map = median(map)), by = .(LOG_ID, t, out_or)]
  setorder(bb, LOG_ID, t)
  bb[, t_next := shift(t, type = "lead"), by = LOG_ID]
  bb[, t_stop := pmin(fifelse(is.na(t_next), out_or, t_next), t + carry * 60, out_or)]
  bb[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]
  bb[, .(LOG_ID, map, dur)]
}
THR <- list(abs55 = 55, abs60 = 60, abs65 = 65, abs70 = 70, rel20 = 0.8, rel30 = 0.7)
RNG <- list(loose = c(20, 200), strict = c(40, 160)); CARRY <- c(c5 = 5, c15 = 15)
SRC <- c("all", "invasive", "noninvasive"); METRIC <- c("minutes", "auc", "twa", "any5")
expo_l <- list()
for (rn in names(RNG)) for (cn in names(CARRY)) {
  rd <- engine_rd(RNG[[rn]], CARRY[[cn]])
  bmx <- merge(bp[RECORD_TYPE == "PRE-OP" & map >= RNG[[rn]][1] & map <= RNG[[rn]][2]], win, by = "LOG_ID")[
    t <= in_or & t >= in_or - 24 * 3600, .(base_map = median(map)), by = LOG_ID]
  for (tn in names(THR)) {
    thr_dt <- if (startsWith(tn, "abs")) data.table(LOG_ID = unique(rd$LOG_ID), thr = THR[[tn]]) else bmx[, .(LOG_ID, thr = THR[[tn]] * base_map)]
    x <- merge(rd, thr_dt, by = "LOG_ID")[, .(minutes = sum(dur[map < thr]), auc = sum(pmax(thr - map, 0) * dur), tot = sum(dur)), by = LOG_ID]
    x[, `:=`(twa = auc / tot, any5 = as.integer(minutes >= 5))]
    for (me in METRIC) expo_l[[paste(tn, me, rn, cn, sep = "|")]] <- x[[me]][match(ids, x$LOG_ID)]
  }
}
specs <- CJ(thr = names(THR), metric = METRIC, src = SRC, rng = names(RNG), carry = names(CARRY), model = c("logit", "ipw"), sorted = FALSE)
specs[, family := fifelse(model == "logit" & metric != "any5", "continuous (per IQR)", "binary")]
stopifnot(nrow(specs) == 576)
src_rows <- list(all = rep(TRUE, nrow(m)), invasive = m$bp_source == "有创动脉", noninvasive = m$bp_source == "无创袖带")
prep <- vector("list", nrow(specs))
specs[, `:=`(sdfac = 1, max_smd_w = NA_real_)]
wsmd <- function(Xs, e, wts) {
  Z <- Xs[, colnames(Xs) != "(Intercept)", drop = FALSE]
  max(apply(Z, 2, function(z) { m1 <- weighted.mean(z[e == 1], wts[e == 1]); m0 <- weighted.mean(z[e == 0], wts[e == 0])
    s <- sqrt((var(z[e == 1]) + var(z[e == 0])) / 2); if (s == 0) 0 else abs(m1 - m0) / s }))
}
for (i in seq_len(nrow(specs))) {
  s <- specs[i]
  x <- expo_l[[paste(s$thr, s$metric, s$rng, s$carry, sep = "|")]]
  rows <- which(src_rows[[s$src]] & !is.na(x))
  Xs <- X[rows, , drop = FALSE]; Xs <- Xs[, c(TRUE, apply(Xs[, -1, drop = FALSE], 2, var) > 0), drop = FALSE]
  xr <- x[rows]
  if (s$model == "logit") {
    if (s$metric == "any5") z <- xr else { u <- IQR(xr); if (u == 0) u <- sd(xr); z <- xr / u; set(specs, i, "sdfac", sd(xr) / u) }
    prep[[i]] <- list(rows = rows, D = cbind(Xs, z = z), ok = length(unique(z)) > 1, type = "logit")
  } else {
    cutv <- quantile(xr, 0.67, names = FALSE)
    e <- if (cutv == 0) as.integer(xr > 0) else as.integer(xr >= cutv)
    ok <- length(unique(e)) > 1; wts <- NULL
    if (ok) { ps <- retry_or_stop(function() glm.fit(Xs, e, family = binomial()))$fitted.values; wts <- e / ps + (1 - e) / (1 - ps); set(specs, i, "max_smd_w", wsmd(Xs, e, wts)) }
    prep[[i]] <- list(rows = rows, D = cbind(1, e = e), w = wts, ok = ok, type = "ipw")
  }
}
specs[, balance_failed := model == "ipw" & !is.na(max_smd_w) & max_smd_w >= 0.1]
est_logit <- function(D, y) { f <- suppressWarnings(glm.fit(D, y, family = binomial()))
  r <- f$rank; piv <- f$qr$pivot[seq_len(r)]; V <- chol2inv(f$qr$qr[seq_len(r), seq_len(r), drop = FALSE])
  j <- which(colnames(D)[piv] == "z"); if (!length(j)) return(c(NA, NA, f$converged)); c(f$coefficients["z"], sqrt(V[j, j]), f$converged) }
est_ipw <- function(D, y, wts) { f <- suppressWarnings(glm.fit(D, y, weights = wts, family = quasibinomial()))
  mu <- f$fitted.values; A <- crossprod(D, D * (wts * mu * (1 - mu))); U <- D * (wts * (y - mu))
  Ai <- tryCatch(solve(A), error = function(e) NULL); if (is.null(Ai)) return(c(NA, NA, f$converged))
  V <- Ai %*% crossprod(U) %*% Ai; c(f$coefficients[2], sqrt(V[2, 2]), f$converged) }
run_specs <- function(y) t(vapply(prep, function(p) { if (!p$ok) return(c(NA_real_, NA_real_, NA_real_)); yy <- y[p$rows]
  retry_or_stop(function() if (p$type == "logit") est_logit(p$D, yy) else est_ipw(p$D, yy, p$w)) }, numeric(3)))   # 3 次失败即停止（与 R9 相同）
stats_of <- function(es, idx, fac = 1) { ok <- idx & !is.na(es[, 1]) & !is.na(es[, 2]) & es[, 2] > 0
  b <- (es[, 1] * fac)[ok]; z <- es[ok, 1] / es[ok, 2]; med <- median(b); dom <- sign(med)
  c(median = med, n_sig = sum(abs(z) > 1.96 & sign(z) == dom), stouffer = sum(z) / sqrt(length(z)), k = length(z)) }

# ---------- 规格组：R9 原有 6 组 + 384 子集 ----------
ABS <- startsWith(specs$thr, "abs")
fam <- list(all = rep(TRUE, nrow(specs)), cont = specs$family != "binary", bin = specs$family == "binary",
            all_excl_unbalanced = !specs$balance_failed, bin_excl_unbalanced = specs$family == "binary" & !specs$balance_failed,
            all_presd = rep(TRUE, nrow(specs)),
            abs384_presd = ABS,                     # 与 VitalDB 相同的 384 个规格，连续暴露每 SD（主要对照）
            abs384_iqr = ABS)                       # 同一子集，R9 的每 IQR 尺度（参考）
stopifnot(sum(ABS) == 384)
fac_of <- function(k) if (k %in% c("all_presd", "abs384_presd")) specs$sdfac else 1
obs <- run_specs(y_obs)
S_obs <- setNames(lapply(names(fam), function(k) stats_of(obs, fam[[k]], fac_of(k))), names(fam))

# ---------- 零分布（与 R9 相同的随机数流：循环前只设一次种子，每次重复只抽一次结局向量） ----------
p_hat <- retry_or_stop(function() glm.fit(X, y_obs, family = binomial()))$fitted.values
set.seed(SEED)
S_null <- lapply(fam, function(ix) matrix(NA_real_, N_NULL, 4))
for (r in seq_len(N_NULL)) {
  es <- run_specs(rbinom(length(p_hat), 1, p_hat))
  for (k in names(fam)) S_null[[k]][r, ] <- stats_of(es, fam[[k]], fac_of(k))
  if (r %% 100 == 0) message(sprintf("零分布 %d / %d（%s）", r, N_NULL, format(Sys.time(), "%H:%M")))
}
# 真实模式：核对原 6 组与 R9 存档逐次相同（计数完全相等；连续量容差 1e-9，存档为 15 位有效数字）
verify_txt <- "试跑模式：结局已打乱，零分布与 R9 存档不同，不做核对。"
if (U_REAL) {
  saved <- fread(file.path(OUT_DIR, "tables", "R9_null_replicates.csv"))
  if (N_NULL != max(saved$rep)) stop("真实模式须用与 R9 相同的零分布次数（", max(saved$rep), "）")
  for (k in unique(saved$family)) {
    sv <- saved[family == k][order(rep)]; nw <- S_null[[k]]
    ok <- all(sv$n_sig == nw[, 2]) && all(sv$k == nw[, 4]) && max(abs(sv$median - nw[, 1])) < 1e-9 && max(abs(sv$stouffer - nw[, 3])) < 1e-9
    if (!ok) stop("规格组 ", k, " 的零分布与 R9 存档不一致：不报告子集结果。")
  }
  verify_txt <- sprintf("原 6 个规格组的 %d 次零分布与 R9_null_replicates.csv 逐次相同（计数完全相等，连续量差 <1e-9）。", N_NULL)
}
pv <- function(k) { so <- S_obs[[k]]; sn <- S_null[[k]]
  c(p_med = (sum(abs(sn[, 1]) >= abs(so["median"])) + 1) / (N_NULL + 1), p_nsig = (sum(sn[, 2] >= so["n_sig"]) + 1) / (N_NULL + 1),
    p_z = (sum(abs(sn[, 3]) >= abs(so["stouffer"])) + 1) / (N_NULL + 1)) }
row_k <- function(k, lab) { so <- S_obs[[k]]; p <- pv(k)
  data.table(规格组 = lab, 规格数 = sum(fam[[k]]), 可估计 = fmt_n(so["k"]), 中位OR = fx(exp(so["median"]), 3), 中位OR_P = fp(p["p_med"]),
             同向显著个数 = if (U_REAL) as.character(so["n_sig"]) else "▪", 同向显著_P = fp(p["p_nsig"]), 合并Z = fx(so["stouffer"]), 合并Z_P = fp(p["p_z"])) }
TAB <- rbind(row_k("abs384_presd", "MOVER 384 子集（连续每 SD；与 VitalDB 对照的主要汇总）"), row_k("abs384_iqr", "MOVER 384 子集（连续每 IQR，参考）"),
             row_k("all_presd", "（对照）MOVER 全部 576 个规格，每 SD（R0 预设汇总，应重现 R0）"))
mdt <- function(d) { cols <- names(d); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                          apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
md <- c(u_header("U6 模块 B：MOVER 的 384 个规格子集（与 VitalDB 规格曲线对照；方案 v1.1 §4.5）"),
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U6_moduleB_mover_spec384.R`　　零分布 ", N_NULL, " 次（种子 20261009，与 R9 相同的随机数流）"), "",
  paste0("零分布核对：", verify_txt), "", mdt(TAB), "",
  "说明：R0 只保存了 6 个规格组的零分布汇总，没有逐规格的零分布估计；子集的零分布由与 R9 相同的种子和随机数流重新生成，并在真实模式下先核对原 6 组与存档逐次相同。")
md <- c(md, "", with(retry_summary(), sprintf("运行时错误重试（U_retry.R，同一输入最多 3 次）：调用 %s 次，重试总次数 %d，单次最多 %d，3 次都失败 %d 次（与 R9 相同，3 次失败即停止运行）。", format(调用次数, big.mark = ","), 重试总次数, 单次调用最多重试, 三次都失败的调用)))
u_save_internal("moduleB_mover_spec384", list(obs = obs, S_obs = S_obs, S_null = S_null, verified = verify_txt, nnull = N_NULL))
writeLines(md, u_report_path("U6_moduleB_mover_spec384.md"))
message("完成：", u_report_path("U6_moduleB_mover_spec384.md"))
