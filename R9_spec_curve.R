# ============================================================
# 投稿前审查 阶段 9：规格曲线专项审计
# 【post hoc，投稿前审查时新增，结果已知后制定；定义已于运行前写入 deviations.md（commit 4a645bb）】
# 576 个原始规格的定义、暴露引擎、模型与 05d_posthoc3.R 第 B 部分完全相同；本脚本增加：
#   明细导出（n、事件、收敛、平衡、权重、有效样本量）、平衡失败标记与排除后汇总、
#   2,000 次零分布模拟与蒙特卡洛标准误、扩展维度「线性 vs 样条」（单独报告）
# 用法：Rscript R9_spec_curve.R [nnull=2000]
# 只输出汇总：output_safe/R9_spec_curve.txt、S_spec_details.csv、tables/R9_*.csv
# ============================================================
source("config.R")
need_pkgs(c("arrow", "Hmisc"))
suppressPackageStartupMessages(library(arrow))
args <- commandArgs(trailingOnly = TRUE)
N_NULL <- if (any(grepl("^nnull=", args))) as.integer(sub("^nnull=", "", grep("^nnull=", args, value = TRUE)[1])) else 2000
SEED <- 20261009
t_start <- Sys.time()
rep_ <- open_report(file.path(OUT_DIR, if ("spot" %in% args) "_R9_spot_scratch.txt" else "R9_spec_curve.txt"))   # 抽查模式不覆盖正式报告
w <- rep_$w
w("规格曲线专项审计【post hoc，投稿前审查时新增，结果已知后制定】    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

# ---------- 数据（与 05d 相同） ----------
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

# ---------- 规格（与 05d 第 B 部分相同） ----------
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
w("\n原始规格数：", nrow(specs), "（连续 ", sum(specs$family != "binary"), "，二分 ", sum(specs$family == "binary"), "）")
stopifnot(nrow(specs) == 576)
src_rows <- list(all = rep(TRUE, nrow(m)), invasive = m$bp_source == "有创动脉", noninvasive = m$bp_source == "无创袖带")
prep <- vector("list", nrow(specs))
specs[, `:=`(sdfac = 1, scale = "", n = NA_integer_, events = NA_integer_, max_smd_w = NA_real_, w_max = NA_real_, w_p99 = NA_real_,
             ess = NA_real_, ess_treated = NA_real_, ess_control = NA_real_, cut_value = NA_real_)]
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
  set(specs, i, "n", length(rows)); set(specs, i, "events", as.integer(sum(y_obs[rows])))
  if (s$model == "logit") {
    if (s$metric == "any5") { z <- xr; set(specs, i, "scale", "exposed vs unexposed (any episode >= 5 min)") } else {
      u <- IQR(xr); lab <- "per IQR"; if (u == 0) { u <- sd(xr); lab <- "per SD (IQR = 0)" }
      z <- xr / u; set(specs, i, "scale", sprintf("%s (%.3g)", lab, u)); set(specs, i, "sdfac", sd(xr) / u) }
    prep[[i]] <- list(rows = rows, D = cbind(Xs, z = z), ok = length(unique(z)) > 1, type = "logit", xr = xr, Xs = Xs)
  } else {
    cutv <- quantile(xr, 0.67, names = FALSE)
    e <- if (cutv == 0) as.integer(xr > 0) else as.integer(xr >= cutv)
    set(specs, i, "scale", if (cutv == 0) "exposed (> 0) vs unexposed" else sprintf("exposed (>= P67 = %.3g) vs unexposed", cutv)); set(specs, i, "cut_value", cutv)
    ok <- length(unique(e)) > 1; wts <- NULL
    if (ok) {
      ps <- glm.fit(Xs, e, family = binomial())$fitted.values; wts <- e / ps + (1 - e) / (1 - ps)
      set(specs, i, "max_smd_w", wsmd(Xs, e, wts)); set(specs, i, "w_max", max(wts)); set(specs, i, "w_p99", quantile(wts, .99, names = FALSE))
      set(specs, i, "ess", sum(wts)^2 / sum(wts^2))
      set(specs, i, "ess_treated", sum(wts[e == 1])^2 / sum(wts[e == 1]^2)); set(specs, i, "ess_control", sum(wts[e == 0])^2 / sum(wts[e == 0]^2))
    }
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
  if (p$type == "logit") est_logit(p$D, yy) else est_ipw(p$D, yy, p$w) }, numeric(3)))
# fac：把 log OR 换算到另一尺度的系数（预设汇总：连续暴露每 SD，fac = sd/原尺度；z 值不随尺度改变）
stats_of <- function(es, idx, fac = 1) { ok <- idx & !is.na(es[, 1]) & !is.na(es[, 2]) & es[, 2] > 0
  b <- (es[, 1] * fac)[ok]; z <- es[ok, 1] / es[ok, 2]; med <- median(b); dom <- sign(med)
  c(median = med, n_sig = sum(abs(z) > 1.96 & sign(z) == dom), stouffer = sum(z) / sqrt(length(z)), k = length(z)) }
fam <- list(all = rep(TRUE, nrow(specs)), cont = specs$family != "binary", bin = specs$family == "binary",
            all_excl_unbalanced = !specs$balance_failed, bin_excl_unbalanced = specs$family == "binary" & !specs$balance_failed,
            all_presd = rep(TRUE, nrow(specs)))
# 规格组 all_presd：冻结代码（05_main_analysis.R）预设的汇总尺度，连续暴露每 1 个 SD（门槛复核后增加，运行前写入 deviations.md）
fac_of <- function(k) if (k == "all_presd") specs$sdfac else 1
obs <- run_specs(y_obs)
specs[, `:=`(est = obs[, 1], se = obs[, 2], converged = as.logical(obs[, 3]))]
specs[, `:=`(or = exp(est), lo = exp(est - 1.96 * se), hi = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))]
# 与 05d 的结果核对
s05d <- fread(file.path(OUT_DIR, "05d_speccurve_specs.csv"))
chk <- merge(specs[, .(thr, metric, src, rng, carry, model, est)], s05d[, .(thr, metric, src, rng, carry, model, est05 = est)],
             by = c("thr", "metric", "src", "rng", "carry", "model"))
w("与 05d 的观测估计核对：配对规格 ", nrow(chk), "；log OR 最大绝对差 ", sprintf("%.2e", max(abs(chk$est - chk$est05), na.rm = TRUE)))
S_obs <- setNames(lapply(names(fam), function(k) stats_of(obs, fam[[k]], fac_of(k))), names(fam))
# 与 05_main_analysis.R 的每 SD 观测估计核对
s05 <- fread(file.path(OUT_DIR, "05_speccurve_specs.csv"))
chk2 <- merge(specs[, .(thr, metric, src, rng, carry, model, est_sd = est * sdfac)], s05[, .(thr, metric, src, rng, carry, model, est05 = est)],
              by = c("thr", "metric", "src", "rng", "carry", "model"))
w("与 05 的每 SD 观测估计核对：配对规格 ", nrow(chk2), "；log OR 最大绝对差 ", sprintf("%.2e", max(abs(chk2$est_sd - chk2$est05), na.rm = TRUE)))

# ---------- 抽查模式（阶段 14）：Rscript R9_spec_curve.R spot ----------
# 种子方案：循环前只设一次 set.seed(SEED)，之后每次重复依次消耗同一个随机数流（每次只调用一次 rbinom 抽一个结局向量；
# 估计函数不使用随机数）。因此第 r 次重复的模拟结局只由种子和 r 决定。这里在新进程中重新生成随机数流，
# 跳过的重复只抽随机数、不拟合，独立复算第 1–20 次和第 1981–2000 次，与 R9_null_replicates.csv 逐一比对。
if ("spot" %in% args) {
  saved <- fread(file.path(OUT_DIR, "tables", "R9_null_replicates.csv"))
  p_hat <- glm.fit(X, y_obs, family = binomial())$fitted.values
  pick <- c(1:20, (N_NULL - 19):N_NULL)
  set.seed(SEED)
  SP <- list()
  for (r in seq_len(N_NULL)) {
    ysim <- rbinom(length(p_hat), 1, p_hat)
    if (r %in% pick) { es <- run_specs(ysim)
      for (k in names(fam)) { s <- stats_of(es, fam[[k]], fac_of(k)); SP[[length(SP) + 1]] <- data.table(family = k, rep = r, median = s[1], n_sig = s[2], stouffer = s[3], k = s[4]) } }
  }
  SP <- rbindlist(SP)
  cmp <- merge(SP, saved, by = c("family", "rep"), suffixes = c("_new", "_saved"))
  # 计数（显著个数、规格数）要求完全相等；连续量（中位 log OR、Stouffer Z）经 CSV 保存（fwrite 15 位有效数字）后再读回，
  # 第 15 位附近有舍入差异，因此允许 |差| < 1e-10
  cmp[, count_diff := pmax(abs(n_sig_new - n_sig_saved), abs(k_new - k_saved))]
  cmp[, maxdiff := pmax(abs(median_new - median_saved), abs(stouffer_new - stouffer_saved))]
  rep2 <- open_report(file.path(OUT_DIR, "R14_null_spotcheck.txt")); w2 <- rep2$w
  w2("零分布抽查复算（阶段 14）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
  w2("种子方案：循环前 set.seed(", SEED, ") 一次，各次重复顺序消耗同一随机数流（每次重复一次 rbinom；估计函数不用随机数）。")
  w2("复算的重复：第 1–20 次与第 ", N_NULL - 19, "–", N_NULL, " 次；规格组 ", length(fam), " 个；比对的数值 ", nrow(cmp) * 4, " 个")
  w2("计数（显著个数、规格数）完全一致的行：", sum(cmp$count_diff == 0), " / ", nrow(cmp))
  w2("连续量（中位 log OR、Stouffer Z）与已保存结果的最大绝对差：", sprintf("%.3e", max(cmp$maxdiff)), "（容差 1e-10，CSV 保存精度约 1e-14）")
  w2("结论：", if (nrow(cmp) == length(pick) * length(fam) && all(cmp$count_diff == 0) && all(cmp$maxdiff < 1e-10)) "一致（PASS）" else "不一致（FAIL）")
  fwrite(cmp, file.path(OUT_DIR, "tables", "R14_null_spotcheck.csv"))
  rep2$close(); rep_$close(); quit(save = "no", status = 0)
}

# ---------- 零分布 ----------
w("\n## 零分布（参数化自助法）")
w("生成模型：只含主模型协变量（与规格中的协变量相同的设计矩阵 X）、不含暴露的 logistic 回归；每次重复按其预测概率为每名患者模拟一个结局，",
  "这一个模拟结局向量同时用于全部 576 个规格（保留规格之间的相关性）；每个规格使用与观测分析相同的样本行（缺失模式相同）、",
  "相同的暴露、相同的估计函数（logistic：glm.fit 模型标准误；IPW：倾向评分权重固定（不依赖结局），三明治标准误）。")
p_hat <- glm.fit(X, y_obs, family = binomial())$fitted.values
# 断点续跑：本机 R 偶发运行时错误（locked binding）会中断长时间模拟。每 100 次把结果与随机数状态存到 derived_local，
# 重新运行时从断点继续；恢复 .Random.seed 后，结果与一次跑完完全相同。
ckpt <- file.path(LOCAL_DIR, sprintf("R9_null_checkpoint_B%d_seed%d_f%d.rds", N_NULL, SEED, length(fam)))
set.seed(SEED)
S_null <- lapply(fam, function(ix) matrix(NA_real_, N_NULL, 4)); r0 <- 0L; prev_min <- 0
if (file.exists(ckpt)) {
  ck <- readRDS(ckpt)
  if (identical(ck$obs, obs)) { S_null <- ck$S_null; r0 <- ck$r; prev_min <- ck$minutes; assign(".Random.seed", ck$seed, envir = .GlobalEnv)
    message(sprintf("从断点继续：已完成 %d / %d", r0, N_NULL))   # 只写到 stderr，报告内容与一次跑完相同
  } else message("断点与当前观测估计不一致，忽略断点、从头开始")
}
t0 <- Sys.time()
for (r in seq_len(N_NULL)[seq_len(N_NULL) > r0]) {
  es <- run_specs(rbinom(length(p_hat), 1, p_hat))
  for (k in names(fam)) S_null[[k]][r, ] <- stats_of(es, fam[[k]], fac_of(k))
  if (r %% 100 == 0) {
    message(sprintf("零分布模拟 %d / %d（%s）", r, N_NULL, format(Sys.time(), "%H:%M")))
    tmp <- paste0(ckpt, ".tmp")
    saveRDS(list(r = r, S_null = S_null, seed = get(".Random.seed", envir = .GlobalEnv), obs = obs,
                 minutes = prev_min + as.numeric(difftime(Sys.time(), t0, units = "mins"))), tmp)
    file.rename(tmp, ckpt)
    # 只用于续跑测试（阶段 14）：stopafter=K 时在第 K 次的断点保存后退出，模拟中断
    if (any(grepl("^stopafter=", args)) && r == as.integer(sub("^stopafter=", "", grep("^stopafter=", args, value = TRUE)[1]))) {
      message("续跑测试：在第 ", r, " 次后模拟中断"); quit(save = "no", status = 3) }
  }
}
null_min <- prev_min + as.numeric(difftime(Sys.time(), t0, units = "mins"))
if (file.exists(ckpt)) file.remove(ckpt)
# 每次重复的零分布统计量（只含汇总统计量，供抽查复算）
fwrite(rbindlist(lapply(names(fam), function(k) data.table(family = k, rep = seq_len(N_NULL), median = S_null[[k]][, 1],
                                                           n_sig = S_null[[k]][, 2], stouffer = S_null[[k]][, 3], k = S_null[[k]][, 4]))),
       file.path(OUT_DIR, "tables", "R9_null_replicates.csv"))
pv <- function(k) { so <- S_obs[[k]]; sn <- S_null[[k]]
  c(p_med = (sum(abs(sn[, 1]) >= abs(so["median"])) + 1) / (N_NULL + 1),
    p_sig = (sum(sn[, 2] >= so["n_sig"]) + 1) / (N_NULL + 1),
    p_z = (sum(abs(sn[, 3]) >= abs(so["stouffer"])) + 1) / (N_NULL + 1)) }
mcse <- function(p) sqrt(p * (1 - p) / N_NULL)
famlab <- c(all = "全部 576（混合尺度）", cont = "连续暴露 216（每 IQR）", bin = "二分暴露 360",
            all_excl_unbalanced = "全部，排除平衡失败的 IPW 规格", bin_excl_unbalanced = "二分，排除平衡失败的 IPW 规格",
            all_presd = "全部 576（预设尺度：连续暴露每 SD）")
SUM <- rbindlist(lapply(names(fam), function(k) { so <- S_obs[[k]]; p <- pv(k)
  data.table(family = k, label = famlab[k], k = so["k"], median_or = exp(so["median"]), p_median = p["p_med"], mcse_p_median = mcse(p["p_med"]),
             n_sig = so["n_sig"], pct_sig = 100 * so["n_sig"] / so["k"], p_nsig = p["p_sig"], mcse_p_nsig = mcse(p["p_sig"]),
             stouffer_z = so["stouffer"], p_z = p["p_z"], mcse_p_z = mcse(p["p_z"]), n_null = N_NULL, seed = SEED) }))
w("零分布模拟 ", N_NULL, " 次；种子 ", SEED, "；零分布部分运行时间 ", sprintf("%.1f", null_min), " 分钟")
w(table_text(SUM[, .(规格组 = label, 规格数 = k, 中位OR = sprintf("%.2f", median_or), P中位 = sprintf("%.3f (MCSE %.3f)", p_median, mcse_p_median),
                     同向显著 = sprintf("%d (%.0f%%)", n_sig, pct_sig), P显著 = sprintf("%.3f (MCSE %.3f)", p_nsig, mcse_p_nsig),
                     合并Z = sprintf("%.2f", stouffer_z), PZ = sprintf("%.3f (MCSE %.3f)", p_z, mcse_p_z))]))
w("P = (k+1)/(N+1)；MCSE = sqrt(p(1−p)/B)。")
fwrite(SUM, file.path(OUT_DIR, "tables", "R9_speccurve_summary.csv"))

# ---------- 平衡与收敛 ----------
w("\n## 平衡、权重与收敛")
ipw <- specs[model == "ipw"]
w("IPW 规格 ", nrow(ipw), " 个；可估计 ", sum(!is.na(ipw$est)), "；加权后最大 |SMD| 中位 ", sprintf("%.3f", median(ipw$max_smd_w, na.rm = TRUE)),
  "（范围 ", sprintf("%.3f–%.3f", min(ipw$max_smd_w, na.rm = TRUE), max(ipw$max_smd_w, na.rm = TRUE)), "）；平衡失败（≥0.1）", sum(ipw$balance_failed))
w("权重最大值中位 ", sprintf("%.1f", median(ipw$w_max, na.rm = TRUE)), "（最大 ", sprintf("%.1f", max(ipw$w_max, na.rm = TRUE)),
  "）；第 99 百分位中位 ", sprintf("%.1f", median(ipw$w_p99, na.rm = TRUE)), "；有效样本量中位 ", sprintf("%.0f", median(ipw$ess, na.rm = TRUE)))
w("平衡失败规格按维度：")
w(table_text(ipw[, .(IPW规格 = .N, 平衡失败 = sum(balance_failed)), by = .(src)]))
w(table_text(ipw[, .(IPW规格 = .N, 平衡失败 = sum(balance_failed)), by = .(thr)]))
w("未收敛的规格：", sum(specs$converged %in% FALSE), "；无法估计（暴露无变异等）：", sum(is.na(specs$est)))

# ---------- 扩展维度：线性 vs 样条 ----------
w("\n## 扩展维度（post hoc）：216 个连续暴露 logistic 规格改用 rcs(暴露, 3)")
EXT <- list()
for (i in which(specs$family != "binary")) {
  p <- prep[[i]]; xr <- p$xr
  # rcspline.eval 默认 3 个节点；并列值太多时 Hmisc 自动改用备用算法，可能给出不同个数的节点，这里如实记录
  k <- tryCatch(suppressWarnings(Hmisc::rcspline.eval(xr, nk = 3, knots.only = TRUE)), error = function(e) NULL)
  if (is.null(k) || length(unique(k)) < 3) { EXT[[length(EXT) + 1]] <- data.table(i = i, n_knots = length(unique(k)), or_iqr = NA, lo = NA, hi = NA, p_overall = NA, note = "knots not unique"); next }
  B <- as.matrix(Hmisc::rcspline.eval(xr, knots = k, inclx = TRUE)); sn <- paste0("s", seq_len(ncol(B))); colnames(B) <- sn
  D <- cbind(p$Xs, B)
  f <- suppressWarnings(glm.fit(D, y_obs[p$rows], family = binomial()))
  r <- f$rank; piv <- f$qr$pivot[seq_len(r)]; V <- chol2inv(f$qr$qr[seq_len(r), seq_len(r), drop = FALSE])
  cn <- colnames(D)[piv]; j <- match(sn, cn)
  if (anyNA(j)) { EXT[[length(EXT) + 1]] <- data.table(i = i, n_knots = length(k), or_iqr = NA, lo = NA, hi = NA, p_overall = NA, note = "aliased"); next }
  b <- f$coefficients[sn]; Vs <- V[j, j, drop = FALSE]
  wald <- drop(t(b) %*% solve(Vs) %*% b)
  q <- quantile(xr, c(.25, .75), names = FALSE)
  dvec <- as.numeric(Hmisc::rcspline.eval(q[2], knots = k, inclx = TRUE) - Hmisc::rcspline.eval(q[1], knots = k, inclx = TRUE))
  est <- sum(dvec * b); se <- sqrt(drop(t(dvec) %*% Vs %*% dvec))
  EXT[[length(EXT) + 1]] <- data.table(i = i, n_knots = length(k), or_iqr = exp(est), lo = exp(est - 1.96 * se), hi = exp(est + 1.96 * se),
                                       p_overall = pchisq(wald, length(sn), lower.tail = FALSE), note = "")
}
EXT <- rbindlist(EXT)
ext <- cbind(specs[EXT$i, .(thr, metric, src, rng, carry)], EXT[, -"i"])
ext[, family := "extension: spline (P75 vs P25)"]
w("可拟合：", sum(!is.na(ext$or_iqr)), " / ", nrow(ext), "；节点不唯一或共线：", sum(is.na(ext$or_iqr)),
  "；节点数分布：", paste(sprintf("%s 个节点 %d 个规格", names(table(ext$n_knots)), as.integer(table(ext$n_knots))), collapse = "，"))
w(sprintf("P75 vs P25 对比 OR 中位 %.2f；样条整体 P <0.05 的规格：%d (%.0f%%)", median(ext$or_iqr, na.rm = TRUE),
          sum(ext$p_overall < 0.05, na.rm = TRUE), 100 * mean(ext$p_overall < 0.05, na.rm = TRUE)))
w("按阈值类型：")
w(table_text(ext[, .(规格数 = .N, 可拟合 = sum(!is.na(or_iqr)), 中位OR = sprintf("%.2f", median(or_iqr, na.rm = TRUE)),
                     样条P小于005 = sum(p_overall < 0.05, na.rm = TRUE)), by = .(相对阈值 = startsWith(thr, "rel"))]))
w("（扩展规格不进入零分布检验，只作描述；与 576 个原始规格分开报告）")
fwrite(ext, file.path(OUT_DIR, "tables", "R9_extension_spline.csv"))

# ---------- 明细导出 ----------
specs[, `:=`(or_sd = fifelse(family == "binary", NA_real_, exp(est * sdfac)), lo_sd = fifelse(family == "binary", NA_real_, exp((est - 1.96 * se) * sdfac)),
             hi_sd = fifelse(family == "binary", NA_real_, exp((est + 1.96 * se) * sdfac)))]
det <- specs[, .(thr, metric, src, rng, carry, model, family, scale, n, events, converged, or, lo, hi, p, or_sd, lo_sd, hi_sd,
                 max_smd_w, balance_failed, w_max, w_p99, ess, ess_treated, ess_control)]
det[, events := fmt_n(events)]   # 计数 <11 显示为 <11（实际都 ≥11，这里只是保险）
fwrite(det, file.path(OUT_DIR, "S_spec_details.csv"))
w("\n明细：output_safe/S_spec_details.csv（", nrow(det), " 行，只含汇总值）")
w("总运行时间：", sprintf("%.1f", as.numeric(difftime(Sys.time(), t_start, units = "mins"))), " 分钟")
rep_$close()
