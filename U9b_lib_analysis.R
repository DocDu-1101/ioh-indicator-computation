# ============================================================
# T8a（v2.1）报告用的分析函数（只用暴露数据与协变量；不读取任何结局字段）
# 定义与第一批相同：U5_moduleA_measurement.R（测量误差）、U9_T1_transport.R（T1）、U9_T2_error_sources.R（T2）
# 需先 source：config.R、U9_tools.R、U9b_lib.R
# ============================================================
VERS <- c("D1", "D2", "D3", "D4")
SEED <- 20261009; B <- 2000; TS <- c(5, 10, 15, 30, 60)

# ---------- 加载全库队列 ----------
load_full <- function(cohort) {
  if (cohort == "MOVER") {
    f <- file.path(LOCAL_DIR, "U9b_moduleA_mover_full.rds"); cf <- file.path(LOCAL_DIR, "U9b_mover_cohort.csv")
    if (!file.exists(f)) return(NULL)
    o <- readRDS(f); co <- fread(cf, colClasses = list(character = "LOG_ID"))
    co[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
    co[, log_dur := log(case_min)]
  } else {
    f <- file.path("vitaldb_local", "U9b_moduleA_vitaldb_full.rds"); cf <- file.path("vitaldb_local", "U9b_vitaldb_cohort.csv")
    if (!file.exists(f)) return(NULL)
    o <- readRDS(f); co <- fread(cf, colClasses = list(character = "LOG_ID"))
    co[, asa3 := factor(asa3, levels = c("1-2", "3", "4-5"))]
  }
  assert_no_outcome(names(co), c(OUTCOME_FIELDS_MOVER, OUTCOME_FIELDS_VITAL))
  ids <- sort(o$win$LOG_ID)
  co <- co[match(ids, LOG_ID)]
  X <- o$metrics[version == o$ref & phase == 0][match(ids, LOG_ID)]$min_below
  W <- lapply(setNames(VERS, VERS), function(v) { ph <- sort(unique(o$metrics[version == v]$phase))
    sapply(setNames(ph, ph), function(p) o$metrics[version == v & phase == p][match(ids, LOG_ID)]$min_below) })
  # 某版本某起点没有任何有效观测区间时（如窗口很短，D3 的 5 分钟窗口都不够 80%），该版本的暴露无法计算（不是 0）。
  # T1/T2 只纳入全部版本、全部起点都能计算的患者（第一批 1,065 例全部满足），人数另报
  ok <- !is.na(X) & Reduce(`&`, lapply(W, function(m) rowSums(is.na(m)) == 0))
  n_incomplete <- sum(!ok)
  C <- c(o, list(cohort = cohort, ids = ids, X = X, W = W, cov = co, spec = co$spec, los = co$los_ge1 %in% TRUE, n = length(ids), mover = cohort == "MOVER"))
  C <- subset_cohort(C, ok); C$n_incomplete <- n_incomplete; C$n_window <- length(ids)
  C
}
# 可单独报告的专科：人数 ≥ min_n；MOVER 另须在专科人数表（hide_part）中公开显示，否则由合计相减可得出被隐藏的小格子
spec_reportable <- function(C, min_n = 30) {
  tb <- sort(table(C$spec), decreasing = TRUE); s <- names(tb)[tb >= min_n]
  if (C$mover) { shown <- hide_part(as.integer(tb)); s <- intersect(s, names(tb)[!shown %in% c("<11", "隐藏")]) }
  s
}
subset_cohort <- function(C, keep) {
  ids <- C$ids[keep]
  list(cohort = C$cohort, ids = ids, X = C$X[keep], W = lapply(C$W, function(m) m[keep, , drop = FALSE]), cov = C$cov[keep], spec = C$spec[keep],
       los = C$los[keep], n = sum(keep), mover = C$mover, ref = C$ref,
       metrics = C$metrics[LOG_ID %in% ids], common = C$common[LOG_ID %in% ids], win = C$win[LOG_ID %in% ids], L = C$L[LOG_ID %in% ids], G = C$G[LOG_ID %in% ids])
}

# ---------- 测量误差（U5 式；共同观测时间上） ----------
boot_ci <- function(e, f) { set.seed(SEED); n <- length(e); idx <- matrix(sample.int(n, n * B, replace = TRUE), n, B)
  quantile(apply(idx, 2, function(i) f(e[i])), c(.025, .975), names = FALSE) }
measure_detail <- function(C, with_ci = TRUE) {
  cm <- C$common
  rbindlist(lapply(split(cm, by = c("version", "phase"), keep.by = TRUE), function(d) {
    e <- d$min_below_ver - d$min_below_ref; n <- nrow(d); q <- quantile(e, c(.05, .25, .5, .75, .95))
    r15 <- d$min_below_ref >= 15; v15 <- d$min_below_ver >= 15; r0 <- d$min_below_ref == 0; v0 <- d$min_below_ver == 0; el <- d$longest_ver - d$longest_ref
    ci1 <- if (with_ci) boot_ci(e, mean) else c(NA, NA); ci2 <- if (with_ci) boot_ci(abs(e), mean) else c(NA, NA)
    data.table(版本 = d$version[1], 起点 = d$phase[1], 例数 = n_safe(n, C$mover), 共同观测分钟_中位 = sprintf("%.0f", median(d$obs_min_ref)),
               有符号误差_均值CI = if (with_ci) sprintf("%.2f (%.2f 至 %.2f)", mean(e), ci1[1], ci1[2]) else sprintf("%.2f", mean(e)),
               平均绝对误差_CI = if (with_ci) sprintf("%.2f (%.2f 至 %.2f)", mean(abs(e)), ci2[1], ci2[2]) else sprintf("%.2f", mean(abs(e))),
               误差_中位IQR = sprintf("%.1f (%.1f 至 %.1f)", q[3], q[2], q[4]), 误差_P5至P95 = sprintf("%.1f 至 %.1f", q[1], q[5]),
               至少15分钟错分 = pct_safe(sum(r15 != v15), n, C$mover), 参照0版本非0 = pct_safe(sum(r0 & !v0), n, C$mover), 参照非0版本0 = pct_safe(sum(!r0 & v0), n, C$mover),
               AUC65_有符号误差均值 = sprintf("%.1f", mean(d$auc_ver - d$auc_ref)), TWA65_有符号误差均值 = sprintf("%.3f", mean(d$twa_ver - d$twa_ref)),
               最长段_有符号误差均值 = sprintf("%.2f", mean(el)), 最长段_平均绝对误差 = sprintf("%.2f", mean(abs(el))))
  }))[order(版本, 起点)]
}
# 起点平均的摘要（用于亚组；只给点估计）
measure_summary <- function(C, label) {
  cm <- C$common
  if (!nrow(cm)) return(NULL)
  per <- cm[, .(se = mean(min_below_ver - min_below_ref), mae = mean(abs(min_below_ver - min_below_ref)),
                mis = sum((min_below_ref >= 15) != (min_below_ver >= 15)), n = .N), by = .(version, phase)]
  per[, .(人群 = label, 例数 = n_safe(n[1], C$mover), 有符号误差 = sprintf("%.2f", mean(se)), 平均绝对误差 = sprintf("%.2f", mean(mae)),
          至少15分钟错分 = pct_safe(mean(mis), n[1], C$mover)), by = .(版本 = version)][order(版本)]
}

# ---------- T1（与 U9_T1_transport.R 相同的规则、指标、bootstrap 与判定） ----------
MET <- c("sens", "spec", "ppv", "npv", "kappa", "mis", "prev_diff")
LABM <- c(sens = "灵敏度", spec = "特异度", ppv = "PPV", npv = "NPV", kappa = "κ", mis = "错分比例", prev_diff = "患病率差（版本 − 参照）")
RULES <- list(eqpct = rule_eqpct, kappa = rule_kappa, none = function(X, W, t) t)
RLAB <- c(eqpct = "①等百分位映射", kappa = "②κ 最高", none = "参考：不换算（c = t）")
num_den <- list(sens = c("tp", "fn"), spec = c("tn", "fp"), ppv = c("tp", "fp"), npv = c("tn", "fn"), mis = c("mis_n", "ok_n"))
fmt3 <- function(x) ifelse(is.na(x), "NA", sprintf("%.3f", x))
split_half <- function(C) { set.seed(SEED); d <- sort(sample.int(C$n, floor(C$n / 2))); k <- seq_len(C$n) %in% d
  list(der = subset_cohort(C, k), val = subset_cohort(C, !k)) }
run_setting <- function(lab, der, val) {
  nv <- val$n
  set.seed(SEED); idx <- matrix(sample.int(nv, nv * B, replace = TRUE), nv, B)
  Wb <- apply(idx, 2, tabulate, nbins = nv); rm(idx)
  out <- list()
  for (v in VERS) for (t in TS) for (rn in names(RULES)) {
    phs <- colnames(der$W[[v]])
    per <- lapply(phs, function(p) {
      c_p <- RULES[[rn]](der$X, der$W[[v]][, p], t)
      r <- val$X >= t; w <- val$W[[v]][, p] >= c_p
      I <- cbind(tp = r & w, fn = r & !w, fp = !r & w, tn = !r & !w) * 1
      cnt <- colSums(I); bt <- crossprod(I, Wb)
      list(c = c_p, pt = drop(agree_from_counts(cnt["tp"], cnt["fn"], cnt["fp"], cnt["tn"])), cnt = cnt,
           bt = agree_from_counts(bt["tp", ], bt["fn", ], bt["fp", ], bt["tn", ]))
    })
    pt <- colMeans(do.call(rbind, lapply(per, `[[`, "pt")), na.rm = TRUE)
    btm <- Reduce(`+`, lapply(per, function(z) { m <- z$bt; m[is.na(m)] <- 0; m })) / Reduce(`+`, lapply(per, function(z) (!is.na(z$bt)) * 1))
    ci <- apply(btm, 2, quantile, c(.025, .975), na.rm = TRUE, names = FALSE)
    cnt <- colMeans(do.call(rbind, lapply(per, `[[`, "cnt"))); cnt <- c(cnt, mis_n = unname(cnt["fn"] + cnt["fp"]), ok_n = unname(cnt["tp"] + cnt["tn"]))
    hide <- setNames(rep(FALSE, length(MET)), MET)
    if (val$mover) for (k in names(num_den)) hide[k] <- min(cnt[num_den[[k]]]) < MIN_CELL
    cs <- vapply(per, `[[`, numeric(1), "c")
    out[[length(out) + 1]] <- data.table(设置 = lab, 验证队列 = val$cohort, 验证人数 = val$n, 版本 = v, t = t, 规则 = RLAB[[rn]],
      版本阈值_各起点 = paste(ifelse(is.finite(cs), sprintf("%.1f", cs), "∞"), collapse = " / "),
      参照阳性_起点平均 = if (val$mover && (cnt["tp"] + cnt["fn"] < MIN_CELL)) "<11" else sprintf("%.0f", cnt["tp"] + cnt["fn"]),
      t(setNames(sapply(MET, function(k) if (hide[k]) "隐藏（<11）" else sprintf("%s (%s–%s)", fmt3(pt[k]), fmt3(ci[1, k]), fmt3(ci[2, k]))), LABM[MET])),
      判定 = if (rn == "none") "（参考，不判定）" else transport_verdict(pt["kappa"], pt["sens"], pt["spec"]))
  }
  rbindlist(out)
}
kappa_by_group <- function(der, val, groups, min_n = 30) rbindlist(lapply(VERS, function(v) rbindlist(lapply(TS, function(t) rbindlist(lapply(c("eqpct", "kappa"), function(rn) {
  phs <- colnames(der$W[[v]]); cs <- vapply(phs, function(p) RULES[[rn]](der$X, der$W[[v]][, p], t), numeric(1))
  data.table(验证队列 = val$cohort, 版本 = v, t = t, 规则 = RLAB[[rn]], t(sapply(setNames(groups, groups), function(g) {
    k <- val$spec == g; n <- sum(k)
    if (n < min_n) return(if (val$mover && n < MIN_CELL) "n <11" else sprintf("n = %d（<%d，不报告）", n, min_n))
    kp <- mean(vapply(seq_along(phs), function(i) kappa_only(val$X[k] >= t, val$W[[v]][k, i] >= cs[i]), numeric(1)), na.rm = TRUE)
    sprintf("%s（n = %d）", fmt3(kp), n) })))
}))))))

# ---------- T2 ----------
xw <- function(C, v, p) list(X = C$X, W = C$W[[v]][, as.character(p)])
t2_shift <- function(C) rbindlist(lapply(VERS, function(v) {
  r <- rbindlist(lapply(colnames(C$W[[v]]), function(p) { X <- C$X; W <- C$W[[v]][, p]; cf <- coef(lm(W ~ X))
    data.table(版本 = v, 起点 = p, 均值差 = mean(W - X), SD比 = sd(W) / sd(X), Spearman = cor(X, W, method = "spearman"),
               Kendall = if (length(X) <= 20000) cor(X, W, method = "kendall") else NA_real_, 截距 = cf[[1]], 斜率 = cf[[2]]) }))
  rbind(r, r[, c(.(版本 = 版本[1], 起点 = "平均"), lapply(.SD, mean)), .SDcols = 均值差:斜率])
}))
t2_lost <- function(C) {
  L <- C$L[, .(ref_low = sum(ref_low), lost_obs = sum(lost_obs), lost_unobs = sum(lost_unobs)), by = .(version, phase, ep_cls)]
  L <- L[, .(ref_low = mean(ref_low), lost_obs = mean(lost_obs), lost_unobs = mean(lost_unobs)), by = .(version, ep_cls)]   # 起点平均
  G <- C$G[, .(gain_obs = sum(gain_obs), gain_unobs = sum(gain_unobs)), by = .(version, phase)][, .(gain_obs = mean(gain_obs), gain_unobs = mean(gain_unobs)), by = version]
  rbindlist(lapply(VERS, function(v) { l <- L[version == v][match(EP_LAB, ep_cls)]; for (cc in c("ref_low", "lost_obs", "lost_unobs")) set(l, which(is.na(l[[cc]])), cc, 0)
    tot <- sum(l$lost_obs + l$lost_unobs)
    data.table(版本 = v, 发作长度 = EP_LAB, 参照低血压分钟 = sprintf("%.0f", l$ref_low), 该类被丢失的比例 = sprintf("%.1f%%", 100 * (l$lost_obs + l$lost_unobs) / l$ref_low),
               占全部丢失分钟 = sprintf("%.1f%%", 100 * (l$lost_obs + l$lost_unobs) / tot), 其中_有观测但未低于65 = sprintf("%.1f%%", 100 * l$lost_obs / tot),
               其中_版本无观测 = sprintf("%.1f%%", 100 * l$lost_unobs / tot), 全部丢失分钟 = sprintf("%.0f", tot),
               版本多计分钟_有观测 = sprintf("%.0f", G[version == v]$gain_obs), 版本多计分钟_参照无观测 = sprintf("%.0f", G[version == v]$gain_unobs)) }))
}
t2_lambda <- function(C, use_spec = TRUE) {
  cv <- C$cov[, c("age", "asa3", "spec", "mis", "log_dur"), with = FALSE]; keep <- complete.cases(cv)
  fml <- if (use_spec && length(unique(cv$spec[keep])) > 1) ~ age + asa3 + factor(spec) + mis + log_dur else ~ age + asa3 + mis + log_dur
  Zm <- model.matrix(fml, data = cv[keep])[, -1, drop = FALSE]
  rbindlist(lapply(VERS, function(v) { r <- rbindlist(lapply(colnames(C$W[[v]]), function(p) { X <- C$X[keep]; W <- C$W[[v]][keep, p]
      data.table(起点 = p, lambda_c = lambda_c(X, W, Zm), lambda_crude = cov(X, W) / var(W)) }))
    data.table(版本 = v, n = sum(keep), lambda_c = mean(r$lambda_c), lambda_crude = mean(r$lambda_crude),
               lambda_c_各起点 = paste(sprintf("%.3f", r$lambda_c), collapse = " / ")) }))
}
