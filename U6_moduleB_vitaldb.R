# ============================================================
# 模块 B：VitalDB 重复研究（补充方案 §4）——默认试跑：结局整体随机打乱、数值遮蔽（U_outcome_guard.R）
#   主要：logistic，暴露 rcs（节点固定为 MOVER R0 的精确节点）+ 协调后的协变量；主要推断 = 暴露项整体 Wald 检验
#   次要：线性 OR（每 10 分钟）；样条对比 10/30/60 vs 0（≥该水平的病例 ≥20 例才报告）
#   与 MOVER 比较：VitalDB / MOVER（麻醉时间窗版本，R0 协变量）线性 OR 之比，假设独立
#   重复性分类（§4.5 规则 i–iv）；VitalDB 独有的调整敏感性分析 (a)(b)(c)；敏感性人群；规格曲线（384 个规格）
# 环境变量：U6_NNULL（规格曲线零分布次数，默认 2000）。种子 20261009。
# ============================================================
source("config.R")
need_pkgs(c("arrow", "rms"))
suppressPackageStartupMessages({ library(arrow); library(rms) })
source("R_exposure_engine.R")
source("U_vitaldb_prep.R")
source("U_outcome_guard.R")
options(width = 220, datadist = "dd")
SEED <- 20261009; N_NULL <- as.integer(Sys.getenv("U6_NNULL", "2000"))
LOC <- "vitaldb_local"; T0 <- as.POSIXct("2000-01-01", tz = "UTC")
source("U_retry.R")
# 原有的 retry()（3 次后停止）改用共用的 retry_or_stop()：同样最多 3 次、3 次失败停止，另恢复 .Random.seed 并累计重试统计
retry <- function(expr_fun) retry_or_stop(expr_fun)

# ---------- MOVER：精确节点与麻醉时间窗比较版本 ----------
am <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"),
            select = c("LOG_ID", "min_below65", "age", "female", "asa", "proc_group", "mis", "case_min", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "primary"))
KNOTS <- Hmisc::rcspline.eval(am$min_below65, nk = 3, knots.only = TRUE)      # = R0 主模型的节点（rms 默认规则）
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% am$LOG_ID]
info[, `:=`(an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE),
                        function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% am$LOG_ID]
bpm <- prep_bp_rows(raw); rm(raw)
m_an <- bp_metrics(bpm, info[, .(LOG_ID, win_start = an_s, win_end = an_e)][!is.na(win_start) & !is.na(win_end) & win_end > win_start], carry = 15)
am <- merge(am, m_an[, .(LOG_ID, x_an = min_below)], by = "LOG_ID")
am[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")),
          proc = factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆")), log_dur = log(case_min))]
am <- guard_outcome(am, "primary")
COV_M <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
am <- am[complete.cases(am[, c("primary", "x_an", COV_M), with = FALSE])]
lin_b <- function(d, xvar, covs) coef(summary(retry(function() glm(as.formula(paste0("primary ~ I(", xvar, " / 10) + ", paste(covs, collapse = " + "))),
                                                                    data = d, family = binomial))))[2, 1:2]
bM <- lin_b(am, "x_an", COV_M)                                               # MOVER 全模型（R0 协变量），麻醉时间窗
# 共同最小模型（方案 v1.1 §4.4，跨队列比较的主要比值）：年龄、性别、ASA、术式组、入路、log 时长、高血压、糖尿病（各自定义）
COV_MIN_M <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm")
bM_min <- lin_b(am, "x_an", COV_MIN_M)

# ---------- VitalDB 数据 ----------
sens <- fread(file.path(LOC, "cohort_r2_sens_ids.csv"))
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% sens$caseid]
cv <- vitaldb_covariates(cs)
rd <- as.data.table(read_parquet(file.path(LOC, "bp_readings_r2.parquet")))[caseid %in% sens$caseid]
winV <- cv[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
rd_min <- function(rng) rd[val >= rng[1] & val <= rng[2], .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
to_bp <- function(r) r[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))]
bp_loose <- to_bp(rd_min(c(20, 200)))
eV <- bp_metrics(bp_loose, winV, carry = 15)
COV_V <- c("age_num", "female", "asa3", "proc", "mis", "log_dur", "htn", "dm", "ckd", "anemia")
COV_MIN_V <- c("age_num", "female", "asa3", "proc", "mis", "log_dur", "htn", "dm")
MISS_FLAG <- list(); NBUILT <- list()
n_real_b <- function(n) format(n, big.mark = ",")   # 人群人数（VitalDB 流程计数报告实际数字，见 UPGRADE_RULES）

pop_data <- function(pop_name, extra_filter = NULL) {
  ids <- sens[pop == pop_name]
  d <- merge(cv, ids[, .(caseid, grp)], by = "caseid")
  if (!is.null(extra_filter)) d <- d[eval(extra_filter)]
  d <- vitaldb_outcome(d, "grp")                                   # P75 在该人群内按术式组计算
  d <- merge(d, eV[, .(caseid = as.integer(LOG_ID), x = min_below, bp_source)], by = "caseid")
  d[, proc := factor(grp, levels = intersect(c("结直肠", "胃", "胰腺", "肝胆", "食管", "小肠"), unique(grp)))]
  d <- guard_outcome(d, c("primary", "post_los", "death", "los_prolonged", "day14"))
  miss <- sapply(COV_V, function(v) mean(is.na(d[[v]])))
  # 用户 2026-10-11 决定：不补写多重插补；缺失 >5% 时仍做完整病例分析，并在报告中标注（不停止）
  if (max(miss) > 0.05) MISS_FLAG[[length(MISS_FLAG) + 1]] <<- data.table(人群 = pop_name, 变量 = names(which.max(miss)), 缺失率 = sprintf("%.1f%%", 100 * max(miss)))
  dc <- d[complete.cases(d[, c("primary", "x", COV_V), with = FALSE])]
  # 用户 2026-10-11 决定（U4b A1/A2）：同时报告构建人数与完整病例人数
  NBUILT[[length(NBUILT) + 1]] <<- data.table(人群 = if (is.null(extra_filter)) pop_name else paste0(pop_name, "，", deparse(extra_filter)),
                                              构建人数 = n_real_b(nrow(d)), 完整病例人数 = n_real_b(nrow(dc)))
  dc
}
fit_pop <- function(d, covs = COV_V) {
  covs <- covs[vapply(covs, function(v) length(unique(na.omit(d[[v]]))) > 1, logical(1))]
  dd <<- datadist(as.data.frame(d[, c("x", covs), with = FALSE])); options(datadist = "dd")
  f <- retry(function() lrm(as.formula(paste("primary ~ rcs(x, KNOTS) +", paste(covs, collapse = " + "))), data = d, x = TRUE, y = TRUE))
  an <- retry(function() anova(f)); p_overall <- an[grep("^x", rownames(an))[1], "P"]; p_nl <- an[grep("Nonlinear", rownames(an))[1], "P"]   # 非线性 P（同一 anova 表）
  g <- retry(function() glm(as.formula(paste("primary ~ I(x / 10) +", paste(covs, collapse = " + "))), data = d, family = binomial))
  b <- coef(summary(g))[2, 1:2]
  ct <- lapply(c(10, 30, 60), function(lv) if (sum(d$x >= lv) >= 20) retry(function() contrast(f, list(x = lv), list(x = 0))) else NULL)
  list(n = nrow(d), p = p_overall, p_nl = p_nl, b = b, ct = ct, covs = covs)
}
or_ci <- function(b) fci(exp(b[1]), exp(b[1] - 1.96 * b[2]), exp(b[1] + 1.96 * b[2]))
ct_txt <- function(ct) vapply(ct, function(c) if (is.null(c)) "支持不足" else fci(exp(c$Contrast), exp(c$Lower), exp(c$Upper)), "")

# ---------- 主要与次要人群 ----------
P_MAIN <- "主分析（参照）"; P_ALL <- "全部类别（五组）"
dMain <- pop_data(P_MAIN); FM <- fit_pop(dMain)
dAll <- pop_data(P_ALL); FA <- fit_pop(dAll)
# 与 MOVER 比较与重复性分类：主要 = 共同最小模型；次要 = 各自全模型。分类按方案 §4.5 用主要比较（共同最小模型）的两个估计
bV_min <- lin_b(dMain, "x", COV_MIN_V)
cmp_row <- function(lab, bv, bm) {
  lr <- bv[1] - bm[1]; se_lr <- sqrt(bv[2]^2 + bm[2]^2)
  lo_v <- exp(bv[1] - 1.96 * bv[2]); hi_v <- exp(bv[1] + 1.96 * bv[2]); or_m <- exp(bm[1]); same_dir <- sign(bv[1]) == sign(bm[1])
  cls <- if (same_dir && (lo_v > 1 || hi_v < 1)) "(i) 一致" else if (same_dir && hi_v >= or_m) "(ii) 不确定（精度不足）" else
    if (lo_v <= 1 && hi_v >= 1 && hi_v < or_m) "(iii) 未在 MOVER 的量级上重复" else if (!same_dir && (lo_v > 1 || hi_v < 1)) "(iv) 不一致" else "未归入 (i)–(iv)"
  data.table(比较 = lab, MOVER_OR = or_ci(bm), VitalDB_OR = or_ci(bv), OR之比_VitalDB比MOVER = fci(exp(lr), exp(lr - 1.96 * se_lr), exp(lr + 1.96 * se_lr), 3),
             重复性分类 = flab(cls))
}
CMP <- rbind(cmp_row("主要：共同最小模型", bV_min, bM_min), cmp_row("次要：各自全模型", FM$b, bM),
             # 用户 2026-10-11 决定的敏感性分析：共同最小模型去掉 ASA，两个队列都做（MOVER 用麻醉时间窗）
             cmp_row("敏感性：共同最小模型去掉 ASA", lin_b(dMain, "x", setdiff(COV_MIN_V, "asa3")), lin_b(am, "x_an", setdiff(COV_MIN_M, "asa3"))))

# ---------- 两个队列都不含 ASA 的敏感性模型（方案 v1.1 §4.4） ----------
FV_noasa <- fit_pop(dMain, setdiff(COV_V, "asa3"))
dM_or <- copy(am)[, x := min_below65]                                         # MOVER：R0 主分析（入/出手术室窗、R0 协变量）去掉 ASA
FM_noasa <- fit_pop(dM_or, setdiff(COV_M, "asa3"))
FM_r0 <- fit_pop(dM_or, COV_M)                                                # 同一数据含 ASA 的 R0 主模型，供对照（真实模式下应重现 R0）

# ---------- 五组人群中「其他」组（只含食管切除）的 P75（方案 v1.1 §4.3：报告为不稳定） ----------
LOSG <- dAll[, .(例数 = fmt_n(.N), P75_天 = fx(los_p75[1], 1)), by = .(住院时长分组 = los_grp)][, 说明 := fifelse(住院时长分组 == "其他", "例数 <30（只含食管切除），P75 不稳定", "")]

# ---------- VitalDB 独有的调整 ----------
adjA <- fit_pop(dMain[complete.cases(dMain[, .(hb, cr)])], c(COV_V, "hb", "cr"))
dB <- merge(dMain, cs[, .(caseid, ebl = as.numeric(intraop_ebl))], by = "caseid")[!is.na(ebl)]
adjB <- fit_pop(dB[, log_ebl := log1p(ebl)], c(COV_V, "log_ebl"))
dC <- merge(dMain, cs[, .(caseid, rbc = as.numeric(intraop_rbc), ffp = as.numeric(intraop_ffp), eph = as.numeric(intraop_eph),
                          phe = as.numeric(intraop_phe), epi = as.numeric(intraop_epi))], by = "caseid")
dC <- dC[complete.cases(dC[, .(rbc, ffp, eph, phe, epi)])][, `:=`(any_tx = as.integer(rbc + ffp > 0), log_eph = log1p(eph), log_phe = log1p(phe), any_epi = as.integer(epi > 0))]
adjC <- fit_pop(dC, c(COV_V, "any_tx", "log_eph", "log_phe", "any_epi"))

# ---------- 敏感性人群 ----------
# 方案 v1.1 §4.1：删除「排除术后住院 <1 天」（人群与主分析相同）
SP <- unique(sens$pop)[!unique(sens$pop) %in% c(P_MAIN, P_ALL) & !grepl("住院 <1 天", unique(sens$pop))]
SENS <- lapply(SP, function(p) fit_pop(pop_data(p)))
names(SENS) <- SP
SENS[["敏感性：排除急诊（emop = 1）"]] <- fit_pop(pop_data(P_MAIN, quote(emop_i %in% 0L)))

# ---------- 规格曲线（R0 维度；VitalDB 无术前基线 MAP，相对阈值两维去掉） ----------
THR <- c(abs55 = 55, abs60 = 60, abs65 = 65, abs70 = 70); RNG <- list(loose = c(20, 200), strict = c(40, 160)); CARRY <- c(c5 = 5, c15 = 15)
SRC <- c("all", "invasive", "noninvasive"); METRIC <- c("minutes", "auc", "twa", "any5")
m <- dMain; idsS <- as.character(m$caseid)
X <- model.matrix(as.formula(paste("~", paste(FM$covs, collapse = " + "))), data = m)
expo <- list()
for (rn in names(RNG)) { bpr <- to_bp(rd_min(RNG[[rn]])); for (cn in names(CARRY)) for (tn in names(THR)) {
  e <- bp_metrics(bpr, winV[LOG_ID %in% idsS], carry = CARRY[[cn]], thr = THR[[tn]], rng = RNG[[rn]])[match(idsS, LOG_ID)]
  expo[[paste(tn, "minutes", rn, cn, sep = "|")]] <- e$min_below; expo[[paste(tn, "auc", rn, cn, sep = "|")]] <- e$auc
  expo[[paste(tn, "twa", rn, cn, sep = "|")]] <- e$twa; expo[[paste(tn, "any5", rn, cn, sep = "|")]] <- as.integer(e$min_below >= 5) } }
specs <- CJ(thr = names(THR), metric = METRIC, src = SRC, rng = names(RNG), carry = names(CARRY), model = c("logit", "ipw"), sorted = FALSE)
src_rows <- list(all = rep(TRUE, nrow(m)), invasive = m$bp_source == "有创动脉", noninvasive = m$bp_source == "无创袖带")
# 加权后的最大标准化均差（与 R9_spec_curve.R 的 wsmd 相同），用于「排除加权后不平衡（SMD ≥0.1）的 IPW 规格」那组汇总
wsmd <- function(Xs, e, wts) {
  Z <- Xs[, colnames(Xs) != "(Intercept)", drop = FALSE]
  max(apply(Z, 2, function(z) { m1 <- weighted.mean(z[e == 1], wts[e == 1]); m0 <- weighted.mean(z[e == 0], wts[e == 0])
    s <- sqrt((var(z[e == 1]) + var(z[e == 0])) / 2); if (s == 0) 0 else abs(m1 - m0) / s }))
}
specs[, max_smd_w := NA_real_]
prep <- lapply(seq_len(nrow(specs)), function(i) { s <- specs[i]
  x <- expo[[paste(s$thr, s$metric, s$rng, s$carry, sep = "|")]]; rows <- which(src_rows[[s$src]] & !is.na(x))
  Xs <- X[rows, , drop = FALSE]; Xs <- Xs[, c(TRUE, apply(Xs[, -1, drop = FALSE], 2, var) > 0), drop = FALSE]; xr <- x[rows]
  if (s$model == "logit") { z <- if (s$metric == "any5") xr else (xr - mean(xr)) / sd(xr)
    list(rows = rows, D = cbind(Xs, z = z), ok = length(unique(z)) > 1 && all(is.finite(z)), type = "logit")
  } else { cut <- quantile(xr, 0.67, names = FALSE); e <- if (cut == 0) as.integer(xr > 0) else as.integer(xr >= cut); ok <- length(unique(e)) > 1
    wts <- if (ok) { ps <- retry(function() glm.fit(Xs, e, family = binomial()))$fitted.values; e / ps + (1 - e) / (1 - ps) } else NULL
    if (ok) set(specs, i, "max_smd_w", wsmd(Xs, e, wts))
    list(rows = rows, D = cbind(1, e = e), w = wts, ok = ok, type = "ipw") } })
specs[, balance_failed := model == "ipw" & !is.na(max_smd_w) & max_smd_w >= 0.1]
FAM <- list(all = rep(TRUE, nrow(specs)), all_excl_unbalanced = !specs$balance_failed)
est_logit <- function(D, y) { f <- suppressWarnings(glm.fit(D, y, family = binomial())); r <- f$rank; piv <- f$qr$pivot[seq_len(r)]
  V <- chol2inv(f$qr$qr[seq_len(r), seq_len(r), drop = FALSE]); j <- which(colnames(D)[piv] == "z"); if (!length(j)) return(c(NA, NA)); c(f$coefficients["z"], sqrt(V[j, j])) }
est_ipw <- function(D, y, wts) { f <- suppressWarnings(glm.fit(D, y, weights = wts, family = quasibinomial())); mu <- f$fitted.values
  A <- crossprod(D, D * (wts * mu * (1 - mu))); U <- D * (wts * (y - mu)); Ai <- tryCatch(solve(A), error = function(e) NULL)
  if (is.null(Ai)) return(c(NA, NA)); V <- Ai %*% crossprod(U) %*% Ai; c(f$coefficients[2], sqrt(V[2, 2])) }
run_specs <- function(y) t(vapply(prep, function(p) { if (!p$ok) return(c(NA_real_, NA_real_)); yy <- y[p$rows]
  r <- retry_call(function() if (p$type == "logit") est_logit(p$D, yy) else est_ipw(p$D, yy, p$w))   # 3 次失败 → 不可估计（原有规则）
  if (is_retry_fail(r)) c(NA_real_, NA_real_) else r }, numeric(2)))
spec_stats <- function(es, idx = rep(TRUE, nrow(es))) { ok <- idx & !is.na(es[, 1]) & !is.na(es[, 2]) & es[, 2] > 0; b <- es[ok, 1]; z <- b / es[ok, 2]
  med <- median(b); c(median = med, n_sig = sum(abs(z) > 1.96 & sign(z) == sign(med)), stouffer = sum(z) / sqrt(length(z)), k = length(z)) }
obs <- run_specs(m$primary)
S_obs <- lapply(FAM, function(ix) spec_stats(obs, ix))
p_hat <- retry(function() glm.fit(X, m$primary, family = binomial()))$fitted.values
set.seed(SEED)
S_null <- lapply(FAM, function(ix) matrix(NA_real_, N_NULL, 4))
for (r in seq_len(N_NULL)) { es <- run_specs(rbinom(length(p_hat), 1, p_hat)); for (k in names(FAM)) S_null[[k]][r, ] <- spec_stats(es, FAM[[k]]) }
spec_p <- function(k) { so <- S_obs[[k]]; sn <- S_null[[k]]
  c(p_med = (sum(abs(sn[, 1]) >= abs(so["median"])) + 1) / (N_NULL + 1), p_nsig = (sum(sn[, 2] >= so["n_sig"]) + 1) / (N_NULL + 1),
    p_z = (sum(abs(sn[, 3]) >= abs(so["stouffer"])) + 1) / (N_NULL + 1)) }
SPEC <- rbindlist(lapply(names(FAM), function(k) { so <- S_obs[[k]]; p <- spec_p(k)
  data.table(规格组 = c(all = "全部 384 个规格", all_excl_unbalanced = "排除加权后不平衡（SMD ≥0.1）的 IPW 规格")[k], 规格数 = sum(FAM[[k]]), 可估计 = fmt_n(so["k"]),
             中位OR = fx(exp(so["median"])), 中位OR_P = fp(p["p_med"]), 同向显著个数 = if (U_REAL) as.character(so["n_sig"]) else "▪",
             同向显著_P = fp(p["p_nsig"]), 合并Z = fx(so["stouffer"]), 合并Z_P = fp(p["p_z"])) }))

# ---------- 报告 ----------
rowf <- function(lab, F) data.table(人群 = lab, 例数 = fmt_n(F$n), 样条整体P = fp(F$p), 非线性P = fp(F$p_nl), 每10分钟OR = or_ci(F$b),
                                    `10vs0` = ct_txt(F$ct)[1], `30vs0` = ct_txt(F$ct)[2], `60vs0` = ct_txt(F$ct)[3])
mdt <- function(d) { cols <- names(d); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                          apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
T1 <- rbind(rowf("主要（结直肠+胃+胰腺）", FM), rowf("次要（五组）", FA))
T2 <- rbindlist(lapply(names(SENS), function(k) rowf(k, SENS[[k]])))
T3 <- rbind(rowf("(a) 加入术前血红蛋白、肌酐（连续）", adjA), rowf("(b) 加入术中失血 log(1 + mL)（有记录者）", adjB),
            rowf("(c) 加入输血（任一）、麻黄碱与去氧肾上腺素 log(1 + 总量)、肾上腺素（任一）", adjC))
md <- c(u_header("U6 模块 B：VitalDB 重复研究（方案 §4）"),
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U6_moduleB_vitaldb.R`"), "",
  sprintf("样条节点（MOVER R0 精确节点，由 MOVER 暴露按 rms 默认规则重算）：%s 分钟", paste(round(KNOTS, 2), collapse = " / ")), "",
  "## 1. 主要与次要分析", "", mdt(T1), "",
  "## 2. 与 MOVER 比较（线性每 10 分钟 OR；MOVER 为麻醉时间窗版本；CI 假设两队列独立）", "",
  sprintf("MOVER n = %s；VitalDB n = %s。共同最小模型：年龄、性别、ASA、术式组、入路、log 时长、高血压、糖尿病（各自定义）。重复性分类（方案 §4.5）按主要比较（共同最小模型）判定；全模型一行的分类仅供参考。",
          fmt_n(nrow(am)), fmt_n(nrow(dMain))), "",
  mdt(CMP), "",
  "## 2b. 不含 ASA 的敏感性模型（两个队列；方案 v1.1 §4.4）", "",
  mdt(rbind(rowf("VitalDB 主要人群，全模型去掉 ASA", FV_noasa), rowf("MOVER R0 主分析（入/出手术室窗），R0 协变量去掉 ASA", FM_noasa),
            rowf("（对照）MOVER R0 主模型，含 ASA", FM_r0))), "",
  "## 2c. 五组人群的住院时长分组与 P75（「其他」组只含 22 例食管切除，按方案报告为不稳定）", "", mdt(LOSG), "",
  "## 3. 敏感性人群（v1.1 已删除「排除术后住院 <1 天」）", "", mdt(T2), "",
  "## 4. VitalDB 独有的调整（(c) 中的变量可能是中介或治疗反应，按方案不作混杂因素解读）", "", mdt(T3), "",
  "## 5. 规格曲线（次要）", "",
  sprintf("规格数 %d（R0 的 576 个中，相对阈值 rel20、rel30 两维需要术前基线 MAP，VitalDB 没有，按方案去掉）；零分布 %d 次（种子 20261009）；连续暴露每 SD。加权后不平衡的 IPW 规格：%s 个（不涉及结局）。",
          nrow(specs), N_NULL, fmt_n(sum(specs$balance_failed))), "",
  mdt(SPEC), "",
  "## 6. 运行信息", "", sprintf("- 主要人群协变量：%s。", paste(FM$covs, collapse = ", ")),
  sprintf("- 规格曲线中不可估计的规格：%d 个。", sum(is.na(obs[, 1]))),
  with(retry_summary(), sprintf("- 运行时错误重试（U_retry.R，同一输入最多 3 次）：调用 %s 次，重试总次数 %d，单次最多 %d，3 次都失败 %d 次（规格拟合 3 次失败记为不可估计；其他拟合 3 次失败即停止运行）。", format(调用次数, big.mark = ","), 重试总次数, 单次调用最多重试, 三次都失败的调用)),
  if (length(MISS_FLAG)) c("- **以下人群有协变量缺失 >5%**：按用户决定（2026-10-11）不做多重插补，仍报告完整病例结果：", "", mdt(rbindlist(MISS_FLAG)), "")
  else "- 所有人群的协变量缺失率都 ≤5%，完整病例分析符合方案。", "",
  "## 7. 构建人数与完整病例人数（U4b A1/A2）", "", mdt(unique(rbindlist(NBUILT))))
# 内部数值结果与重试统计存本地（derived_local/U6_internal/）
fit_num <- function(F) list(n = F$n, p = F$p, p_nl = F$p_nl, b = unname(F$b), ct = lapply(F$ct, function(c) if (is.null(c)) NA_real_ else c(c$Contrast, c$Lower, c$Upper)))
u_save_internal("moduleB_vitaldb", list(FM = fit_num(FM), FA = fit_num(FA), bM = unname(bM), bM_min = unname(bM_min), bV_min = unname(bV_min),
  noasa_min = list(V = unname(lin_b(dMain, "x", setdiff(COV_MIN_V, "asa3"))), M = unname(lin_b(am, "x_an", setdiff(COV_MIN_M, "asa3")))),
  FV_noasa = fit_num(FV_noasa), FM_noasa = fit_num(FM_noasa), FM_r0 = fit_num(FM_r0), adjA = fit_num(adjA), adjB = fit_num(adjB), adjC = fit_num(adjC),
  SENS = lapply(SENS, fit_num), los_p75 = dAll[, .(p75 = los_p75[1], n = .N), by = los_grp], spec_obs = obs, spec_S_obs = S_obs, spec_S_null = S_null,
  balance_failed = specs$balance_failed, nnull = N_NULL))
writeLines(md, u_report_path("U6_moduleB_vitaldb.md"))
message("完成：", u_report_path("U6_moduleB_vitaldb.md"))
