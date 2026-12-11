# ============================================================
# U12 共用函数（2026-10-12，方案 v2 第 3 稿登记之前）：协变量诊断（§2.6）、模块 H（§2b）、模块 I（§2c）
# 需先 source：config.R、U_moduleA_engine.R、U_vitaldb_prep.R、R_exposure_engine.R、U9_tools.R、U9b_lib.R、U10_outcome_guard.R、U10_T5_lib.R、U11_gamma.R
# 人群（with_outcome = FALSE 时断言不读取任何结局字段）：
#   R0：MOVER R0 队列（730）；VDB：VitalDB 主要人群（主分析参照人群，暴露为麻醉时间窗，同 U6 / U9_0b）；
#   AM / AV：模块 A 人群（A-MOVER 320；A-VitalDB 协变量完整 738），暴露为参照版本（MOVER R1；VitalDB R-hi）
# 协变量统一命名：age, female, asa3, proc, mis, log_dur, dx_htn, dx_dm, dx_ckd, dx_anemia（VitalDB 的 age_num、htn、dm、ckd、anemia 改名）
# ============================================================
suppressPackageStartupMessages(library(arrow))
if (!exists("stab_ok")) source("U15_stability.R")                                # U15：稳定性检查
T0_U12 <- as.POSIXct("2000-01-01", tz = "UTC")
COV_FULL <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")   # R0 全模型 / VitalDB 主要全模型
COV_MIN  <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm")                         # 共同最小模型（v1.1 §4.4）
COV_A    <- c("age", "asa3", "proc", "mis", "log_dur")                                                      # 模块 A 模型（v1.1 §3.6）
H_ALL <- paste0("H", 1:8); H_RES <- paste0("H", 1:5)                                                         # H6–H8 依赖连续动脉数据，只在模块 A 人群
H_LAB <- c(H1 = "累计 MAP<65 分钟", H2 = "超过 15 分钟的部分", H3 = "log(1 + 分钟)", H4 = "AUC65（mmHg·min）", H5 = "累计 MAP<55 分钟",
           H6 = "短于 3 分钟发作内的分钟", H7 = "≥10 分钟发作内的分钟", H8 = "动脉监测前 30 分钟内的 MAP<65 分钟")
GRP_LAB <- c(结直肠 = "结直肠", 胰腺 = "胰腺", 胃 = "胃", 食管 = "食管", 肝胆 = "肝胆")

# ---------- 运行模式（模块 H、I；规则同 U10_outcome_guard.R） ----------
# var（U13 增加）：模式所用的环境变量名（模块 H、I 为 U12_MODE；§2.6 敏感性模型为 U13S_MODE），规则相同
u12_mode <- function(var = "U12_MODE") {
  m <- Sys.getenv(var, "permuted")
  if (!m %in% c("permuted", "simulated", "real")) stop(var, " 只能是 permuted、simulated 或 real：", m)
  if (m == "real" && !identical(Sys.getenv("U_REAL_OUTCOME"), "YES_AFTER_OSF_V2"))
    stop("模块 H、I 与 §2.6 敏感性模型使用真实结局须设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2（方案 v2 登记之后）；当前未设置或取值不对，已拦截")
  m
}

# ---------- 人群 ----------
asa3_of <- function(asa) factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))
add_H_res <- function(d) d[, `:=`(H2 = pmax(0, H1 - 15), H3 = log1p(H1))][]
pop_R0 <- function(with_outcome = FALSE) {
  cols <- c("LOG_ID", "min_below65", "min_below55", "auc65", "age", "female", "asa", "proc_group", "mis", "case_min", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", if (with_outcome) "primary")
  if (!with_outcome) assert_no_outcome(cols, OUTCOME_COLS_ANALYSIS)
  a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = cols, colClasses = list(character = "LOG_ID"))
  cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character", select = "LOG_ID"))
  a <- a[LOG_ID %in% cand$LOG_ID]
  a[, `:=`(asa3 = asa3_of(asa), proc = factor(proc_group, levels = names(GRP_LAB)), log_dur = log(case_min), H1 = min_below65, H4 = auc65, H5 = min_below55)]
  a <- a[complete.cases(a[, c("H1", "H4", "H5", COV_FULL, if (with_outcome) "primary"), with = FALSE])]
  stopifnot(nrow(a) == 730)
  add_H_res(a)
}
pop_VDB <- function(with_outcome = FALSE) {
  sens <- fread(file.path("vitaldb_local", "cohort_r2_sens_ids.csv"))[pop == "主分析（参照）"]
  cols <- c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb", if (with_outcome) c("dis", "opend", "death_inhosp"))
  if (!with_outcome) assert_no_outcome(cols, OUTCOME_FIELDS_VITAL)
  cv <- vitaldb_covariates(fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = cols, na.strings = NA_STRINGS)[caseid %in% sens$caseid])
  rd <- as.data.table(read_parquet(file.path("vitaldb_local", "bp_readings_r2.parquet")))[caseid %in% sens$caseid]
  win <- cv[, .(LOG_ID = as.character(caseid), win_start = T0_U12 + as.numeric(anestart), win_end = T0_U12 + as.numeric(aneend))][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
  rdm <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
  eV <- bp_metrics(rdm[, .(LOG_ID = as.character(caseid), t = T0_U12 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))], win, carry = 15)
  d <- merge(cv, sens[, .(caseid, grp)], by = "caseid")
  if (with_outcome) d <- vitaldb_outcome(d, "grp")
  d <- merge(d, eV[, .(caseid = as.integer(LOG_ID), H1 = min_below, H4 = auc, H5 = min_below55)], by = "caseid")
  d <- d[, c(list(LOG_ID = as.character(caseid), age = age_num, female = female, asa3 = asa3, proc = factor(grp, levels = c("结直肠", "胃", "胰腺")), mis = mis, log_dur = log_dur,
                  dx_htn = htn, dx_dm = dm, dx_ckd = ckd, dx_anemia = anemia, H1 = H1, H4 = H4, H5 = H5), if (with_outcome) list(primary = primary))]
  d <- d[complete.cases(d)]
  add_H_res(d)
}
# 模块 A 人群：load_P（U10_T5_lib.R，已断言不读结局）给出协变量、版本暴露与机制成分；另算 H5（MAP<55 分钟）与 H6–H8 的独立复算
pop_A <- function(code, with_outcome = FALSE) {
  P <- load_P(code)
  iv <- readRDS(if (code == "P1") file.path(LOCAL_DIR, "U9_moduleA_iv_mover.rds") else file.path("vitaldb_local", "U9_moduleA_iv_vitaldb.rds"))
  ref <- iv$V[[if (code == "P1") "R1" else "Rhi"]][["0"]]
  h5 <- ref[, .(H5 = sum(((t1 - t0) / 60)[map < 55])), by = LOG_ID]
  d <- merge(P$d, h5, by = "LOG_ID", all.x = TRUE); d[is.na(H5), H5 := 0]
  d[, `:=`(H1 = total, H2 = excess15, H3 = log1p, H4 = auc, H6 = short, H7 = long, H8 = early)]
  # 独立复算 H6–H8（不经 ref_episodes / components_from_iv），逐例核对与模块 F 成分一致
  chk <- indep_H678(ref, iv$win)
  m <- merge(d[, .(LOG_ID, H6, H7, H8)], chk, by = "LOG_ID", all.x = TRUE, suffixes = c("", "_chk"))
  for (h in c("H6", "H7")) { lo <- m[[paste0(h, "_chk")]]; hi <- m[[paste0(h, "_hi")]]; lo[is.na(lo)] <- 0; hi[is.na(hi)] <- 0
    if (any(m[[h]] < lo - 1e-9 | m[[h]] > hi + 1e-9)) stop(code, "：", h, " 的独立复算与模块 F 成分不一致")
    setattr(d, paste0(h, "_boundary"), sum(abs(hi - lo) > 1e-9)) }                 # 发作长度恰在阈值上的患者数（浮点边界）
  for (h in "H8") { x <- m[[paste0(h, "_chk")]]; x[is.na(x)] <- 0
    if (!isTRUE(all.equal(m[[h]], x, tolerance = 1e-9))) stop(code, "：", h, " 的独立复算与模块 F 成分不一致") }
  if (with_outcome) {
    if (code == "P1") { o <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "primary"), colClasses = list(character = "LOG_ID")); d <- merge(d, o, by = "LOG_ID") }
    else { ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
      cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "dis", "opend", "death_inhosp", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
      o <- vitaldb_outcome(merge(vitaldb_covariates(cs), ids[, .(caseid, grp)], by = "caseid"), "grp")
      d <- merge(d, o[, .(LOG_ID = as.character(caseid), primary)], by = "LOG_ID") }
    d <- d[!is.na(primary)]
  }
  d
}
# 独立复算：每名患者按时间排序，相邻且 MAP<65 的区间连成发作（区间首尾相接，误差 ≤ 1e-6 秒），按发作长度归类；前 30 分钟按监测开始 ws 截取
indep_H678 <- function(ref, win) {
  r <- ref[order(LOG_ID, t0)]; w <- win[, .(LOG_ID, ws)]
  out <- lapply(split(r, by = "LOG_ID"), function(x) {
    low <- x$map < 65; dur <- (x$t1 - x$t0) / 60
    newep <- c(TRUE, !(low[-1] & low[-length(low)] & abs(x$t0[-1] - x$t1[-length(low)]) <= 1e-6))
    id <- cumsum(newep); id[!low] <- NA
    L <- tapply(dur[low], id[low], sum); el <- if (length(L)) L[as.character(id[low])] else numeric()
    ws <- w$ws[match(x$LOG_ID[1], w$LOG_ID)]
    e30 <- sum(pmax(0, pmin(x$t1[low], ws + 1800) - pmax(x$t0[low], ws)) / 60)
    e <- 1e-9                                                  # 发作长度与阈值相差 < 1e-9 分钟时，两种求和顺序可能归到阈值两侧：给出上下界
    data.table(LOG_ID = x$LOG_ID[1], H6 = sum(dur[low][el < 3 - e]), H6_hi = sum(dur[low][el < 3 + e]), H7 = sum(dur[low][el >= 10 + e]), H7_hi = sum(dur[low][el >= 10 - e]), H8 = e30) })
  rbindlist(out)
}

# ---------- 协变量诊断 ----------
# GVIF（Fox & Monette 1992）：对设计矩阵（不含截距）的相关矩阵 R，项 j 的列集合 J：GVIF_j = det(R_JJ)·det(R_-J-J) / det(R)
gvif <- function(X, assign) {
  R <- cor(X); dR <- det(R)
  rbindlist(lapply(unique(assign), function(j) { J <- which(assign == j)
    g <- det(R[J, J, drop = FALSE]) * det(R[-J, -J, drop = FALSE]) / dR
    data.table(term = j, df = length(J), GVIF = g, GVIF_adj = g^(1 / (2 * length(J)))) }))
}
design_terms <- function(d, covs) {
  mf <- model.frame(as.formula(paste("~", paste(covs, collapse = " + "))), data = d)
  X <- model.matrix(attr(mf, "terms"), mf); a <- attr(X, "assign"); lab <- attr(attr(mf, "terms"), "term.labels")
  list(X = X[, -1, drop = FALSE], assign = lab[a[-1]], Xfull = X)
}
cramers_v <- function(x, y) { tb <- table(x, y); tb <- tb[rowSums(tb) > 0, colSums(tb) > 0, drop = FALSE]
  n <- sum(tb); E <- outer(rowSums(tb), colSums(tb)) / n; chi <- sum((tb - E)^2 / E)
  sqrt(chi / (n * (min(dim(tb)) - 1))) }
eta2 <- function(y, ...) { f <- list(...); X <- do.call(cbind, lapply(f, function(g) model.matrix(~ g)[, -1, drop = FALSE]))
  fit <- lm.fit(cbind(1, X), y); 1 - sum(fit$residuals^2) / sum((y - mean(y))^2) }
# 条件数（Belsley）：含截距的设计矩阵各列缩放为单位长度后，最大与最小奇异值之比
cond_number <- function(Xfull) { S <- sweep(Xfull, 2, sqrt(colSums(Xfull^2)), "/"); s <- svd(S, nu = 0, nv = 0)$d; max(s) / min(s) }

# ---------- 拟合工具 ----------
fit_glm <- function(X, y, n_expo = 1) { warn <- FALSE
  f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
  k <- (ncol(X) - n_expo + 1):ncol(X); if (!f$converged || warn || anyNA(f$coefficients[k])) { note_v11_fail(); return(NULL) }
  if (!stab_ok(X, y, f$coefficients, k)) return(NULL)                               # U15：稳定性检查（U15_stability.R）
  cf <- f$coefficients; cf[is.na(cf)] <- 0; list(coef = cf, aic = f$aic, dev = f$deviance, mu = f$fitted.values, X = X) }
cstat <- function(p, y) { r <- rank(p); n1 <- sum(y == 1); n0 <- length(y) - n1; (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
zmat <- function(d, covs) model.matrix(as.formula(paste("~", paste(covs, collapse = " + "))), data = d)
# 指标的 IQR（该人群）。IQR = 0 时（多数患者为 0 的指标）无法按 IQR 标准化：改用每 10 个单位并标记（见 U12_待决定.md）
h_scale <- function(x) { q <- IQR(x); if (q > 0) list(s = q, note = "IQR") else list(s = 10, note = "IQR = 0，改按每 10 单位") }
# U16（待决定第 2 项，作者确认）：MOVER 计数的 <11 隐藏与互补隐藏（只改报告格式，不改任何估计）
#   x：同一列中各格的计数；n：各格的总人数（给出时，非事件 n − x < 11 的格子也隐藏，因为 n 同时公开）；mover = FALSE 时原样输出（VitalDB 可报告精确数）
#   x < 11 → "<11"；n − x < 11 → "隐藏"；同一列被隐藏的格子只有 1 个而其余格子 ≥ 1 个时，再隐藏未隐藏格子中最小的一个
#   （列的合计在其他报告或论文中公开，只隐藏一个可以相减推出）
small_cells <- function(x, n = NULL, mover = TRUE) {
  lab <- as.character(x); if (!mover) return(lab)
  hide <- !is.na(x) & x < MIN_CELL; lab[hide] <- "<11"
  if (!is.null(n)) { h2 <- !hide & !is.na(x) & (n - x) < MIN_CELL; lab[h2] <- "隐藏"; hide <- hide | h2 }
  if (sum(hide) == 1 && sum(!hide) >= 1) { j <- which(!hide)[which.min(x[!hide])]; lab[j] <- "隐藏"; hide[j] <- TRUE }
  lab
}
# U16（待决定第 3 项 B 组）：模块 H §2b.4 的 "replicated"。pref：两个主要队列的 preferred（以指标命名的逻辑向量；模型失败为 NULL）
h_replicated <- function(pref, hh) {
  if (length(pref) != 2 || any(vapply(pref, is.null, logical(1)))) return(rep("not assessable（模型失败）", length(hh)))
  a <- pref[[1]][hh]; b <- pref[[2]][hh]; unname(ifelse(!is.na(a) & !is.na(b) & a & b, "replicated", "not replicated"))
}
# 模拟结局的协变量效应：§3.2 的 γ（U11_gamma.R）；§3.2 未列出的合并症（dx_*）在本批的代码检查中取 0，并显式声明
gamma_sim <- function(Z) gamma_for(colnames(Z)[-1], extra_zero = "^dx_")
