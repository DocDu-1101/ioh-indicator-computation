# ============================================================
# 方案 v2 草稿模块 F（T5，plasmode 模拟）的共用函数——开发版（2026-10-12，方案 v2 登记、代码冻结之前）
# 不读取任何结局：暴露来自模块 A / T8a 已保存的版本指标与参照区间；协变量只读允许的字段（断言）
# 需先 source：config.R、U_moduleA_engine.R、U_vitaldb_prep.R、U9_tools.R、U9b_lib.R、U10_outcome_guard.R
# ============================================================
if (!exists("stab_ok")) source("U15_stability.R")                                # U15：稳定性检查
# U16（待决定第 3 项，作者确认）：每次估计记录失败的数据列及原因（v11 / stab），用于按版本计数失败（方案 v2.0 §3.7）。
#   排除规则不变：任一版本 × 起点（或参照）的拟合失败，该重复在该方法中整体排除。FAILREC$lin / $bin / $sp：命名字符向量（列名 → 原因）
FAILREC <- new.env(); FAILREC$lin <- character(); FAILREC$bin <- character(); FAILREC$sp <- character()
fail_note <- function(kind, v, before) FAILREC[[kind]] <- c(FAILREC[[kind]], setNames(stab_reason(before), v))
MECH <-c("M0", "M1", "M2", "M3", "M4", "M5", "M6", "M7")
COMP_OF <- c(M1 = "total10", M2 = "excess15_10", M3 = "log1p", M4 = "auc100", M5 = "short10", M6 = "long10", M7 = "early10")
BETA_CAP <- log(3)          # 成分自身每单位的 OR ≤ 3.0（M1/M2/M5/M6/M7 每 10 分钟；M3 每单位 log(1 + 分钟)；M4 每 100 mmHg·min）

# ---------- 机制成分（由参照版本的区间计算；规则同 R0 / 模块 A） ----------
# ref：LOG_ID, t0, t1, map（秒）；win：LOG_ID, ws, we（秒，模块 A 窗口 = 首个到末个有效有创读数，即「监测开始」= ws）
components_from_iv <- function(ref, win) {
  R <- ref_episodes(ref[, .(LOG_ID, t0, t1, map)])                      # dur（分钟）、low、ep_cls、ep_len
  base <- R[, .(total = sum(dur[low]), auc = sum(pmax(65 - map, 0) * dur),
                short = sum(dur[low & !is.na(ep_len) & ep_len < 3]), long = sum(dur[low & !is.na(ep_len) & ep_len >= 10])), by = LOG_ID]
  E <- merge(R[low == TRUE, .(LOG_ID, t0, t1)], win[, .(LOG_ID, ws)], by = "LOG_ID")
  early <- E[, .(early = sum(pmax(0, pmin(t1, ws + 1800) - pmax(t0, ws)) / 60)), by = LOG_ID]
  d <- merge(win[, .(LOG_ID)], merge(base, early, by = "LOG_ID", all.x = TRUE), by = "LOG_ID", all.x = TRUE)
  for (cc in c("total", "auc", "short", "long", "early")) set(d, which(is.na(d[[cc]])), cc, 0)
  d[, `:=`(excess15 = pmax(0, total - 15), log1p = log1p(total))]
  d[, `:=`(total10 = total / 10, excess15_10 = excess15 / 10, auc100 = auc / 100, short10 = short / 10, long10 = long / 10, early10 = early / 10)]
  d[]
}

# ---------- P1 / P2 人群（暴露与协变量；不读结局） ----------
load_P <- function(code) {
  if (code == "P1") {
    met <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))$metrics; ref <- "R1"
    iv <- readRDS(file.path(LOCAL_DIR, "U9_moduleA_iv_mover.rds"))
    cols <- c("LOG_ID", "age", "asa", "proc_group", "mis", "case_min"); assert_no_outcome(cols, OUTCOME_COLS_ANALYSIS)
    a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = cols, colClasses = list(character = "LOG_ID"))
    a[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")), proc = factor(proc_group), log_dur = log(case_min))]
  } else if (code == "P2") {
    met <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))$metrics; ref <- "Rhi"
    iv <- readRDS(file.path("vitaldb_local", "U9_moduleA_iv_vitaldb.rds"))
    ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
    cols <- c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb"); assert_no_outcome(cols, OUTCOME_FIELDS_VITAL)
    v <- merge(vitaldb_covariates(fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = cols, na.strings = NA_STRINGS)[caseid %in% ids$caseid]), ids[, .(caseid, grp)], by = "caseid")
    a <- v[, .(LOG_ID = as.character(caseid), age = age_num, asa3, proc = factor(grp, levels = c("结直肠", "胃", "胰腺")), mis, log_dur)]
  } else stop("开发版只加载 P1 / P2")
  a <- a[complete.cases(a[, .(age, asa3, proc, mis, log_dur)])]
  comp <- components_from_iv(iv$V[[ref]][["0"]], iv$win)
  wide <- dcast(met, LOG_ID ~ paste(version, phase, sep = "_"), value.var = "min_below")
  d <- merge(merge(a, wide, by = "LOG_ID"), comp, by = "LOG_ID")
  vcols <- setdiff(grep("_[0-9]+$", names(wide), value = TRUE), paste0(ref, "_0"))
  list(code = code, d = d, ref = paste0(ref, "_0"), fams = split(vcols, sub("_[0-9]+$", "", vcols)),
       Z = model.matrix(~ age + asa3 + proc + mis + log_dur, data = d)[, -1, drop = FALSE])
}

# ---------- 结局生成：logit P = α + γ'Z + β·成分 ----------
# gamma = NULL 表示 γ = 0（U10 开发运行的做法）。U11 起 γ 按方案第 2 稿 §3.2 事先确定，唯一定义在 U11_gamma.R：gamma = gamma_for(colnames(P$Z))
lin_cov <- function(P, gamma = NULL) if (is.null(gamma)) rep(0, nrow(P$d)) else drop(P$Z %*% gamma)
comp_vec <- function(P, m) if (m == "M0") rep(0, nrow(P$d)) else P$d[[COMP_OF[[m]]]]
alpha_for <- function(eta, target = 0.25) uniroot(function(a) mean(plogis(a + eta)) - target, c(-15, 10), tol = 1e-10)$root
gen_y <- function(prob, seed) { set.seed(seed); rbinom(length(prob), 1, prob) }

# ---------- 工作模型（线性 logistic：协变量 + 暴露/10）与 ≥15 分钟二分模型 ----------
fitw <- function(X, y, n_expo = 1) { warn <- FALSE          # n_expo：最后几列是暴露项（线性 1 列；样条 2 列，U11 增加），其系数为 NA 即失败
  f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
  k <- (ncol(X) - n_expo + 1):ncol(X); if (!f$converged || warn || anyNA(f$coefficients[k])) { note_v11_fail(); return(NULL) }
  if (!stab_ok(X, y, f$coefficients, k)) return(NULL)                               # U15：稳定性检查（U15_stability.R；模块 F 的每个重复）
  cf <- f$coefficients; cf[is.na(cf)] <- 0; list(coef = cf, mu = f$fitted.values) }
design <- function(P, v, binary = FALSE, rows = seq_len(nrow(P$d))) { x <- P$d[[v]][rows]
  cbind(1, P$Z[rows, , drop = FALSE], if (binary) as.numeric(x >= 15) else x / 10) }
# 一个数据集上的全部估计：每个版本的起点平均 log ρ（线性）与夹心 SE、≥15 分钟的 log OR 之比；参照的 θ
estimate_rho <- function(P, y, rows = seq_len(nrow(P$d)), sandwich = TRUE, binary = TRUE) {     # U16：binary = FALSE 时不拟合 ≥15 分钟模型（只供 §3.4 bootstrap 验证用）
  fits <- list(); cols <- c(P$ref, unlist(P$fams, use.names = FALSE))
  phi <- list(); FAILREC$lin <- character(); FAILREC$bin <- character()
  infl <- function(X, f) { W <- f$mu * (1 - f$mu); Ai <- solve(crossprod(X, X * W)); drop((X * (y[rows] - f$mu)) %*% Ai[, ncol(X)]) }   # 每名患者对暴露系数的影响（A⁻¹U 的暴露分量）
  for (v in cols) { X <- design(P, v, rows = rows); b0 <- stab_snapshot(); f <- fitw(X, y[rows])
    if (is.null(f)) { fail_note("lin", v, b0); next }                              # U16：记下失败的列后继续（只为按版本计数；该重复整体排除）
    fits[[v]] <- f$coef[ncol(X)]
    if (sandwich) phi[[v]] <- infl(X, f) }
  if (length(FAILREC$lin)) return(NULL)
  phib <- list()
  bin <- if (!binary) setNames(rep(NA_real_, length(cols)), cols) else vapply(cols, function(v) { X <- design(P, v, binary = TRUE, rows = rows); b0 <- stab_snapshot(); f <- fitw(X, y[rows])
    if (is.null(f)) { fail_note("bin", v, b0); return(NA_real_) }
    if (sandwich) phib[[v]] <<- infl(X, f)
    unname(f$coef[length(f$coef)]) }, numeric(1))
  out <- rbindlist(lapply(names(P$fams), function(fm) { vs <- P$fams[[fm]]
    L <- mean(unlist(fits[vs])) - fits[[P$ref]]
    se <- if (sandwich) sqrt(sum((Reduce(`+`, phi[vs]) / length(vs) - phi[[P$ref]])^2)) else NA_real_
    se_psi <- if (sandwich && all(c(vs, P$ref) %in% names(phib))) sqrt(sum((Reduce(`+`, phib[vs]) / length(vs) - phib[[P$ref]])^2)) else NA_real_   # U16：≥15 分钟二分模型的夹心 SE（同法）
    data.table(version = fm, log_rho = L, se = se, theta_v = mean(unlist(fits[vs])), theta_ref = fits[[P$ref]], log_psi_ratio = mean(bin[vs]) - bin[[P$ref]], se_psi = se_psi) }))
  setattr(out, "theta_col", vapply(fits, function(z) unname(z[1]), numeric(1)))                                         # U14：逐列 θ（逐起点 RE_lin 用），不改变表本身
  out
}

# ---------- β 校准：参照版本线性工作模型的大样本 OR（每 10 分钟）= 1.10；叠加 K 份结局（种子固定） ----------
stack_theta_ref <- function(P, prob, K, seed) {
  set.seed(seed); n <- nrow(P$d); Y <- rbinom(n * K, 1, rep(prob, K))
  X <- design(P, P$ref); XX <- X[rep(seq_len(n), K), , drop = FALSE]
  f <- fitw(XX, Y); if (is.null(f)) NA_real_ else unname(f$coef[ncol(X)])
}
calibrate_beta <- function(P, m, target_or = 1.10, K = 100, seed = 20261012, gamma = NULL) {
  if (m == "M0") return(list(beta = 0, alpha = alpha_for(lin_cov(P, gamma)), capped = FALSE, achieved_or = NA_real_))
  comp <- comp_vec(P, m); eta0 <- lin_cov(P, gamma)
  g <- function(b) { a <- alpha_for(eta0 + b * comp); stack_theta_ref(P, plogis(a + eta0 + b * comp), K, seed) - log(target_or) }
  if (g(BETA_CAP) < 0) { a <- alpha_for(eta0 + BETA_CAP * comp)
    return(list(beta = BETA_CAP, alpha = a, capped = TRUE, achieved_or = exp(g(BETA_CAP) + log(target_or)))) }
  b <- uniroot(g, c(0, BETA_CAP), tol = 1e-6)$root; a <- alpha_for(eta0 + b * comp)
  list(beta = b, alpha = a, capped = FALSE, achieved_or = exp(g(b) + log(target_or)))
}

# ---------- 大样本真值：叠加 200 份结局（叠加数据上拟合工作模型） ----------
truth_stack <- function(P, prob, K = 200, seed = 20261099) {
  set.seed(seed); n <- nrow(P$d); Y <- rbinom(n * K, 1, rep(prob, K))
  PS <- P; PS$d <- P$d[rep(seq_len(n), K)]; PS$Z <- P$Z[rep(seq_len(n), K), , drop = FALSE]
  T <- estimate_rho(PS, Y, sandwich = TRUE)          # 叠加数据上的夹心 SE = 真值的蒙特卡洛 SE（叠加的各行彼此独立）
  setnames(T, "se", "truth_mcse")
  T[, kappa := ifelse(abs(theta_ref) > 1e-8, theta_v / theta_ref, NA_real_)]
  T
}

# ---------- 表现指标 ----------
classify_v11 <- function(lo, hi) ifelse(lo > 1 | hi < 1, "changed", ifelse(lo >= 0.95 & hi <= 1.05, "negligible", "uncertain"))
classify_dual <- function(lo, hi, m = c(0.95, 1.05)) { ex <- lo > 1 | hi < 1; inm <- lo >= m[1] & hi <= m[2]
  ifelse(!ex & inm, "equivalent", ifelse(ex & inm, "diff_within_margin", ifelse(ex & !inm, "diff_possibly_important", "inconclusive"))) }
# U16（待决定第 3 项 B 组）：§2.4 四类全部输出；每个量都给 MCSE（Morris 等 2019 表 6：偏倚 sd/√n；经验 SE sd/√(2(n−1))；
#   模型 SE（这里为 SE 的均值）sd(se)/√n；SE 之比按 delta 法 ratio·√(var(se²)/(4n·mean(se)⁴) + 1/(2(n−1)))；比例 √(p(1−p)/n)）。
#   by：分组列（默认 version；E1 用 version、r、c）。估计或 SE 为 NA 的行（该方法在该重复中失败）不计入
# U16c（作者决定；方案没有这一条，只报告的附加项）：n_extreme_10mad = |估计 − 中位数| > 10 × MAD（R 的 mad()，常数 1.4826）的重复数；
#   MAD = 0 时为 NA。只报告，不排除任何重复，其他指标的计算不变
performance <- function(est, truth, by = "version") {
  # est：每次重复每组一行（by 列, log_rho, se）；truth：每组一行（by 列, log_rho）
  tt <- truth[, c(by, "log_rho"), with = FALSE]; setnames(tt, "log_rho", "true")
  d <- merge(est, tt, by = by)
  d <- d[is.finite(log_rho) & is.finite(se)]
  d[, `:=`(lo = exp(log_rho - 1.96 * se), hi = exp(log_rho + 1.96 * se), cover = abs(log_rho - true) <= 1.96 * se)]
  d[, `:=`(v11 = classify_v11(lo, hi), dual = classify_dual(lo, hi))]
  pm <- function(p, n) sqrt(p * (1 - p) / n)
  d[, { n <- .N; es <- sd(log_rho); ms <- mean(se); cv <- mean(cover)
    pr <- c(changed = mean(v11 == "changed"), negligible = mean(v11 == "negligible"), uncertain = mean(v11 == "uncertain"),
            equivalent = mean(dual == "equivalent"), diff_within = mean(dual == "diff_within_margin"), diff_important = mean(dual == "diff_possibly_important"),
            inconclusive = mean(dual == "inconclusive"))
    c(list(n_rep = n, true_rho = exp(true[1]), bias = mean(log_rho - true), bias_mcse = es / sqrt(n), emp_se = es, emp_se_mcse = es / sqrt(2 * (n - 1)),
           mod_se = ms, mod_se_mcse = sd(se) / sqrt(n), se_ratio = ms / es, se_ratio_mcse = (ms / es) * sqrt(var(se^2) / (4 * n * ms^4) + 1 / (2 * (n - 1))),
           coverage = cv, coverage_mcse = pm(cv, n),
           n_extreme_10mad = { md <- stats::mad(log_rho); if (is.finite(md) && md > 0) sum(abs(log_rho - stats::median(log_rho)) > 10 * md) else NA_integer_ }),   # U16c：只报告
      setNames(as.list(pr), paste0("p_", names(pr))), setNames(as.list(pm(pr, n)), paste0("p_", names(pr), "_mcse"))) }, by = by]
}

# ---------- U11 第 5 项：相对效率（方案第 2 稿 §3.5）----------
# 每个版本自身的样条对比：logistic（协变量 + 暴露的限制性立方样条，节点固定 1.00 / 15.00 / 73.90），log OR(c 对 r)；
# 版本按起点平均（同模块 E 的 E1）。相对效率 = 版本自身对比在各次重复间的经验 SE ÷ 参照版本的经验 SE（> 1 表示版本的曲线更不精确）
# r 在登记前由模块 E 的设计计算选定（候选 5、10、15），所以三个候选都计算
T5_KNOTS <- c(1, 15, 73.9); T5_RS <- c(5, 10, 15); T5_CS <- c(30, 60)
# U16（待决定第 3 项）：sandwich = TRUE 时另给夹心 SE（与 estimate_rho 同法，按患者聚类）：se_lor = 该行自身对比（版本为起点平均）的 SE，
#   se_e1 = 「版本 − 参照」（E1 的 log 比值）的 SE（参照行为 NA）。sandwich = FALSE 时输出与 U15 相同。
#   失败的列记在 FAILREC$sp（继续拟合其余列，只为按版本计数；有任一失败仍返回 NULL）
spline_contrasts <- function(P, y, rows = seq_len(nrow(P$d)), sandwich = TRUE) {
  pts <- c(T5_RS, T5_CS); Bp <- Hmisc::rcspline.eval(pts, knots = T5_KNOTS, inclx = TRUE)
  RC <- CJ(r = T5_RS, c = T5_CS); D <- Bp[match(RC$c, pts), , drop = FALSE] - Bp[match(RC$r, pts), , drop = FALSE]
  FAILREC$sp <- character()
  one <- function(v) { X <- cbind(1, P$Z[rows, , drop = FALSE], Hmisc::rcspline.eval(P$d[[v]][rows], knots = T5_KNOTS, inclx = TRUE))
    b0 <- stab_snapshot(); f <- fitw(X, y[rows], n_expo = 2); if (is.null(f)) { fail_note("sp", v, b0); return(NULL) }
    k <- (ncol(X) - 1):ncol(X)
    ph <- if (sandwich) { W <- f$mu * (1 - f$mu); Ai <- solve(crossprod(X, X * W)); ((X * (y[rows] - f$mu)) %*% Ai[, k]) %*% t(D) } else NULL   # n × 对比数
    list(lor = drop(D %*% f$coef[k]), ph = ph) }
  R <- one(P$ref)
  E <- lapply(setNames(names(P$fams), names(P$fams)), function(fm) lapply(P$fams[[fm]], one))
  if (length(FAILREC$sp)) return(NULL)
  sd_cols <- function(M) sqrt(colSums(M^2))
  out <- list(RC[, c(list(version = "ref", r = r, c = c, lor = R$lor), if (sandwich) list(se_lor = sd_cols(R$ph), se_e1 = NA_real_))])
  for (fm in names(P$fams)) { Ef <- E[[fm]]
    phv <- if (sandwich) Reduce(`+`, lapply(Ef, `[[`, "ph")) / length(Ef) else NULL
    out[[fm]] <- RC[, c(list(version = fm, r = r, c = c, lor = rowMeans(do.call(cbind, lapply(Ef, `[[`, "lor")))), if (sandwich) list(se_lor = sd_cols(phv), se_e1 = sd_cols(phv - R$ph)))] }
  rbindlist(out)
}
# SP：各次重复的 spline_contrasts 结果加列 rep。MCSE 由对重复的 bootstrap（B 次，种子固定）得到
rel_efficiency <- function(SP, B = 500, seed = 20261401) {
  W <- dcast(SP, rep ~ version + r + c, value.var = "lor")
  keys <- unique(SP[, .(version, r, c)])
  emp <- function(w) vapply(seq_len(nrow(keys)), function(k) sd(w[[paste(keys$version[k], keys$r[k], keys$c[k], sep = "_")]]), numeric(1))
  se <- emp(W); set.seed(seed)
  bs <- replicate(B, emp(W[sample.int(nrow(W), nrow(W), replace = TRUE)]))
  refi <- match(paste("ref", keys$r, keys$c), paste(keys$version, keys$r, keys$c))
  out <- cbind(keys, emp_se = se)
  out[, `:=`(ref_emp_se = se[refi], rel_eff = se / se[refi], rel_eff_mcse = apply(bs / bs[refi, , drop = FALSE], 1, sd), n_rep = nrow(W))]
  out[]
}

# ---------- U12：主要效率指标 RE_v（方案第 3 稿 §3.5）----------
# RE_v = (ψ_v / SE_v)² ÷ (ψ_ref / SE_ref)²：ψ 为该版本自身样条对比的真值（叠加 K 份结局后拟合），SE 为各重复之间的经验 SE。
# 即期望 Wald χ² 之比，同时反映对比被压缩与估计的波动；RE = 0.8 约相当于保留 80% 患者的信息。M0 下不定义（ψ_ref = 0）。
# 原来的 SE 之比（rel_efficiency）保留为辅助指标。
spline_truth <- function(P, prob, K = 200, seed) {
  set.seed(seed); n <- nrow(P$d); Y <- rbinom(n * K, 1, rep(prob, K))      # 与 truth_stack 相同的抽样方式：同一种子给出同一叠加数据
  PS <- P; PS$d <- P$d[rep(seq_len(n), K)]; PS$Z <- P$Z[rep(seq_len(n), K), , drop = FALSE]
  sc <- spline_contrasts(PS, Y, sandwich = FALSE); if (is.null(sc)) stop("叠加数据上的样条拟合失败"); setnames(sc, "lor", "psi"); sc[]
}
rel_eff_wald <- function(SP, truth, B = 500, seed = 20261403) {
  keys <- unique(SP[, .(version, r, c)]); keys <- merge(keys, truth[, .(version, r, c, psi)], by = c("version", "r", "c"))
  W <- dcast(SP, rep ~ version + r + c, value.var = "lor"); nm <- paste(keys$version, keys$r, keys$c, sep = "_")
  refi <- match(paste("ref", keys$r, keys$c), paste(keys$version, keys$r, keys$c))
  re_of <- function(w) { se <- vapply(nm, function(k) sd(w[[k]]), numeric(1)); z2 <- (keys$psi / se)^2; list(se = se, re = z2 / z2[refi]) }
  o <- re_of(W); set.seed(seed)
  bs <- replicate(B, re_of(W[sample.int(nrow(W), nrow(W), replace = TRUE)])$re)
  out <- cbind(keys, emp_se = o$se, RE = o$re, RE_mcse = apply(bs, 1, sd), se_ratio = o$se / o$se[refi], psi_ratio = keys$psi / keys$psi[refi], n_rep = nrow(W))
  out[abs(psi[refi]) < 1e-12, `:=`(RE = NA_real_, RE_mcse = NA_real_)]      # ψ_ref = 0（如 M0）：不定义
  out[]
}

# ---------- U13：主要效率指标 RE_lin（方案第 4 稿 §3.5）----------
# RE_lin,v = (θ_v / SE_v)² ÷ (θ_ref / SE_ref)²：θ 为线性工作模型每 10 分钟 log OR 的真值（truth_stack，叠加 200 份；版本为起点平均），
# SE 为各重复之间的经验 SE。Wald 统计量不随暴露的平移和缩放而变，所以 RE_lin 只反映处理造成的信息损失。M0 下不定义（θ_ref = 0）。
# EST：各次重复的 estimate_rho() 结果加列 rep（每个版本一行，含 theta_v、theta_ref）；TR：truth_stack() 的结果
rel_eff_lin <- function(EST, TR, B = 500, seed = 20261404) {
  vs <- unique(EST$version); W <- dcast(EST, rep ~ version, value.var = "theta_v")
  W <- merge(W, unique(EST[, .(rep, ref = theta_ref)]), by = "rep")
  th <- c(setNames(TR$theta_v[match(vs, TR$version)], vs), ref = TR$theta_ref[1])
  re_of <- function(w) { se <- vapply(c(vs, "ref"), function(k) sd(w[[k]]), numeric(1)); z2 <- (th / se)^2; list(se = se, re = z2 / z2[["ref"]]) }
  o <- re_of(W); set.seed(seed); bs <- replicate(B, re_of(W[sample.int(nrow(W), nrow(W), replace = TRUE)])$re)
  out <- data.table(version = c(vs, "ref"), theta_true = th, emp_se = o$se, RE_lin = o$re, RE_lin_mcse = apply(bs, 1, sd), se_ratio = o$se / o$se[["ref"]],
                    theta_ratio = th / th[["ref"]], n_rep = nrow(W))
  if (abs(th[["ref"]]) < 1e-12) out[, `:=`(RE_lin = NA_real_, RE_lin_mcse = NA_real_)]
  out[]
}
