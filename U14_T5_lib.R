# ============================================================
# U14：模块 F 的补全（方案 v2 第 5 / 6 稿 §3.2、§3.5、§3.7；代码冻结之前）。不读取任何结局（断言）。
#   1. P3、P4 的人群加载（load_P34）：人群、各版本各起点的暴露取 T8a 已构建的结果（load_full），机制成分取 U10_T5_components.R 的结果；
#      断言人数一致、成分的总分钟数与 T8a 参照指标逐例一致。协变量：年龄、性别、ASA、log 手术时长；缺失 > 5% 的不用，其余完整病例（§3.2）
#   2. 逐起点 RE_lin（§3.5 次要指标）
#   3. 可续跑的 β 校准与叠加真值（§3.7）：每一步只做一次模型拟合，每步结果存文件；已完成的步骤不重做
# 需先 source：config.R、U_moduleA_engine.R、U_vitaldb_prep.R、U9_tools.R、U9b_lib.R、U9b_lib_analysis.R、U10_outcome_guard.R、U10_T5_lib.R、U11_gamma.R
# U16c：β 校准的求值缓存与叠加真值步骤改用 safe_save()（U16_io.R：写后读回核对，> 5 MB 不压缩），只改 I/O
# ============================================================
if (!exists("safe_save")) source("U16_io.R")
P34_COVS <- c("age", "female", "asa3", "log_dur")
P34_N <- c(P3 = 8292L, P4 = 3325L)
# 由 U14_P34_covariates.R 按 §3.2 规则（只看协变量）确定并记入 deviations.md 的结果；load_P34 每次加载都重新按规则计算，与此不符即停止
P34_USE <- list(P3 = c("age", "female", "asa3", "log_dur"), P4 = c("age", "female", "asa3", "log_dur"))   # U14：两个人群四个协变量缺失都 ≤ 5%（deviations.md）
P34_NFINAL <- c(P3 = 8279L, P4 = 3247L)

p34_base <- function(code) {
  stopifnot(code %in% c("P3", "P4"))
  C <- load_full(if (code == "P3") "MOVER" else "VitalDB"); stopifnot(C$n == P34_N[[code]], length(C$ids) == C$n)
  co <- C$cov
  if (code == "P3") {
    cols <- c("LOG_ID", "SEX"); assert_no_outcome(cols, OUTCOME_FIELDS_MOVER)
    sx <- unique(fread(find_file("patient_information"), select = cols, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
    female <- sx[match(C$ids, LOG_ID), fifelse(SEX == "Female", 1L, fifelse(SEX == "Male", 0L, NA_integer_))]
  } else {
    cols <- c("caseid", "sex"); assert_no_outcome(cols, OUTCOME_FIELDS_VITAL)
    sx <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = cols, na.strings = NA_STRINGS)
    female <- sx[match(as.integer(C$ids), caseid), fifelse(sex == "F", 1L, fifelse(sex == "M", 0L, NA_integer_))]
  }
  age <- suppressWarnings(as.numeric(fifelse(grepl("^>", as.character(co$age)), "99", as.character(co$age))))
  d <- data.table(LOG_ID = C$ids, age = age, female = female, asa3 = factor(co$asa3, levels = c("1-2", "3", "4-5")), log_dur = co$log_dur)
  list(C = C, d = d)
}
p34_rule <- function(d) {
  miss_n <- vapply(P34_COVS, function(v) sum(is.na(d[[v]])), numeric(1)); miss <- miss_n / nrow(d)
  use <- P34_COVS[miss <= 0.05]
  list(miss = miss, miss_n = miss_n, use = use, n_all = nrow(d), n_final = sum(complete.cases(d[, use, with = FALSE])))
}
p34_covariates <- function(code) p34_rule(p34_base(code)$d)

load_P34 <- function(code) {
  b <- p34_base(code); C <- b$C; d <- b$d; rl <- p34_rule(d)
  if (is.null(P34_USE[[code]])) stop(code, "：协变量的使用规则尚未记录（先运行 U14_P34_covariates.R 并写入 deviations.md）")
  if (!identical(rl$use, P34_USE[[code]]) || rl$n_final != P34_NFINAL[[code]]) stop(code, "：按 §3.2 规则重新计算的协变量或人数与记录不符")
  comp <- readRDS(if (code == "P3") file.path(LOCAL_DIR, "U10_T5_components_P3.rds") else file.path("vitaldb_local", "U10_T5_components_P4.rds"))
  stopifnot(nrow(comp) == C$n, setequal(comp$LOG_ID, C$ids)); comp <- comp[match(C$ids, LOG_ID)]
  if (!same_num(comp$total, C$X, 1e-9)) stop(code, "：机制成分的总分钟数与 T8a 参照指标不一致")
  refc <- paste0(C$ref, "_0"); E <- data.table(LOG_ID = C$ids); set(E, j = refc, value = C$X)
  for (v in names(C$W)) for (p in colnames(C$W[[v]])) set(E, j = paste0(v, "_", p), value = C$W[[v]][, p])
  dd <- merge(merge(d, E, by = "LOG_ID"), comp, by = "LOG_ID")
  dd <- dd[complete.cases(dd[, rl$use, with = FALSE])]; stopifnot(nrow(dd) == P34_NFINAL[[code]])
  vcols <- setdiff(grep("_[0-9]+$", names(E), value = TRUE), refc)
  list(code = code, d = dd, ref = refc, fams = split(vcols, sub("_[0-9]+$", "", vcols)),
       Z = model.matrix(as.formula(paste("~", paste(rl$use, collapse = " + "))), data = dd)[, -1, drop = FALSE])
}

# ---------- 逐起点 RE_lin（§3.5 次要指标）----------
# 每个版本、每个起点单独计算 RE_lin = (θ_vp / SE_vp)² ÷ (θ_ref / SE_ref)²，再对起点取平均
# ECOL：各次重复的逐列 θ（列名 = 数据列，如 D3_0；含参照列），加列 rep；TCOL：叠加真值的逐列 θ（命名向量）
rel_eff_lin_phase <- function(ECOL, TCOL, P, B = 500, seed = 20261405) {
  cols <- c(P$ref, unlist(P$fams, use.names = FALSE))
  re_of <- function(w) { se <- vapply(cols, function(k) sd(w[[k]]), numeric(1)); z2 <- (TCOL[cols] / se)^2; z2 / z2[[P$ref]] }
  avg <- function(r) vapply(names(P$fams), function(fm) mean(r[P$fams[[fm]]]), numeric(1))
  o <- avg(re_of(ECOL)); set.seed(seed); bs <- replicate(B, avg(re_of(ECOL[sample.int(nrow(ECOL), nrow(ECOL), replace = TRUE)])))
  out <- data.table(version = names(P$fams), n_phase = vapply(P$fams, length, integer(1)), RE_lin_phase = o, RE_lin_phase_mcse = apply(matrix(bs, nrow = length(o)), 1, sd))
  if (abs(TCOL[[P$ref]]) < 1e-12) out[, `:=`(RE_lin_phase = NA_real_, RE_lin_phase_mcse = NA_real_)]
  out[]
}
theta_cols <- function(P, y, rows = seq_len(nrow(P$d))) {                       # 每个数据列单独的线性工作模型 θ（不算夹心）
  cols <- c(P$ref, unlist(P$fams, use.names = FALSE))
  vapply(setNames(cols, cols), function(v) { X <- design(P, v, rows = rows); f <- fitw(X, y[rows]); if (is.null(f)) NA_real_ else unname(f$coef[ncol(X)]) }, numeric(1))
}

# ---------- 叠加数据上的拟合（β 校准与真值；U14）----------
# 叠加数据（数十万到上百万行）上的大样本计算：机制强（如 β 达到上限）时，少数长暴露者的模拟结局概率接近 0 或 1，
# glm.fit 会给出「fitted probabilities numerically 0 or 1 occurred」警告，但拟合已收敛、系数有限。这里接受这种拟合；
# 其他任何警告、不收敛或暴露系数为 NA 仍算失败。每个重复的分析（estimate_rho 等）仍用 v1.1 的规则（任何警告都算失败），不变
OK_STACK_WARN <- "fitted probabilities numerically 0 or 1 occurred"
# 分离检查（一律进行）：从当前估计出发、用更严的收敛标准再拟合一次；真正的极大似然估计稳定（暴露系数几乎不变），
# 完全或准完全分离时系数会继续增大 → 判为失败（tests/test_U14.R E2）
fitw_stack <- function(X, y, n_expo = 1) { bad <- FALSE; okw <- FALSE
  f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(w) {
    if (grepl(OK_STACK_WARN, conditionMessage(w), fixed = TRUE)) okw <<- TRUE else bad <<- TRUE; invokeRestart("muffleWarning") })
  k <- (ncol(X) - n_expo + 1):ncol(X); if (!f$converged || bad || anyNA(f$coefficients[k])) return(NULL)
  if (!stab_ok(X, y, f$coefficients, k)) return(NULL)                               # 稳定性检查一律进行（U15 起用共用的 U15_stability.R::stab_ok，规则相同）
  cf <- f$coefficients; cf[is.na(cf)] <- 0; list(coef = cf, mu = f$fitted.values) }
stack_theta_ref_s <- function(P, prob, K, seed) {                               # 同 stack_theta_ref()，只是拟合用 fitw_stack
  set.seed(seed); n <- nrow(P$d); Y <- rbinom(n * K, 1, rep(prob, K))
  X <- design(P, P$ref); XX <- X[rep(seq_len(n), K), , drop = FALSE]
  f <- fitw_stack(XX, Y); if (is.null(f)) NA_real_ else unname(f$coef[ncol(X)])
}

# ---------- 可续跑的 β 校准（§3.7）----------
# 与 calibrate_beta() 相同的求根过程（同一函数、同一区间与容差），只是每次求值（= 一次叠加数据上的模型拟合）都存文件；
# 再次运行时同一 β 的求值直接读文件，所以中断后从断点继续，结果与一次跑完逐位相同
calibrate_beta_steps <- function(P, m, target_or, gamma, dir, tag, K = 100, seed = 20261012) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  eta0 <- lin_cov(P, gamma)
  if (m == "M0") return(list(beta = 0, alpha = alpha_for(eta0), capped = FALSE, achieved_or = NA_real_, n_fit = 0L))
  comp <- comp_vec(P, m); nfit <- 0L
  g <- function(b) { f <- file.path(dir, sprintf("%s_cal_%s.rds", tag, sprintf("%a", b)))       # 文件名用 β 的十六进制精确表示
    if (file.exists(f)) return(readRDS(f)$g)
    a <- alpha_for(eta0 + b * comp); val <- stack_theta_ref_s(P, plogis(a + eta0 + b * comp), K, seed) - log(target_or); nfit <<- nfit + 1L
    if (is.na(val)) stop("β = ", b, " 时叠加数据上的拟合失败（不写缓存）")                # 失败的求值不缓存，避免把瞬时错误永久重用
    safe_save(list(b = b, g = val), f); val }                                           # U16c：写后读回核对
  if (g(BETA_CAP) < 0) { a <- alpha_for(eta0 + BETA_CAP * comp)
    return(list(beta = BETA_CAP, alpha = a, capped = TRUE, achieved_or = exp(g(BETA_CAP) + log(target_or)), n_fit = nfit)) }
  b <- uniroot(g, c(0, BETA_CAP), tol = 1e-6)$root; a <- alpha_for(eta0 + b * comp)
  list(beta = b, alpha = a, capped = FALSE, achieved_or = exp(g(b) + log(target_or)), n_fit = nfit)
}

# ---------- 可续跑的叠加真值（§3.7）----------
# 与 truth_stack() + spline_truth() 相同的叠加数据（同一种子，叠加结局每步重新生成，逐位相同），拆成步骤：
#   每个数据列（参照与各版本各起点）的线性拟合（θ 与夹心影响量）、≥15 分钟二分拟合、样条拟合，各一步。
# 影响量（逐行）只存在本地目录 local_dir（derived_local / vitaldb_local 之下），汇总结果与步骤记录存 dir
truth_steps_list <- function(P) { cols <- c(P$ref, unlist(P$fams, use.names = FALSE))
  rbind(data.table(kind = "lin", col = cols), data.table(kind = "bin", col = cols), data.table(kind = "spl", col = cols)) }
truth_step <- function(P, prob, K, seed, kind, v, local_dir, tag) {
  f <- file.path(local_dir, sprintf("%s_truth_%s_%s.rds", tag, kind, v)); if (file.exists(f) && !isTRUE(readRDS(f)$fail)) return(invisible(FALSE))   # 失败的步骤不视为已完成
  set.seed(seed); n <- nrow(P$d); Y <- rbinom(n * K, 1, rep(prob, K))
  PS <- P; PS$d <- P$d[rep(seq_len(n), K), v, with = FALSE]; PS$Z <- P$Z[rep(seq_len(n), K), , drop = FALSE]   # 只叠加这一步需要的列（省内存）
  out <- if (kind == "lin") { X <- design(PS, v); fw <- fitw_stack(X, Y); if (is.null(fw)) list(fail = TRUE) else {
      W <- fw$mu * (1 - fw$mu); Ai <- solve(crossprod(X, X * W)); list(fail = FALSE, theta = unname(fw$coef[ncol(X)]), phi = drop((X * (Y - fw$mu)) %*% Ai[, ncol(X)])) } }
    else if (kind == "bin") { X <- design(PS, v, binary = TRUE); fw <- fitw_stack(X, Y)
      if (is.null(fw)) list(fail = TRUE, psi = NA_real_) else {                      # U16：另存该列 ψ 的夹心 SE（只存标量，用于真值 MCSE 的上界）
        W <- fw$mu * (1 - fw$mu); Ai <- solve(crossprod(X, X * W))
        list(fail = FALSE, psi = unname(fw$coef[length(fw$coef)]), se = sqrt(sum(drop((X * (Y - fw$mu)) %*% Ai[, ncol(X)])^2))) } }
    else { pts <- c(T5_RS, T5_CS); Bp <- Hmisc::rcspline.eval(pts, knots = T5_KNOTS, inclx = TRUE); RC <- CJ(r = T5_RS, c = T5_CS)
      D <- Bp[match(RC$c, pts), , drop = FALSE] - Bp[match(RC$r, pts), , drop = FALSE]
      X <- cbind(1, PS$Z, Hmisc::rcspline.eval(PS$d[[v]], knots = T5_KNOTS, inclx = TRUE)); fw <- fitw_stack(X, Y, n_expo = 2)
      if (is.null(fw)) list(fail = TRUE, lor = NULL, RC = RC) else { k <- (ncol(X) - 1):ncol(X)   # U16：另存各对比的夹心 SE（向量，用于真值 MCSE 的上界）
        W <- fw$mu * (1 - fw$mu); Ai <- solve(crossprod(X, X * W))
        list(fail = FALSE, lor = drop(D %*% fw$coef[k]), RC = RC, se = sqrt(colSums((((X * (Y - fw$mu)) %*% Ai[, k]) %*% t(D))^2))) } }
  safe_save(out, f); invisible(TRUE)                                                # U16c：写后读回核对（> 5 MB 不压缩）
}
# 汇总全部步骤，给出与 truth_stack()（truth_mcse、kappa 等）与 spline_truth() 相同格式的结果，另加逐列 θ
truth_assemble <- function(P, local_dir, tag) {
  rd <- function(kind, v) readRDS(file.path(local_dir, sprintf("%s_truth_%s_%s.rds", tag, kind, v)))
  cols <- c(P$ref, unlist(P$fams, use.names = FALSE))
  L <- lapply(setNames(cols, cols), function(v) rd("lin", v)); if (any(vapply(L, `[[`, logical(1), "fail"))) stop("叠加数据上的线性拟合失败")
  th <- vapply(L, `[[`, numeric(1), "theta"); bin <- vapply(cols, function(v) rd("bin", v)$psi, numeric(1))
  T <- rbindlist(lapply(names(P$fams), function(fm) { vs <- P$fams[[fm]]
    data.table(version = fm, log_rho = mean(th[vs]) - th[[P$ref]], truth_mcse = sqrt(sum((Reduce(`+`, lapply(vs, function(v) L[[v]]$phi)) / length(vs) - L[[P$ref]]$phi)^2)),
               theta_v = mean(th[vs]), theta_ref = th[[P$ref]], log_psi_ratio = mean(bin[vs]) - bin[[P$ref]]) }))
  T[, kappa := ifelse(abs(theta_ref) > 1e-8, theta_v / theta_ref, NA_real_)]
  # U16（待决定第 3 项 B 组）：κ 真值的 MCSE（delta 法：逐行影响量 (φ̄_v − κ·φ_ref) / θ_ref，用已存的线性影响量）；
  #   ψ 比值与样条对比真值的 MCSE 上界：各起点 SE 的平均 + 参照的 SE（三角不等式；只存了各列自身的 SE）
  bse <- vapply(cols, function(v) { z <- rd("bin", v)$se; if (is.null(z)) NA_real_ else z }, numeric(1))
  T[, `:=`(kappa_mcse = vapply(version, function(fm) { vs <- P$fams[[fm]]; th_r <- th[[P$ref]]; if (abs(th_r) <= 1e-8) return(NA_real_)
                                 k <- mean(th[vs]) / th_r; sqrt(sum(((Reduce(`+`, lapply(vs, function(v) L[[v]]$phi)) / length(vs) - k * L[[P$ref]]$phi) / th_r)^2)) }, numeric(1)),
           psi_mcse_bound = vapply(version, function(fm) mean(bse[P$fams[[fm]]]) + bse[[P$ref]], numeric(1)))]
  S <- lapply(setNames(cols, cols), function(v) rd("spl", v))
  sp <- if (any(vapply(S, `[[`, logical(1), "fail"))) NULL else {
    sse <- function(v) if (is.null(S[[v]]$se)) rep(NA_real_, length(S[[v]]$lor)) else S[[v]]$se
    RC <- S[[1]]$RC; out <- list(RC[, .(version = "ref", r, c, psi = S[[P$ref]]$lor, psi_mcse_bound = sse(P$ref), e1_mcse_bound = NA_real_)])
    for (fm in names(P$fams)) { mse <- rowMeans(do.call(cbind, lapply(P$fams[[fm]], sse)))
      out[[fm]] <- RC[, .(version = fm, r, c, psi = rowMeans(do.call(cbind, lapply(P$fams[[fm]], function(v) S[[v]]$lor))), psi_mcse_bound = mse, e1_mcse_bound = mse + sse(P$ref))] }
    rbindlist(out) }
  list(truth = T, spline_truth = sp, theta_col = th)
}
