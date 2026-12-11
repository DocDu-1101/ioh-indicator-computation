# ============================================================
# U27 共用函数（2026-10-21 夜）：确认方案 C1 的把握度模拟 v2（只用模拟结局；人群 C 只用暴露与协变量）。供 R/U27_power.R、R/U27_report.R 与 tests/test_U27.R 使用
# 不读取任何结局；不打印任何行级数据
# ============================================================
suppressPackageStartupMessages({ library(data.table); library(logistf) })
STAB_TOL <- 1e-6                                                                   # v2.0 稳定性检查的阈值（U15_stability.R 原值）
ALPHA <- 0.05
HY <- c("CH1", "CH2", "CH3a", "CH3b")
C_COLS <- c("H1", "age", "female", "asa3", "g8", "big", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "neo_any3", "nonelective")   # 人群 C 只读这些列（暴露与协变量）
BASE_SEED <- 27000000L                                                             # 情景 s 第 r 次重复的种子 = 27,000,000 + 10,000 × s + r
rep_seed <- function(s, r) BASE_SEED + 10000L * as.integer(s) + as.integer(r)

# ---------- 情景（作者指令原样；事先固定）----------
R2_MAIN <- 104 / 1966; R3_MAIN <- 68 / 1966                                         # 已披露的边际比例
R2_R0 <- 64 / 729; R3_R0 <- 29 / 730                                               # R0：非回家出院、回手术室
mk <- function(s, id, label, or1 = 1.08, step1 = 1, or2 = 1.08, or3 = 1.08, r2 = R2_MAIN, r3 = R3_MAIN, rho = 0.2, null = "", kind = "敏感性")
  data.table(s = s, id = id, label = label, or1 = or1, step1 = step1, or2 = or2, or3 = or3, r2 = r2, r3 = r3, rho = rho, null = null, kind = kind)
SCEN <- rbind(
  mk(1, "S01", "主要情景", kind = "主要"),
  mk(2, "S02", "三个 OR 都为 1.05", or1 = 1.05, or2 = 1.05, or3 = 1.05),
  mk(3, "S03", "三个 OR 都为 1.10", or1 = 1.10, or2 = 1.10, or3 = 1.10),
  mk(4, "S04", "O2、O3 事件率 = 0.75 × R0", r2 = 0.75 * R2_R0, r3 = 0.75 * R3_R0),
  mk(5, "S05", "O2、O3 事件率 = 1 × R0", r2 = R2_R0, r3 = R3_R0),
  mk(6, "S06", "O2、O3 事件率 = 1.25 × R0", r2 = 1.25 * R2_R0, r3 = 1.25 * R3_R0),
  mk(7, "S07", "相关 = 0", rho = 0),
  mk(8, "S08", "相关 = 0.4", rho = 0.4),
  mk(9, "S09", "O1 只有阶跃：≥15 分钟 OR 1.3", or1 = 1, step1 = 1.3, null = "CH2", kind = "阶跃"),
  mk(10, "S10", "O1 只有阶跃：≥15 分钟 OR 1.5", or1 = 1, step1 = 1.5, null = "CH2", kind = "阶跃"),
  mk(11, "S11", "原假设：三个 OR 都为 1", or1 = 1, or2 = 1, or3 = 1, null = "CH1,CH2,CH3a,CH3b", kind = "原假设"),
  mk(12, "S12", "部分原假设：只有 O1 有关联", or2 = 1, or3 = 1, null = "CH3a,CH3b", kind = "原假设"),
  mk(13, "S13", "部分原假设：O1、O2 有关联，O3 没有", or3 = 1, null = "CH3b", kind = "原假设"))
RUN_ORDER <- c("S01", "S09", "S10", "S11", "S12", "S13", "S02", "S03", "S04", "S05", "S06", "S07", "S08")   # 指令：主要 → 原假设与阶跃 → 其余

# ---------- logistic：v1.1 失败规则 + v2.0 稳定性检查（与 U12_lib.R::fit_glm、U15_stability.R::stab_ok 相同的判定）----------
#   失败：不收敛、有警告、暴露系数缺失（v1.1）；或从收敛值出发以 epsilon = 1e-14、maxit = 200 再拟合，暴露系数的相对变动 > 1e-6（v2.0）
fit_logit <- function(X, y, k) {
  warn <- FALSE
  f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
  if (!f$converged || warn || anyNA(f$coefficients[k])) return(list(ok = FALSE, why = "v11"))
  st <- f$coefficients; st[is.na(st)] <- 0
  f2 <- suppressWarnings(glm.fit(X, y, family = binomial(), start = st, control = glm.control(epsilon = 1e-14, maxit = 200)))
  if (!(all(is.finite(f2$coefficients[k])) && max(abs(f2$coefficients[k] - f$coefficients[k]) / pmax(1, abs(f$coefficients[k]))) <= STAB_TOL)) return(list(ok = FALSE, why = "stab"))
  cf <- f$coefficients; cf[is.na(cf)] <- 0
  list(ok = TRUE, why = "", coef = cf, dev = f$deviance, mu = f$fitted.values) }
wald_p <- function(f, X, j) { W <- f$mu * (1 - f$mu); V <- tryCatch(solve(crossprod(X, X * W)), error = function(e) NULL)
  if (is.null(V) || !is.finite(V[j, j]) || V[j, j] <= 0) return(NA_real_); 2 * pnorm(-abs(f$coef[j] / sqrt(V[j, j]))) }
# ---------- Firth：logistf 1.26.1；P 值为 profile（惩罚）似然比检验（pl = TRUE，只为 test 变量算 CI）----------
#   失败：出错；完整模型没有达到 logistf 自身的收敛标准（conv 三项：对数似然变化 > lconv、最大 |score| > gconv、最大 |Δβ| > xconv，或迭代达到 maxit）；
#         P 值所用的约束模型（暴露系数 = 0）迭代达到 maxit；或系数、P 值不是有限值
#   警告（logistf 的「fitted probabilities numerically 0 or 1」、profile CI 不收敛等）本身不算失败：检验只用点估计与 P，不用 CI；有警告的拟合另行计数
firth_fit <- function(D, y, test) {
  D$y__ <- y; nw <- 0L; k <- match(test, c("(Intercept)", setdiff(names(D), "y__")))
  f <- tryCatch(withCallingHandlers(logistf(y__ ~ ., data = D, pl = TRUE, plconf = k), warning = function(w) { nw <<- nw + 1L; invokeRestart("muffleWarning") }),
                error = function(e) NULL)
  if (is.null(f)) return(list(ok = FALSE, why = "error"))
  ct <- f$control; cv <- unname(f$conv); it <- unname(f$iter[1]); itn <- tryCatch(unname(f$pl.iter[k, "Null model"]), error = function(e) NA_real_)
  b <- unname(coef(f)[test]); p <- unname(f$prob[test])
  conv_ok <- length(cv) == 3 && all(is.finite(cv)) && cv[1] <= ct$lconv && cv[2] <= ct$gconv && cv[3] <= ct$xconv && it < ct$maxit && is.finite(itn) && itn < ct$maxit
  if (!conv_ok || !is.finite(b) || !is.finite(p)) return(list(ok = FALSE, why = "firth"))
  list(ok = TRUE, b = b, p = p, warn = nw > 0) }
# 本机 R 进程会随机出现与数据无关的运行错误（locked binding 等）：同一拟合最多重做 3 次；三次都出错才记为失败
#   （拟合函数已把模型问题转为 ok = FALSE，不会抛错；这里只拦截意外的运行错误，并计数）
N_RETRY <- 0L
safe <- function(fun) { for (a in 1:3) { r <- tryCatch(fun(), error = function(e) NULL); if (!is.null(r)) return(r); N_RETRY <<- N_RETRY + 1L }; list(ok = FALSE, why = "error") }

# ---------- 人群 C 与设计矩阵 ----------
load_C <- function(path) {
  d <- data.table::as.data.table(arrow::read_parquet(path, col_select = tidyselect::all_of(C_COLS)))
  # 身份核对：与 output_safe/C0b_exposure_r3.md 第 7 节一致（n = 1,690；>15 分钟 516；>30 分钟 264；>60 分钟 88；中位数 7）
  stopifnot(identical(names(d), C_COLS), nrow(d) == 1690, !anyNA(d), sum(d$H1 > 15) == 516, sum(d$H1 > 30) == 264, sum(d$H1 > 60) == 88, median(d$H1) == 7)
  d }
make_design <- function(d) {
  d <- copy(d); d[, `:=`(g8 = factor(g8), big = factor(big), asa3 = factor(asa3, levels = c("1-2", "3", "4-5")))]
  Xf <- model.matrix(~ age + female + asa3 + g8 + mis + log_dur + dx_htn + dx_dm + dx_ckd + dx_anemia + neo_any3 + nonelective, data = d)   # 截距 + 19；加暴露 = 完整集 20 df
  Xc <- model.matrix(~ age + asa3 + log_dur + mis + big, data = d)                                                                         # 截距 + 8；加暴露 = 核心集 9 df
  SHm <- cbind(age = d$age, female = d$female, asa3_3 = as.numeric(d$asa3 == "3"), asa3_45 = as.numeric(d$asa3 == "4-5"), mis = d$mis, log_dur = d$log_dur,
               dx_htn = d$dx_htn, dx_dm = d$dx_dm, dx_ckd = d$dx_ckd, dx_anemia = d$dx_anemia)
  stopifnot(ncol(Xf) == 20, ncol(Xc) == 9, !anyNA(Xf), !anyNA(Xc), qr(Xf)$rank == 20, qr(Xc)$rank == 9)
  Df <- as.data.frame(Xf[, -1]); names(Df) <- sprintf("f%02d", seq_along(Df))         # Firth 用：列名改为 ASCII（术式组名含中文与「/」），只改名不改内容
  Dc <- as.data.frame(Xc[, -1]); names(Dc) <- sprintf("c%02d", seq_along(Dc))
  list(Xf = Xf, Xc = Xc, Df = Df, Dc = Dc, SH = SHm, x10 = d$H1 / 10, i15 = as.numeric(d$H1 >= 15), g8 = as.character(d$g8), n = nrow(d)) }

# ---------- 结局概率：截距校准 ----------
#   O1：logit p = a_g（每个术式组一个）+ 共有协变量 × R0 主分析完整模型的系数 + log(OR1) × 分钟/10 + log(阶跃 OR) × I(≥15)；恶性肿瘤、非择期效应 = 0
#       a_g 使该组的期望事件比例 = 25%（在该组病人的协变量与暴露上数值求解）
#   O2、O3：logit p = a + 共有协变量 × R0 系数（O2：U24 H3 R0 归类完整模型；O3：U24b H2c Firth）+ log(OR) × 分钟/10；术式组与 R0 没有的协变量效应 = 0
#       共同截距 a 使人群 C 上的期望边际比例 = 目标事件率
solve_a <- function(lp, target) uniroot(function(a) mean(plogis(a + lp)) - target, c(-40, 40), tol = 1e-12)$root
scen_probs <- function(DS, CF, sc) {
  sh <- colnames(DS$SH); stopifnot(all(sh %in% names(CF$O1)), all(sh %in% names(CF$O2)), all(sh %in% names(CF$O3)))
  l1 <- drop(DS$SH %*% CF$O1[sh]) + log(sc$or1) * DS$x10 + log(sc$step1) * DS$i15
  l2 <- drop(DS$SH %*% CF$O2[sh]) + log(sc$or2) * DS$x10
  l3 <- drop(DS$SH %*% CF$O3[sh]) + log(sc$or3) * DS$x10
  a1 <- vapply(split(l1, DS$g8), solve_a, 0, target = 0.25)
  a2 <- solve_a(l2, sc$r2); a3 <- solve_a(l3, sc$r3)
  list(p1 = plogis(unname(a1[DS$g8]) + l1), p2 = plogis(a2 + l2), p3 = plogis(a3 + l3), a1 = a1, a2 = a2, a3 = a3, rho = sc$rho) }
# 相关结局：每名病人一个共同潜变量 U ~ N(0,1)；Z_j = √ρ·U + √(1−ρ)·E_j（E_j 独立 N(0,1)），任意两个 Z 的相关 = ρ；
#   Y_j = 1{Φ(Z_j) < p_ij}，所以每个结局的边际概率正好是 p_ij（高斯 copula）
gen_y <- function(PR, n) {
  U <- rnorm(n); E <- matrix(rnorm(3 * n), n); Z <- sqrt(PR$rho) * U + sqrt(1 - PR$rho) * E
  (pnorm(Z) < cbind(PR$p1, PR$p2, PR$p3)) * 1L }

# ---------- 一次重复：生成三个结局并做四个检验 ----------
#   返回一行：事件数；每个假设的状态（ok／skip／fail）、P、方向、方法、调整集；logistic 失败的原因（v11／stab）；跳过假设的探索性 Firth 估计；结局间的 phi 相关
pick_set <- function(ev) if (ev >= 200) "full" else if (ev >= 45) "core" else "skip"
one_rep <- function(DS, PR, seed) {
  set.seed(seed); Y <- gen_y(PR, DS$n); y1 <- Y[, 1]; y2 <- Y[, 2]; y3 <- Y[, 3]
  o <- list(seed = seed, e1 = sum(y1), e2 = sum(y2), e3 = sum(y3),
            phi12 = suppressWarnings(cor(y1, y2)), phi13 = suppressWarnings(cor(y1, y3)), phi23 = suppressWarnings(cor(y2, y3)),
            why1 = "", why2a = "", why2b = "", why3a = "", x3a_b = NA_real_, x3a_p = NA_real_, x3b_b = NA_real_, x3b_p = NA_real_, n_fwarn = 0L)
  put <- function(h, st, p = NA_real_, pos = NA, method = "", set = "") { o[[paste0("st_", h)]] <<- st; o[[paste0("p_", h)]] <<- p; o[[paste0("pos_", h)]] <<- pos
    o[[paste0("m_", h)]] <<- method; o[[paste0("set_", h)]] <<- set }
  fw <- function(g) { if (isTRUE(g$warn)) o$n_fwarn <<- o$n_fwarn + 1L; g }                   # 有警告但没有失败的 Firth 拟合计数
  firth_put <- function(h, g, set, method = "Firth") { fw(g); if (isTRUE(g$ok)) put(h, "ok", g$p, g$b > 0, method, set) else put(h, "fail", NA_real_, NA, method, set) }
  # CH1：O1，完整集，logistic Wald；失败（v1.1 或稳定性检查）→ Firth（完整集）
  X1 <- cbind(DS$Xf, x10 = DS$x10); k1 <- ncol(X1)
  f1 <- safe(function() fit_logit(X1, y1, k1)); o1_firth <- !isTRUE(f1$ok); o$why1 <- if (o1_firth) f1$why else ""
  if (!o1_firth) { p <- wald_p(f1, X1, k1); if (is.na(p)) put("CH1", "fail", method = "logistic", set = "full") else put("CH1", "ok", p, f1$coef[k1] > 0, "logistic", "full")
  } else firth_put("CH1", safe(function() firth_fit(cbind(DS$Df, x10 = DS$x10), y1, "x10")), "full")
  # CH2：a = I(≥15) + 完整集；b = a + 分钟/10；b 对 a 的似然比检验（1 df）；分钟系数须为正
  #   O1 改用 Firth（CH1 的 logistic 失败，或 a、b 的 logistic 失败）→ a、b 都用 Firth，惩罚似然比检验；Firth 的 a、b 任一失败 → 已检验、未确认
  #   惩罚似然比检验用 logistf 嵌套模型检验的默认写法（anova.logistf 的 method = "nested"）：在模型 b 中把分钟系数固定为 0，两者用同一个（模型 b 的）罚项，
  #   即模型 b 中分钟系数的 profile 惩罚似然比 P。分别拟合 a、b 再相减的惩罚对数似然之差不是这个检验（两个模型的 Jeffreys 罚项不同），不用
  if (!o1_firth) {
    Xa <- cbind(DS$Xf, i15 = DS$i15); Xb <- cbind(Xa, x10 = DS$x10)
    fa <- safe(function() fit_logit(Xa, y1, ncol(Xa))); fb <- safe(function() fit_logit(Xb, y1, ncol(Xb) - 1:0))
    o$why2a <- if (isTRUE(fa$ok)) "" else fa$why; o$why2b <- if (isTRUE(fb$ok)) "" else fb$why
    if (isTRUE(fa$ok) && isTRUE(fb$ok)) put("CH2", "ok", pchisq(max(fa$dev - fb$dev, 0), 1, lower.tail = FALSE), fb$coef[ncol(Xb)] > 0, "logistic LR", "full")
    else o1_firth <- TRUE }
  if (is.null(o$st_CH2)) {
    ga <- fw(safe(function() firth_fit(cbind(DS$Df, i15 = DS$i15), y1, "i15"))); gb <- fw(safe(function() firth_fit(cbind(DS$Df, i15 = DS$i15, x10 = DS$x10), y1, "x10")))
    if (isTRUE(ga$ok) && isTRUE(gb$ok)) put("CH2", "ok", gb$p, gb$b > 0, "Firth penalized LR", "full")
    else put("CH2", "fail", method = "Firth penalized LR", set = "full") }
  # CH3a（O2）、CH3b（O3）：先数事件，再选调整集（≥200 完整集；45–199 核心集；<45 跳过，另用 Firth + 核心集给出探索性估计）
  for (h in c("CH3a", "CH3b")) { y <- if (h == "CH3a") y2 else y3; s <- pick_set(sum(y))
    if (s == "skip") { g <- fw(safe(function() firth_fit(cbind(DS$Dc, x10 = DS$x10), y, "x10")))
      if (isTRUE(g$ok)) { if (h == "CH3a") { o$x3a_b <- g$b; o$x3a_p <- g$p } else { o$x3b_b <- g$b; o$x3b_p <- g$p } }
      put(h, "skip", set = "skip"); next }
    Xs <- if (s == "full") DS$Xf else DS$Xc; Ds <- if (s == "full") DS$Df else DS$Dc
    if (h == "CH3a") { X <- cbind(Xs, x10 = DS$x10); k <- ncol(X); f <- safe(function() fit_logit(X, y, k))
      if (isTRUE(f$ok)) { p <- wald_p(f, X, k); if (is.na(p)) put(h, "fail", method = "logistic", set = s) else put(h, "ok", p, f$coef[k] > 0, "logistic", s); next }
      o$why3a <- f$why }
    firth_put(h, safe(function() firth_fit(cbind(Ds, x10 = DS$x10), y, "x10")), s) }
  o$retries <- N_RETRY
  as.data.table(o) }
# 从一行结果还原四个假设（供检验程序使用）
row_H <- function(r) setNames(lapply(HY, function(h) list(st = r[[paste0("st_", h)]], p = r[[paste0("p_", h)]], pos = r[[paste0("pos_", h)]])), HY)

# ---------- 检验程序（同一批重复上套用）----------
conf1 <- function(h) identical(h$st, "ok") && !is.na(h$p) && h$p < ALPHA && isTRUE(h$pos)
# 固定顺序：跳过 → 记为跳过、继续；失败 → 已检验未确认、停止；P ≥ 0.05 或方向为负 → 未确认、停止；停止后余下的记为「未检验」
proc_fixed <- function(H, ord) { r <- setNames(rep("not_tested", 4), HY); stopped <- FALSE
  for (h in ord) { x <- H[[h]]
    if (stopped) next
    if (identical(x$st, "skip")) { r[h] <- "skipped"; next }
    if (conf1(x)) r[h] <- "confirmed" else { r[h] <- "not_confirmed"; stopped <- TRUE } }
  r }
# CH1 守门 + Holm：CH1 未确认 → 其余全部未检验；CH1 确认后，去掉跳过的，余下用 Holm（总 α = 0.05；失败的 P 记为 1；与确认标准一致用严格小于）；
#   Holm 拒绝且方向为正 → 确认；拒绝但方向为负 → 未确认（原假设已被拒绝，Holm 的逐步检验照常继续）
proc_holm <- function(H) { r <- setNames(rep("not_tested", 4), HY)
  if (!conf1(H$CH1)) { r["CH1"] <- "not_confirmed"; return(r) }
  r["CH1"] <- "confirmed"; rest <- c("CH2", "CH3a", "CH3b")
  for (h in rest) if (identical(H[[h]]$st, "skip")) r[h] <- "skipped"
  rest <- rest[r[rest] != "skipped"]; if (!length(rest)) return(r)
  p <- vapply(rest, function(h) if (identical(H[[h]]$st, "ok") && !is.na(H[[h]]$p)) H[[h]]$p else 1, 0)
  o <- order(p); m <- length(p); rej <- rep(FALSE, m)
  for (j in seq_len(m)) { if (p[o[j]] < ALPHA / (m - j + 1)) rej[o[j]] <- TRUE else break }
  for (i in seq_len(m)) { h <- rest[i]; r[h] <- if (rej[i] && isTRUE(H[[h]]$pos)) "confirmed" else "not_confirmed" }
  r }
PERMS <- list(c("CH2", "CH3a", "CH3b"), c("CH2", "CH3b", "CH3a"), c("CH3a", "CH2", "CH3b"), c("CH3a", "CH3b", "CH2"), c("CH3b", "CH2", "CH3a"), c("CH3b", "CH3a", "CH2"))
PROCS <- c(setNames(lapply(PERMS, function(p) c("CH1", p)), vapply(PERMS, function(p) paste(c("CH1", p), collapse = " → "), "")), list(`CH1 守门 + Holm` = "holm"))
apply_procs <- function(H) lapply(PROCS, function(o) if (identical(o, "holm")) proc_holm(H) else proc_fixed(H, o))
