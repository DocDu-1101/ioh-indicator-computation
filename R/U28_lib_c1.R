# ============================================================
# U28 模块 C1（OSF v3.0 方案 protocol/OSF_protocol_v3.0_registration.md §4）：结局、协变量集、模型、检验程序、相容性、次要分析、事件清点
# 每个常量注明方案章节；99_verify 核对这些常量与方案一致。不读取任何数据：数据由驱动脚本（R/U28_c1.R）传入
# ============================================================
suppressPackageStartupMessages({ library(data.table); library(logistf); library(Hmisc) })
ALPHA <- 0.05                                   # §4 Multiplicity：CH1 在 α = 0.05；Holm 总 α = 0.05
EV_FULL <- 200; EV_CORE <- 45                   # §4 Adjustment sets：≥200 完整集；45–199 核心集；<45 跳过
STAB_TOL <- 1e-6                                # §4 Model failure：v2.0 稳定性检查（相对变动 > 1e-6 即失败）
LOS_P <- 0.75; LOS_QTYPE <- 7                   # §4 O1：75 百分位，R 默认算法 type 7
KNOTS <- c(1, 15, 73.9)                         # §4 Secondary analyses 2：R0 的样条节点（分钟，绝对值）
NBOOT <- 2000                                   # §4 model comparison：2,000 次 bootstrap
AIC_DIST <- 2                                   # §4 model comparison：差值 ≥2 视为可区分
SEED_PERM <- 20261022L                          # §7 masked runs：置换种子（固定在代码中）
SEED_BOOT <- 20261101L                          # bootstrap 种子（固定）
HY <- c("CH1", "CH2", "CH3a", "CH3b")
G8 <- c("结直肠", "上消化道", "肝胆胰", "膀胱切除", "肾或肾输尿管切除", "前列腺切除", "子宫切除", "廓清/减灭/HIPEC")
G8_N <- setNames(c(413L, 45L, 119L, 57L, 341L, 79L, 413L, 223L), G8)               # §4 O1：八组（r3），合计 1,690
BIG4 <- c("胃肠", "泌尿", "子宫切除", "廓清/减瘤/HIPEC")
BIG4_OF <- setNames(c("胃肠", "胃肠", "胃肠", "泌尿", "泌尿", "泌尿", "子宫切除", "廓清/减瘤/HIPEC"), G8)   # §4 Covariates：四大类映射
BIG4_N <- setNames(c(577L, 477L, 413L, 223L), BIG4)                                  # §4 Covariates：577、477、413、223
# §4「R0 reference values」常量表（方案原样；log OR 取表中 OR 的对数，SE 为表中值）
R0_REF <- data.table(hyp = c("CH1", "CH2", "CH3a", "CH3a", "CH3b", "CH3b", "O4", "O4"), set = c("full", "full", "full", "core", "full", "core", "full", "core"),
                     or = c(1.10, 1.12, 1.12, 1.08, 1.14, 1.11, 1.12, 1.08), lo = c(1.04, 1.04, 1.05, 1.02, 1.04, 1.03, 1.05, 1.03),
                     hi = c(1.17, 1.20, 1.20, 1.15, 1.23, 1.20, 1.19, 1.15), se = c(0.0289, 0.0344, 0.0344, 0.0315, 0.0401, 0.0386, 0.0316, 0.0288),
                     firth = c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE))

# R0 参照值的全精度（作者 2026-10-22 确认的写法）：log OR 与 SE 取 U26 真实结局运行的结果文件中同一模型的全精度值（主要结局的线性完整模型即 R0 主分析）；
#   方案常量表（R0_REF）的两位小数只用于显示。断言：两次运行的结果文件相同；全精度值四舍五入后与常量表一致（OR、CI 两位小数，SE 四位小数；Firth 的 CI 为 profile）
R0_RES_FILES <- file.path("derived_local", "U14_double", "U26_real2", c("run1", "run2"), "U26_results.rds")
r0_ref_load <- function(files = R0_RES_FILES) {
  R <- readRDS(files[1]); stopifnot(identical(R, readRDS(files[2])))
  rf <- R$ref; ch <- R$ch2$b
  v <- data.table(hyp = R0_REF$hyp, set = R0_REF$set, firth = R0_REF$firth,
                  b = c(rf$primary$l$b, ch$b[1], rf$nh_full$l$b, rf$nh_core$l$b, rf$h2c_full$b, rf$h2c_core$b, rf$h4c_full$l$b, rf$h4c_core$l$b),
                  se = c(rf$primary$l$se, sqrt(ch$V[1, 1]), rf$nh_full$l$se, rf$nh_core$l$se, rf$h2c_full$se, rf$h2c_core$se, rf$h4c_full$l$se, rf$h4c_core$l$se))
  v[, `:=`(lo = fifelse(firth, c(NA, NA, NA, NA, rf$h2c_full$lo, rf$h2c_core$lo, NA, NA), b - qnorm(.975) * se),
           hi = fifelse(firth, c(NA, NA, NA, NA, rf$h2c_full$hi, rf$h2c_core$hi, NA, NA), b + qnorm(.975) * se))]
  f2 <- function(x) sprintf("%.2f", x); f4 <- function(x) sprintf("%.4f", x)
  stopifnot(identical(f2(exp(v$b)), f2(R0_REF$or)), identical(f2(exp(v$lo)), f2(R0_REF$lo)), identical(f2(exp(v$hi)), f2(R0_REF$hi)), identical(f4(v$se), f4(R0_REF$se)))
  v[, .(hyp, set, firth, b, se)] }

# ---------- 结局（§4 Outcomes）：由病人层面的量构成 ----------
# Q：data.table，每台一行，与 g8 同序：stay_h（术后住院小时；出院时间缺失或早于出手术室为 NA）、death（0/1）、dispo（"home"/"nonhome"/NA）、reop（0/1；stay_h 为 NA 时 NA）
c_outcomes <- function(Q, g8) {
  p75 <- vapply(split(Q$stay_h, g8), function(x) { x <- x[!is.na(x)]; if (length(x)) unname(quantile(x, LOS_P, type = LOS_QTYPE)) else NA_real_ }, 0)   # 死亡者参与计算
  O1 <- fifelse(Q$death == 1, 1L, fifelse(is.na(Q$stay_h), NA_integer_, as.integer(Q$stay_h > p75[g8])))
  O2 <- fifelse(Q$death == 1 | is.na(Q$dispo), NA_integer_, as.integer(Q$dispo == "nonhome"))
  O3 <- fifelse(is.na(Q$stay_h), NA_integer_, as.integer(Q$reop))
  O4 <- fifelse(Q$death == 1 | O3 %in% 1L | O2 %in% 1L, 1L, fifelse(Q$death == 0 & O3 %in% 0L & O2 %in% 0L, 0L, NA_integer_))
  cnt <- data.table(n = nrow(Q), O1_unc_dead = sum(is.na(Q$stay_h) & Q$death == 1), O1_unc_excl = sum(is.na(Q$stay_h) & Q$death == 0),
                    O2_dead = sum(Q$death == 1), O2_dispo_missing = sum(Q$death == 0 & is.na(Q$dispo)), O3_missing = sum(is.na(O3)), O4_missing = sum(is.na(O4)))
  list(Y = data.table(O1, O2, O3, O4), cnt = cnt, p75 = p75) }
# 事件清点（§4 Event count）：只有 O1–O4 的边际总数
c_eventcount <- function(Y, cnt) data.table(outcome = c("O1", "O2", "O3", "O4"), events = vapply(Y, function(y) sum(y == 1L, na.rm = TRUE), 0L),
                                            n = vapply(Y, function(y) sum(!is.na(y)), 0L), excluded = vapply(Y, function(y) sum(is.na(y)), 0L))
# 遮蔽演练（§7）：病人层面的量在病人之间整体打乱（固定种子），再形成 O1–O4
c_permute <- function(Q, seed = SEED_PERM) { set.seed(seed); Q[sample.int(nrow(Q))] }

# ---------- 协变量集（§4 Covariates）：只含协变量 ----------
c_design <- function(d, check_counts = TRUE) {
  d <- copy(d)
  d[, g8f := factor(g8, levels = G8)][, big4 := factor(BIG4_OF[g8], levels = BIG4)][, asa3f := factor(asa3, levels = c("1-2", "3", "4-5"))]
  if (check_counts) stopifnot(identical(as.integer(table(d$g8f)), unname(G8_N)), identical(as.integer(table(d$big4)), unname(BIG4_N)))
  Xf <- model.matrix(~ age + female + asa3f + g8f + mis + log_dur + dx_htn + dx_dm + dx_ckd + dx_anemia + neo_any3 + nonelective, d)[, -1, drop = FALSE]
  Xc <- model.matrix(~ age + asa3f + log_dur + mis + big4, d)[, -1, drop = FALSE]
  if (check_counts) stopifnot(ncol(Xf) == 19, ncol(Xc) == 8)                     # §4：完整集 19 df，核心集 8 df
  sp <- Hmisc::rcspline.eval(d$H1, knots = KNOTS, inclx = TRUE); colnames(sp) <- c("s1", "s2")
  list(Xf = Xf, Xc = Xc, H1 = d$H1, x10 = d$H1 / 10, i15 = as.numeric(d$H1 >= 15), i15gt = as.numeric(d$H1 > 15), i30 = as.numeric(d$H1 >= 30), sp = sp,
       big4 = as.character(d$big4), neo = d$neo_any3, art = d$art, in_n4 = d$in_n4, LOG_ID = d$LOG_ID, n = nrow(d)) }
SETS <- function(DS, s) if (s == "full") DS$Xf else DS$Xc

# ---------- 模型（§4 Model failure） ----------
# logistic：不收敛、有警告或暴露系数缺失（v1.1）；或 v2.0 稳定性检查（从收敛值出发、epsilon 1e-14 再拟合，暴露系数相对变动 > 1e-6）→ 失败
fit_logit <- function(X, y, k) {
  warn <- FALSE
  f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
  if (!f$converged || warn || anyNA(f$coefficients[k])) return(list(ok = FALSE, why = "v11"))
  st <- f$coefficients; st[is.na(st)] <- 0
  f2 <- suppressWarnings(glm.fit(X, y, family = binomial(), start = st, control = glm.control(epsilon = 1e-14, maxit = 200)))
  if (!(all(is.finite(f2$coefficients[k])) && max(abs(f2$coefficients[k] - f$coefficients[k]) / pmax(1, abs(f$coefficients[k]))) <= STAB_TOL)) return(list(ok = FALSE, why = "stab"))
  W <- f$fitted.values * (1 - f$fitted.values); V <- tryCatch(solve(crossprod(X, X * W)), error = function(e) NULL)
  if (is.null(V)) return(list(ok = FALSE, why = "v11"))
  list(ok = TRUE, why = "", coef = f$coefficients, V = V, dev = f$deviance, aic = f$aic) }
# Wald 估计：test 为一列名；或 test 为多列（样条）时只返回整体 Wald 检验
est_logit <- function(Xc, E, y, test) {
  X <- cbind(`(Intercept)` = 1, Xc, E); k <- ncol(Xc) + 1 + seq_len(ncol(E)); f <- fit_logit(X, y, k)
  if (!f$ok) return(list(ok = FALSE, why = f$why, method = "logistic"))
  j <- match(test, colnames(X)); b <- unname(f$coef[j]); se <- sqrt(f$V[j, j])
  list(ok = TRUE, method = "logistic", b = b, se = se, p = 2 * pnorm(-abs(b / se)), lo = b - qnorm(.975) * se, hi = b + qnorm(.975) * se,
       dev = f$dev, aic = f$aic, coef = f$coef, V = f$V, cols = colnames(X)) }
# Firth（logistf 1.26.1；pl = TRUE，只为 test 变量算 profile CI 与惩罚似然比检验）。失败：logistf 的收敛标准没有达到、约束模型达到迭代上限、或报错（§4）
# SE：惩罚信息矩阵的 Wald 型 SE（vcov）；P：惩罚似然比；CI：profile likelihood（§4）
est_firth <- function(Xc, E, y, test) {
  D <- as.data.frame(cbind(Xc, E)); nm <- colnames(D); names(D) <- sprintf("v%02d", seq_along(nm)); vt <- names(D)[match(test, nm)]
  D$y__ <- y; k <- match(vt, c("(Intercept)", setdiff(names(D), "y__"))); nw <- 0L
  f <- tryCatch(withCallingHandlers(logistf(y__ ~ ., data = D, pl = TRUE, plconf = k), warning = function(w) { nw <<- nw + 1L; invokeRestart("muffleWarning") }), error = function(e) NULL)
  if (is.null(f)) return(list(ok = FALSE, why = "error", method = "Firth"))
  ct <- f$control; cv <- unname(f$conv); it <- unname(f$iter[1]); itn <- tryCatch(unname(f$pl.iter[k, "Null model"]), error = function(e) NA_real_)
  conv_ok <- length(cv) == 3 && all(is.finite(cv)) && cv[1] <= ct$lconv && cv[2] <= ct$gconv && cv[3] <= ct$xconv && it < ct$maxit && is.finite(itn) && itn < ct$maxit
  b <- unname(coef(f)[vt]); p <- unname(f$prob[vt])
  if (!conv_ok || !is.finite(b) || !is.finite(p)) return(list(ok = FALSE, why = "firth", method = "Firth"))
  list(ok = TRUE, method = "Firth", b = b, se = unname(sqrt(diag(vcov(f)))[k]), p = p, lo = unname(f$ci.lower[vt]), hi = unname(f$ci.upper[vt]), warn = nw) }
# 一个假设的拟合：logistic（失败 → 同一调整集的 Firth），或一律 Firth；firth_fun 可在测试中替换
fit_hyp <- function(Xc, E, y, test, firth_only = FALSE, firth_fun = est_firth) {
  if (!firth_only) { g <- est_logit(Xc, E, y, test); if (g$ok) return(c(g, list(fallback = FALSE, why_logit = ""))) ; why <- g$why } else why <- ""
  h <- firth_fun(Xc, E, y, test); c(h, list(fallback = !firth_only, why_logit = why)) }
# CH2：模型 a（≥15 指示 + 完整集）与 b（a + 线性分钟），似然比检验 1 df；a 或 b 失败 → b 用 Firth，惩罚似然比检验（b 对分钟系数固定为 0 的 b，同一罚项）
fit_ch2 <- function(Xc, i15, x10, y, firth_fun = est_firth) {
  Xa <- cbind(`(Intercept)` = 1, Xc, i15 = i15); fa <- fit_logit(Xa, y, ncol(Xa)); gb <- est_logit(Xc, cbind(i15 = i15, x10 = x10), y, "x10")
  if (fa$ok && gb$ok) { lr <- max(fa$dev - gb$dev, 0); return(c(gb[c("ok", "method", "b", "se", "lo", "hi")], list(p = pchisq(lr, 1, lower.tail = FALSE), lr = lr, fallback = FALSE, why_logit = ""))) }
  h <- firth_fun(Xc, cbind(i15 = i15, x10 = x10), y, "x10"); c(h, list(fallback = TRUE, why_logit = paste0("a:", if (fa$ok) "ok" else fa$why, " b:", if (gb$ok) "ok" else gb$why))) }

# ---------- 检验程序（§4 Multiplicity：CH1 守门 + Holm） ----------
# H：每个假设 list(st = "ok"/"fail"/"skip", p, b)。返回状态：confirmed / not_confirmed / skipped / not_tested
c1_procedure <- function(H) {
  r <- setNames(rep("not_tested", 4), HY)
  ch1 <- H$CH1; if (!(identical(ch1$st, "ok") && ch1$p < ALPHA && ch1$b > 0)) { r["CH1"] <- "not_confirmed"; return(r) }
  r["CH1"] <- "confirmed"; rest <- c("CH2", "CH3a", "CH3b")
  for (h in rest) if (identical(H[[h]]$st, "skip")) r[h] <- "skipped"
  rest <- rest[r[rest] != "skipped"]; if (!length(rest)) return(r)
  p <- vapply(rest, function(h) if (identical(H[[h]]$st, "ok")) H[[h]]$p else 1, 0)     # 模型失败：P = 1
  o <- order(p); m <- length(p); rej <- rep(FALSE, m)
  for (j in seq_len(m)) { if (p[o[j]] < ALPHA / (m - j + 1)) rej[o[j]] <- TRUE else break }   # 严格小于；第一个不拒绝即停止
  for (i in seq_len(m)) { h <- rest[i]; r[h] <- if (rej[i] && isTRUE(H[[h]]$b > 0)) "confirmed" else "not_confirmed" }   # 方向不对的拒绝不算确认，程序继续
  r }
pick_set <- function(ev) if (ev >= EV_FULL) "full" else if (ev >= EV_CORE) "core" else "skip"

# ---------- 相容性（§4 Interpretation 2） ----------
compat <- function(hyp, set, est, r0ref) {
  h0 <- hyp; s0 <- set; ref <- r0ref[r0ref$hyp == h0 & r0ref$set == s0]             # 局部变量名不与列同名（data.table 的作用域）
  stopifnot(nrow(ref) <= 1)
  if (!nrow(ref) || !isTRUE(est$ok)) return(data.table(ratio = NA_real_, lo = NA_real_, hi = NA_real_, reading = "无（没有估计或没有对应的 R0 参照）"))
  if (identical(est$method, "Firth") && !ref$firth) return(data.table(ratio = NA_real_, lo = NA_real_, hi = NA_real_, reading = "待 U29：对应的 R0 模型用 Firth 重新拟合（事后）后计算"))
  d <- est$b - ref$b; s <- sqrt(est$se^2 + ref$se^2); lo <- exp(d - qnorm(.975) * s); hi <- exp(d + qnorm(.975) * s)   # R0 的 log OR 与 SE 为全精度值
  data.table(ratio = exp(d), lo = lo, hi = hi, reading = if (lo <= 1 && hi >= 1) "相容" else if (lo > 1) "大于 R0" else "小于 R0") }

# ---------- E 值（§4 Secondary 6；作者 2026-10-22 确认的写法）：结局的观察事件比例 ≥15% 时，OR 先用平方根换算为近似 RR（O1 必然换算）；<15% 时按罕见结局直接用 OR ----------
EV_COMMON <- 0.15
evalue_rr <- function(rr) { rr <- ifelse(rr < 1, 1 / rr, rr); rr + sqrt(rr * (rr - 1)) }
evalue_row <- function(or, lo, hi, common) {
  tr <- function(x) if (common) sqrt(x) else x; e <- evalue_rr(tr(or))
  lim <- if (is.na(lo)) NA_real_ else if (lo <= 1 && hi >= 1) 1 else if (lo > 1) evalue_rr(tr(lo)) else evalue_rr(tr(hi))
  c(e_point = e, e_ci = lim) }

# ---------- 主分析与次要分析 ----------
# DS：c_design 的结果；Y：c_outcomes 的 Y（O1–O4，NA = 不进该结局）；specH：规格分钟（次要分析 5；可为 NULL）；firth_fun 可在测试中替换
c1_analyze <- function(DS, Y, specH = NULL, firth_fun = est_firth, boot = TRUE, r0ref = r0_ref_load()) {
  rows <- function(y) which(!is.na(y))
  sub <- function(M, i) M[i, , drop = FALSE]
  one <- function(set, y, firth_only = FALSE, xcol = DS$x10, idx = rows(y)) { idx <- intersect(idx, which(!is.na(xcol)))
    r <- fit_hyp(sub(SETS(DS, set), idx), cbind(x10 = xcol[idx]), y[idx], "x10", firth_only, firth_fun)
    r$n <- length(idx); r$ev <- sum(y[idx]); r$df <- ncol(SETS(DS, set)) + 1; r$set <- set; r }
  ev <- vapply(Y, function(y) sum(y == 1L, na.rm = TRUE), 0)
  sets <- c(CH1 = "full", CH2 = "full", CH3a = pick_set(ev[["O2"]]), CH3b = pick_set(ev[["O3"]]), O4 = pick_set(ev[["O4"]]))
  E <- list()
  E$CH1 <- one("full", Y$O1)
  i1 <- rows(Y$O1); E$CH2 <- c(fit_ch2(sub(DS$Xf, i1), DS$i15[i1], DS$x10[i1], Y$O1[i1], firth_fun), list(n = length(i1), ev = sum(Y$O1[i1]), df = ncol(DS$Xf) + 2, set = "full"))   # 模型 b：19 + 指示 + 分钟
  for (h in c("CH3a", "CH3b", "O4")) { y <- switch(h, CH3a = Y$O2, CH3b = Y$O3, O4 = Y$O4); fo <- h == "CH3b"
    E[[h]] <- if (sets[[h]] == "skip") c(one("core", y, TRUE), list(skipped = TRUE)) else c(one(sets[[h]], y, fo), list(skipped = FALSE)) }   # 跳过：Firth + 核心集，探索性
  H <- lapply(HY, function(h) list(st = if (isTRUE(E[[h]]$skipped)) "skip" else if (isTRUE(E[[h]]$ok)) "ok" else "fail", p = E[[h]]$p, b = E[[h]]$b)); names(H) <- HY
  state <- c1_procedure(H)
  est_tab <- rbindlist(lapply(c(HY, "O4"), function(h) { e <- E[[h]]; cp <- compat(h, e$set, e, r0ref)
    # skip_by_event_count：按事件数本应跳过（CH1 未确认时状态记为「未检验」，这一列另行记录）
    data.table(hyp = h, state = if (h == "O4") "次要分析" else state[[h]], set = e$set, skip_by_event_count = isTRUE(e$skipped), method = e$method, fallback = isTRUE(e$fallback),
               why_logit = if (is.null(e$why_logit)) "" else e$why_logit, fit_ok = isTRUE(e$ok), n = e$n, events = e$ev, df = e$df,
               or = if (isTRUE(e$ok)) exp(e$b) else NA_real_, lo = if (isTRUE(e$ok)) exp(e$lo) else NA_real_, hi = if (isTRUE(e$ok)) exp(e$hi) else NA_real_,
               se_log = if (isTRUE(e$ok)) e$se else NA_real_, p = if (isTRUE(e$ok)) e$p else NA_real_,
               compat_ratio = cp$ratio, compat_lo = cp$lo, compat_hi = cp$hi, compat_reading = cp$reading) }))
  out <- list(est = est_tab, sets = sets, events = ev)
  # 模型比较（§4 Pre-specified model comparison）：O1，AIC(指示) − AIC(线性)，≥15 与 >15 两种指示；bootstrap 2,000 次
  aic1 <- function(idx, ind) { a <- est_logit(sub(DS$Xf, idx), cbind(ind = ind[idx]), Y$O1[idx], "ind"); b <- est_logit(sub(DS$Xf, idx), cbind(x10 = DS$x10[idx]), Y$O1[idx], "x10")
    if (a$ok && b$ok) a$aic - b$aic else NA_real_ }
  out$aic <- rbindlist(lapply(c(ge15 = "i15", gt15 = "i15gt"), function(v) { d0 <- aic1(i1, DS[[v]])
    bs <- if (boot) { set.seed(SEED_BOOT); vapply(seq_len(NBOOT), function(b) aic1(sample(i1, length(i1), TRUE), DS[[v]]), 0) } else NA_real_
    data.table(indicator = v, delta_aic = d0, distinguishable = abs(d0) >= AIC_DIST, boot_p025 = quantile(bs, .025, na.rm = TRUE, names = FALSE), boot_median = median(bs, na.rm = TRUE),
               boot_p975 = quantile(bs, .975, na.rm = TRUE, names = FALSE), boot_prop_ge2 = mean(bs >= AIC_DIST, na.rm = TRUE), boot_failed = sum(is.na(bs))) }), idcol = "comparison")
  # 次要分析 2：样条（O1、O2、O4；主分析的调整集；跳过的不做）
  out$spline <- rbindlist(lapply(names(c(O1 = 1, O2 = 1, O4 = 1)), function(o) { s <- switch(o, O1 = "full", O2 = sets[["CH3a"]], O4 = sets[["O4"]]); y <- Y[[o]]
    if (s == "skip") return(data.table(outcome = o, set = s, fit_ok = NA, p_overall = NA_real_, or15 = NA_real_, or30 = NA_real_, or60 = NA_real_))
    idx <- rows(y); g <- est_logit(sub(SETS(DS, s), idx), DS$sp[idx, , drop = FALSE], y[idx], "s1")
    if (!g$ok) return(data.table(outcome = o, set = s, fit_ok = FALSE, p_overall = NA_real_, or15 = NA_real_, or30 = NA_real_, or60 = NA_real_))
    j <- match(c("s1", "s2"), g$cols); bb <- g$coef[j]; VV <- g$V[j, j]; w <- drop(t(bb) %*% solve(VV) %*% bb)
    b0 <- Hmisc::rcspline.eval(c(0, 15, 30, 60), knots = KNOTS, inclx = TRUE); orx <- function(m) exp(sum((b0[m, ] - b0[1, ]) * bb))
    data.table(outcome = o, set = s, fit_ok = TRUE, p_overall = pchisq(w, 2, lower.tail = FALSE), or15 = orx(2), or30 = orx(3), or60 = orx(4)) }))
  # 次要分析 3：≥30 分钟指示 vs 线性，O2 与 O4，AIC
  out$i30 <- rbindlist(lapply(c(O2 = "CH3a", O4 = "O4"), function(h) { s <- sets[[h]]; y <- if (h == "CH3a") Y$O2 else Y$O4
    if (s == "skip") return(data.table(outcome = if (h == "CH3a") "O2" else "O4", set = s, delta_aic = NA_real_))
    idx <- rows(y); a <- est_logit(sub(SETS(DS, s), idx), cbind(i30 = DS$i30[idx]), y[idx], "i30"); b <- est_logit(sub(SETS(DS, s), idx), cbind(x10 = DS$x10[idx]), y[idx], "x10")
    data.table(outcome = if (h == "CH3a") "O2" else "O4", set = s, delta_aic = if (a$ok && b$ok) a$aic - b$aic else NA_real_) }))
  # 次要分析 4：亚组（只做 O1；完整集去掉亚组内为常数的协变量）
  out$subgroup <- rbindlist(lapply(list(胃肠手术 = DS$big4 == "胃肠", 恶性适应证 = DS$neo == 1, 动脉线病例 = DS$art == 1), function(sel) {
    idx <- intersect(which(sel), rows(Y$O1)); X <- sub(DS$Xf, idx); X <- X[, apply(X, 2, function(v) length(unique(v)) > 1), drop = FALSE]
    r <- fit_hyp(X, cbind(x10 = DS$x10[idx]), Y$O1[idx], "x10", FALSE, firth_fun)
    data.table(n = length(idx), events = sum(Y$O1[idx]), df = ncol(X) + 1, method = r$method, fit_ok = isTRUE(r$ok),
               or = if (isTRUE(r$ok)) exp(r$b) else NA_real_, lo = if (isTRUE(r$ok)) exp(r$lo) else NA_real_, hi = if (isTRUE(r$ok)) exp(r$hi) else NA_real_) }), idcol = "subgroup")
  # 次要分析 5：模块 M 的暴露（规格分钟）代替引擎暴露：CH1、CH3a、CH3b、O4 的模型（同一调整集）
  out$specexp <- if (is.null(specH)) NULL else rbindlist(lapply(c("CH1", "CH3a", "CH3b", "O4"), function(h) { s <- if (h == "CH1") "full" else sets[[h]]
    y <- switch(h, CH1 = Y$O1, CH3a = Y$O2, CH3b = Y$O3, O4 = Y$O4); if (s == "skip") return(data.table(hyp = h, set = s, n = NA_integer_, or = NA_real_, lo = NA_real_, hi = NA_real_, method = ""))
    r <- one(s, y, h == "CH3b", xcol = specH / 10)
    data.table(hyp = h, set = s, n = r$n, or = if (isTRUE(r$ok)) exp(r$b) else NA_real_, lo = if (isTRUE(r$ok)) exp(r$lo) else NA_real_, hi = if (isTRUE(r$ok)) exp(r$hi) else NA_real_, method = r$method) }))
  # 次要分析 6：E 值（O1–O4 的每 10 分钟 OR 及其置信限）
  out$evalue <- est_tab[hyp %in% c("CH1", "CH3a", "CH3b", "O4") & !is.na(or), { pr <- events / n; cm <- pr >= EV_COMMON
    e <- evalue_row(or, lo, hi, cm); .(outcome = c(CH1 = "O1", CH3a = "O2", CH3b = "O3", O4 = "O4")[hyp], observed_prop = pr, sqrt_transform = cm,
                                      rule = if (cm) "观察事件比例 ≥15%：OR 先用平方根换算为近似 RR" else "观察事件比例 <15%：按罕见结局直接用 OR",
                                      e_point = e[["e_point"]], e_ci = e[["e_ci"]]) }, by = hyp]
  # 次要分析 7：排除 N4／N5 的 33 人，CH1–CH3b，沿用主分析的调整集
  keep <- which(DS$in_n4 != 1)
  out$excl33 <- rbindlist(lapply(HY, function(h) { y <- switch(h, CH1 = Y$O1, CH2 = Y$O1, CH3a = Y$O2, CH3b = Y$O3); s <- sets[[h]]
    idx <- intersect(keep, rows(y)); if (s == "skip") s <- "core"
    r <- if (h == "CH2") fit_ch2(sub(DS$Xf, idx), DS$i15[idx], DS$x10[idx], y[idx], firth_fun) else fit_hyp(sub(SETS(DS, s), idx), cbind(x10 = DS$x10[idx]), y[idx], "x10", h == "CH3b" || isTRUE(E[[h]]$skipped), firth_fun)
    data.table(hyp = h, set = s, main_skipped = isTRUE(E[[h]]$skipped), n = length(idx), events = sum(y[idx]), method = r$method, fit_ok = isTRUE(r$ok),
               or = if (isTRUE(r$ok)) exp(r$b) else NA_real_, lo = if (isTRUE(r$ok)) exp(r$lo) else NA_real_, hi = if (isTRUE(r$ok)) exp(r$hi) else NA_real_, p = if (isTRUE(r$ok)) r$p else NA_real_) }))
  out }
