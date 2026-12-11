# ============================================================
# v2.1 第一批（U9）共用函数（2026-10-11，U 模块真实结果已知后；均为事后核对与分析，见 deviations.md）
# 只含纯函数，不读数据；故障注入测试见 tests/test_U9_fault_injection.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
# U9 的表格（csv）与文本输出放在 output_safe/U9_tables/，不放 output_safe/ 或 output_safe/tables/：
# 99_verify.R 的 V8 会扫描这两处的 txt/csv，检查稿件数字能否在结果文件中找到；一致性矩阵等文件含有稿件的全部数字，
# 放在那里会使 V8 失去意义，并改变 V8 每次重写的 R14_number_check.csv（R0 基线清单中的文件）
U9_DIR <- file.path("output_safe", "U9_tables")
dir.create(U9_DIR, showWarnings = FALSE, recursive = TRUE)

# ---------- 数值比较 ----------
# 两组数值逐项比较：长度相同、NA 位置相同、其余差 ≤ tol（tol_rel > 0 时另允许相对差 ≤ tol_rel）
same_num <- function(x, y, tol = 1e-10, tol_rel = 0) {
  x <- as.numeric(x); y <- as.numeric(y)
  if (length(x) != length(y) || length(x) == 0) return(FALSE)
  if (any(is.na(x) != is.na(y))) return(FALSE)
  ok <- is.na(x) | abs(x - y) <= tol | (tol_rel > 0 & abs(x - y) <= tol_rel * pmax(abs(x), abs(y)))
  all(ok)
}
# 两张表比较：同样的行（按键排序后）、同样的列，数值差 ≤ tol（模块 A 区间重建与 U5 已保存结果的核对用）
same_table <- function(a, b, keys, tol = 1e-9) {
  a <- copy(as.data.table(a)); b <- copy(as.data.table(b)); setorderv(a, keys); setorderv(b, keys)
  if (!identical(sort(names(a)), sort(names(b))) || nrow(a) != nrow(b)) return(FALSE)
  if (!isTRUE(all.equal(a[, keys, with = FALSE], b[, keys, with = FALSE], check.attributes = FALSE))) return(FALSE)
  all(vapply(setdiff(names(a), keys), function(cc) { x <- a[[cc]]; y <- b[[cc]]
    if (is.numeric(x)) same_num(x, y, tol) else identical(x, y) }, logical(1)))
}
# 显示值（字符串）与重算值按同样小数位四舍五入后是否相同；shown 中的千分位逗号、Unicode 减号先规范化
norm_num_str <- function(s) gsub("−", "-", gsub(",", "", trimws(s)))
same_disp <- function(shown, value, digits) {
  if (is.na(value)) return(FALSE)
  r <- sprintf(paste0("%.", digits, "f"), value)
  r <- sub("^-(0\\.?0*)$", "\\1", r)                       # -0.0 → 0.0
  identical(norm_num_str(shown), r)
}

# ---------- 0b：Wald 与样条对比 ----------
wald_chi2 <- function(b, V) {
  b <- as.numeric(b); V <- as.matrix(V)
  W <- drop(crossprod(b, solve(V, b)))
  c(chi2 = W, df = length(b), p = pchisq(W, length(b), lower.tail = FALSE))
}
# rms::rcs 的基函数（Hmisc::rcspline.eval，默认 norm = 2，与 rms 相同；与 rms::contrast 的一致性在脚本中核对）
rcs_basis <- function(x, knots) Hmisc::rcspline.eval(x, knots = knots, inclx = TRUE)
# a vs ref 的 log OR 对比与 SE：d = B(a) − B(ref)，est = d'b，SE = sqrt(d'Vd)
rcs_contrast <- function(a, ref, knots, b, V) {
  ref <- rep_len(ref, length(a))
  d <- rcs_basis(a, knots) - rcs_basis(ref, knots)
  d <- matrix(d, nrow = length(a))
  cbind(est = drop(d %*% as.numeric(b)), se = sqrt(rowSums((d %*% as.matrix(V)) * d)))
}

# ---------- 小格子：计数 <11 显示为「<11」，并防止由相减得出 1–10 的格子 ----------
# cells：基本格子计数（命名整数向量，互不重叠，合计 = 总数）；Q：报告的量（list，每个元素为构成它的基本格子名）
# 总数视为已公开。返回每个量的显示字符串：≥11 显示数字；1–10 显示「<11」；为防相减而隐藏的显示「隐藏」
suppress_counts <- function(cells, Q, min_cell = 11) {
  cn <- names(cells); qv <- vapply(Q, function(s) sum(cells[s]), numeric(1))
  M <- t(vapply(Q, function(s) as.numeric(cn %in% s), numeric(length(cn))))
  status <- ifelse(qv > 0 & qv < min_cell, "small", "show")        # 0 可以显示（0 不是小格子）
  derivable_small <- function(st) {
    A <- rbind(M[st == "show", , drop = FALSE], rep(1, length(cn)))   # 公开的精确量 + 总数
    rA <- qr(A)$rank
    for (k in seq_along(cn)) for (S in combn(seq_along(cn), k, simplify = FALSE)) {
      v <- sum(cells[S]); if (v < 1 || v >= min_cell) next
      e <- as.numeric(seq_along(cn) %in% S)
      if (qr(rbind(A, e))$rank == rA) return(S)                       # 该组合可由公开量线性得出
    }
    NULL
  }
  repeat {
    S <- derivable_small(status); if (is.null(S)) break
    cand <- which(status == "show" & rowSums(M[, S, drop = FALSE]) > 0)
    if (!length(cand)) cand <- which(status == "show")
    if (!length(cand)) break
    status[cand[which.min(qv[cand])]] <- "hidden"                     # 隐藏涉及该组合、计数最小的公开量
  }
  out <- ifelse(status == "show", format(qv, big.mark = ",", trim = TRUE), ifelse(status == "small", "<11", "隐藏"))
  setNames(out, names(Q))
}

# 有合计（合计公开）的一组计数：<11 显示「<11」；被隐藏格子的合计可由总数相减得出，
# 所以只要只隐藏了一个格子、或被隐藏格子合计在 1–10 之间，就再依次隐藏其余最小的格子（T4 用）
hide_part <- function(k, min_cell = 11) {
  hid <- c("<11", "隐藏")
  s <- ifelse(k > 0 & k < min_cell, "<11", format(k, big.mark = ",", trim = TRUE))
  while (any(s %in% hid) && (sum(s %in% hid) == 1 || sum(k[s %in% hid]) < min_cell) && any(!s %in% hid)) {
    j <- which(!s %in% hid); s[j[which.min(k[j])]] <- "隐藏" }
  s
}

# ---------- T1：一致性指标 ----------
# 由 2×2 计数（可为向量，用于 bootstrap）得到各指标；r = 参照阳性，v = 版本阳性
agree_from_counts <- function(tp, fn, fp, tn) {
  n <- tp + fn + fp + tn
  po <- (tp + tn) / n; pe <- ((tp + fp) * (tp + fn) + (fn + tn) * (fp + tn)) / n^2
  cbind(sens = tp / (tp + fn), spec = tn / (tn + fp), ppv = tp / (tp + fp), npv = tn / (tn + fn),
        kappa = ifelse(pe < 1, (po - pe) / (1 - pe), NA_real_), mis = (fn + fp) / n, prev_diff = ((tp + fp) - (tp + fn)) / n)
}
agree_stats <- function(r, v) { r <- as.logical(r); v <- as.logical(v)
  drop(agree_from_counts(sum(r & v), sum(r & !v), sum(!r & v), sum(!r & !v))) }
kappa_only <- function(r, v) agree_stats(r, v)[["kappa"]]

# 换算规则：给定参照阈值 t（参照「X ≥ t」），在推导样本中求版本阈值 c（版本「W ≥ c」）
# 候选 c = 推导样本中 W 的全部不同取值，再加 +Inf（全部判阴）。thr_table 用累计计数一次算出全部候选阈值的 2×2 表
thr_table <- function(X, W, t) {
  r <- X >= t; n <- length(W); P <- sum(r)
  u <- sort(unique(W), decreasing = TRUE); g <- match(W, u)
  npos <- c(0, cumsum(tabulate(g, length(u)))); tp <- c(0, cumsum(tabulate(g[r], length(u))))
  data.table(c = c(Inf, u), tp = tp, fn = P - tp, fp = npos - tp, tn = n - npos - (P - tp), npos = npos, n = n, P = P)
}
pick_closest <- function(cs, t) { d <- abs(cs - t); min(cs[d <= min(d) + 1e-12]) }   # 距离相同取较小者（与候选顺序无关）
# ① 等百分位映射：使 P(W ≥ c) 最接近 P(X ≥ t)；并列取最接近 t 者
rule_eqpct <- function(X, W, t) {
  T <- thr_table(X, W, t); d <- abs(T$npos / T$n - T$P / T$n)
  pick_closest(T$c[d <= min(d) + 1e-12], t)
}
# ② κ 最高：使 (W ≥ c) 与 (X ≥ t) 的 κ 最大；并列取最接近 t 者；κ 全部无法计算时退回 t
rule_kappa <- function(X, W, t) {
  T <- thr_table(X, W, t); k <- agree_from_counts(T$tp, T$fn, T$fp, T$tn)[, "kappa"]
  if (all(is.na(k))) return(t)
  pick_closest(T$c[!is.na(k) & k >= max(k, na.rm = TRUE) - 1e-12], t)
}
# 朴素实现（逐个候选阈值重算），只用于单元测试中核对上面的累计计数实现
rule_eqpct_naive <- function(X, W, t) { p <- mean(X >= t); cs <- c(sort(unique(W)), Inf)
  d <- abs(vapply(cs, function(c) mean(W >= c), numeric(1)) - p); pick_closest(cs[d <= min(d) + 1e-12], t) }
rule_kappa_naive <- function(X, W, t) { r <- X >= t; cs <- c(sort(unique(W)), Inf)
  k <- vapply(cs, function(c) kappa_only(r, W >= c), numeric(1)); if (all(is.na(k))) return(t)
  pick_closest(cs[!is.na(k) & k >= max(k, na.rm = TRUE) - 1e-12], t) }
# 判定（deviations.md 2026-10-11 事先写定）：点估计；κ ≥ 0.80 且灵敏度、特异度都 ≥ 0.90 → 可迁移；κ ≥ 0.60 → 部分可迁移；否则不可迁移
transport_verdict <- function(kappa, sens, spec) {
  if (is.na(kappa)) return("无法判定（κ 无法计算）")
  if (kappa >= 0.80 && !is.na(sens) && !is.na(spec) && sens >= 0.90 && spec >= 0.90) "可迁移"
  else if (kappa >= 0.60) "部分可迁移" else "不可迁移"
}

# ---------- T2：协变量条件化的 λc ----------
# Z：协变量设计矩阵（不含截距列亦可）；λc = Cov(rX, rW) / Var(rW)，rX、rW 为 X、W 对 Z 线性回归的残差
lambda_c <- function(X, W, Z) {
  Z <- cbind(1, as.matrix(Z))
  rX <- lm.fit(Z, X)$residuals; rW <- lm.fit(Z, W)$residuals
  cov(rX, rW) / var(rW)
}
