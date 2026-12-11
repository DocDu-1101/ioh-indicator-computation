# ============================================================
# F19（事后方案 protocol/F19_plan.md，tag f19-plan-r1；补充 19）的辅助函数。不改任何冻结函数，只照它们的写法另写包装
#   A 部分：f19_boot（照冻结 R/U28_lib_m.R::boot_net 的抽样顺序逐次重算净差与 kappa）、f19_kci、f19_txt（fwrite 的存储写法）、f19_mask
#   B 部分：f19_sp_or（样条对比的 OR 与 Wald 区间，写法同冻结 R/U28_lib_c1.R 第 182–184 行的 orx）、f19_sp_or_pred（同一对比的另一种算法，只用于测例）、
#           f19_wald_nonlin（非线性项的 1 自由度 Wald 检验）、f19_lr（嵌套模型的 1 自由度似然比检验）
#   只有汇总数；不读数据，不写文件
# ============================================================
suppressPackageStartupMessages(library(data.table))

# 冻结的 boot_net：set.seed(seed)；replicate(B, { i <- sample.int(n, n, TRUE); mean(comp[i]) - mean(ref[i]) })；quantile type 7。
# 这里每次重抽样用同一个 i 另算 kfun(ref[i], comp[i])；kfun 不用随机数，所以随机数流与冻结函数逐次相同
f19_boot <- function(ref, comp, B, seed, kfun) {
  set.seed(seed); n <- length(ref)
  m <- replicate(B, { i <- sample.int(n, n, TRUE); c(mean(comp[i]) - mean(ref[i]), kfun(ref[i], comp[i])) })
  list(net = unname(quantile(m[1, ], c(.025, .975), type = 7)), kap = m[2, ], d = m[1, ]) }
# kappa 的百分位区间（分位数类型与净差区间相同）；有任何一次 kappa 无定义（期望一致率为 1）就不给区间，只报次数
f19_kci <- function(kap) { bad <- sum(is.na(kap))
  if (bad) return(list(ok = FALSE, n_undef = as.integer(bad), lo = NA_real_, hi = NA_real_))
  q <- unname(quantile(kap, c(.025, .975), type = 7)); list(ok = TRUE, n_undef = 0L, lo = q[1], hi = q[2]) }
# 数值按 data.table::fwrite 写进 CSV 的文字（用于与冻结 CSV 中存的值「按存储精度」逐字比较）
f19_txt <- function(x) { tf <- tempfile(fileext = ".csv"); on.exit(unlink(tf)); fwrite(data.table(v = x), tf); readLines(tf, encoding = "UTF-8")[-1] }
# MOVER 描述病人特征或结局的计数：1–10 写 <11，其余照写（千分位）
f19_mask <- function(x) ifelse(!is.na(x) & x >= 1 & x <= 10, "<11", ifelse(is.na(x), "NA", formatC(x, format = "d", big.mark = ",")))
f19_n <- function(x) ifelse(is.na(x), "NA", formatC(x, format = "d", big.mark = ","))

# ---------- B 部分 ----------
# 样条对比：log OR(x vs x0) = (b(x) − b(x0))ᵀβ，b 为冻结的 Hmisc::rcspline.eval(…, knots, inclx = TRUE)；SE = sqrt(cᵀ V c)；Wald 95% 区间
#   点估计的算式与冻结的 orx 逐字相同：b0 一次算 c(x0, xs)，exp(sum((b0[m, ] − b0[1, ]) * bb))
f19_sp_or <- function(bb, VV, knots, xs, x0 = 0, z = qnorm(.975)) {
  b0 <- Hmisc::rcspline.eval(c(x0, xs), knots = knots, inclx = TRUE)
  rbindlist(lapply(seq_along(xs), function(k) { m <- k + 1; cv <- b0[m, ] - b0[1, ]; lo <- sum(cv * bb); se <- sqrt(drop(t(cv) %*% VV %*% cv))
    data.table(x = xs[k], or = exp(sum((b0[m, ] - b0[1, ]) * bb)), log_or = lo, se = se, lo = exp(lo - z * se), hi = exp(lo + z * se)) })) }
# 另一种算法（只用于测例）：在全部系数上，两个设计行（协变量取相同的任意值，样条列分别为 x 与 x0）的线性预测之差及其方差
f19_sp_or_pred <- function(coef_all, V_all, sp_cols, knots, xs, x0 = 0, z = qnorm(.975), covval = NULL) {
  p <- length(coef_all); base <- if (is.null(covval)) rep(0.5, p) else covval
  rbindlist(lapply(xs, function(x) { r1 <- base; r0 <- base
    r1[sp_cols] <- Hmisc::rcspline.eval(x, knots = knots, inclx = TRUE)[1, ]; r0[sp_cols] <- Hmisc::rcspline.eval(x0, knots = knots, inclx = TRUE)[1, ]
    dv <- r1 - r0; lo <- sum(dv * coef_all); se <- sqrt(drop(t(dv) %*% V_all %*% dv))
    data.table(x = x, or = exp(lo), log_or = lo, se = se, lo = exp(lo - z * se), hi = exp(lo + z * se)) })) }
# 非线性：样条第 2 列（非线性项）系数的 1 自由度 Wald 检验
f19_wald_nonlin <- function(bb, VV) { st <- unname(bb[2]^2 / VV[2, 2]); c(stat = st, df = 1, p = pchisq(st, 1, lower.tail = FALSE)) }
# 似然比：线性模型（嵌套）与样条模型的偏差之差，1 自由度
f19_lr <- function(dev_lin, dev_spl) { st <- max(dev_lin - dev_spl, 0); c(stat = st, df = 1, p = pchisq(st, 1, lower.tail = FALSE)) }
