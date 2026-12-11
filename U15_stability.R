# ============================================================
# 稳定性检查（方案 v2 第 7 稿 §2.5、§3.7；U15）——v2 全部新分析的拟合共用
#   在 v1.1 规则（不收敛、任何警告或暴露系数为 NA 即失败）之上：从收敛值出发，以更严的收敛标准（epsilon 1e-14，maxit 200）再拟合一次；
#   任一暴露系数的相对变化 |Δb| / max(1, |b|) > 1e-6 即判为失败。完全或准完全分离时，glm.fit 可能报告已收敛且没有任何警告，而系数仍会继续增大。
# 计数：只因这一检查而失败的拟合（已通过 v1.1 规则）单独计数（STAB$n_fail_stab），v1.1 规则下的失败另计（STAB$n_fail_v11），供各报告单独一列。
#   stab_snapshot() / stab_reason(before) 用于把一次重抽样（或一次重复）的失败归因为「v1.1 规则」或「仅因稳定性检查」。
# 使用者：U11_moduleE.R::fit1、U12_lib.R::fit_glm（模块 H、I、§2.6 敏感性模型）、U10_T5_lib.R::fitw（模块 F 的每个重复）、
#        U14_T5_lib.R::fitw_stack（叠加数据，另有接受「拟合概率接近 0 或 1」警告的规则）
# 不改 v1.1 已完成的分析（v1.1 的脚本不调用本文件）
# U16 改动（待决定第 1 项，作者确认）：再拟合不再用 tryCatch 包住。再拟合时的运行错误（本机的瞬时错误）原来被记成「稳定性失败」，
#   现在向上传给调用方的 retry_call（同一输入最多 3 次；3 次都失败记为「运行错误」）。检查次数只在再拟合完成后才加 1。判定规则不变
# ============================================================
STAB_TOL <- 1e-6
STAB <- new.env()
stab_reset <- function() { STAB$n_check <- 0L; STAB$n_fail_stab <- 0L; STAB$n_fail_v11 <- 0L; invisible(NULL) }
stab_reset()
stab_snapshot <- function() c(v11 = STAB$n_fail_v11, stab = STAB$n_fail_stab)
stab_reason <- function(before) { d <- stab_snapshot() - before; if (d[["v11"]] > 0) "v11" else if (d[["stab"]] > 0) "stab" else "none" }
note_v11_fail <- function() { STAB$n_fail_v11 <- STAB$n_fail_v11 + 1L; invisible(NULL) }
# X、y：拟合用的设计矩阵与结局；coef：已收敛的系数；k：暴露系数的列号。返回 TRUE = 通过
stab_ok <- function(X, y, coef, k) {
  st <- coef; st[is.na(st)] <- 0
  f2 <- suppressWarnings(glm.fit(X, y, family = binomial(), start = st, control = glm.control(epsilon = 1e-14, maxit = 200)))   # U16：出错不在这里捕获
  STAB$n_check <- STAB$n_check + 1L
  ok <- all(is.finite(f2$coefficients[k])) && max(abs(f2$coefficients[k] - coef[k]) / pmax(1, abs(coef[k]))) <= STAB_TOL
  if (!ok) STAB$n_fail_stab <- STAB$n_fail_stab + 1L
  ok
}
