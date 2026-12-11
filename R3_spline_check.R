# ============================================================
# 投稿前审查 阶段 3（审计，不改变分析）：主样条模型的节点与对比复算
# 1. 报告节点位置（分钟）及其在暴露分布中的百分位
# 2. 用 rms::contrast 与独立手算（Harrell 限制性立方样条公式构造设计矩阵 × 系数；
#    方差 = 对比向量的协方差二次型，协方差取模型 vcov）计算 10 vs 0、IQR（P75 vs P25）、60 vs 0
#    两种方法应在数值误差内一致
# 只输出汇总：output_safe/R3_spline_check.txt、tables/R3_spline_check.csv
# ============================================================
source("config.R")
suppressPackageStartupMessages(library(rms))
rep_ <- open_report(file.path(OUT_DIR, "R3_spline_check.txt"))
w <- rep_$w
w("主样条模型节点与对比复算（投稿前审查阶段 3）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

# ---- 数据准备：与 05 相同 ----
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
setorder(a, LOG_ID)
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, log_dur := log(case_min)]
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
m <- droplevels(a[complete.cases(a[, c("primary", "min_below65", COVS), with = FALSE])])
dd <- datadist(m); options(datadist = "dd")
f <- lrm(as.formula(paste("primary ~ rcs(min_below65, 3) +", paste(COVS, collapse = " + "))), data = m, x = TRUE, y = TRUE)

an <- anova(f)
w("\nn = ", fmt_n(nrow(m)), "；事件 = ", fmt_n(sum(m$primary)), "；模型自由度 = ", f$stats["d.f."],
  sprintf("；每自由度事件数 %.1f", sum(m$primary) / f$stats["d.f."]))
w(sprintf("整体 Wald 检验（暴露 %d 自由度）P = %.4f；非线性检验 P = %.4f",
          an[grep("^min_below65", rownames(an))[1], "d.f."], an[grep("^min_below65", rownames(an))[1], "P"],
          an[grep("Nonlinear", rownames(an))[1], "P"]))

# ---- 1. 节点 ----
k <- f$Design$parms$min_below65
Fx <- ecdf(m$min_below65)
w("\n## 1. 节点")
w("rms 默认节点位置（rcs(x, 3)，由 Hmisc::rcspline.eval 按默认规则自动选取；下列百分位为实际位置）")
for (i in seq_along(k)) w(sprintf("  节点 %d：%.2f 分钟；在暴露分布中的百分位（ecdf）%.1f%%", i, k[i], 100 * Fx(k[i])))
w(sprintf("  暴露为 0 分钟的比例：%.1f%%", 100 * mean(m$min_below65 == 0)))
w("参照值：0 分钟（对比均以 x0 为参照）")

# ---- 2. 手算基函数（Harrell，norm = 2） ----
rcs_basis <- function(x, t) {
  kk <- length(t); pp <- function(z) pmax(z, 0)^3
  nl <- sapply(seq_len(kk - 2), function(j)
    (pp(x - t[j]) - pp(x - t[kk - 1]) * (t[kk] - t[j]) / (t[kk] - t[kk - 1]) +
       pp(x - t[kk]) * (t[kk - 1] - t[j]) / (t[kk] - t[kk - 1])) / (t[kk] - t[1])^2)
  cbind(x, nl)
}
sp_cols <- grep("^min_below65", colnames(f$x))
B_model <- f$x[, sp_cols, drop = FALSE]
B_hand  <- rcs_basis(m$min_below65, k)
w("\n## 2. 设计矩阵核对：手算基函数与模型 x 矩阵的最大绝对差 = ", sprintf("%.3e", max(abs(B_model - B_hand))))

beta <- coef(f); V <- vcov(f)
nm_sp <- names(beta)[grep("^min_below65", names(beta))]
hand <- function(x1, x0) {
  dvec <- as.numeric(rcs_basis(x1, k) - rcs_basis(x0, k))
  est <- sum(dvec * beta[nm_sp]); se <- sqrt(as.numeric(t(dvec) %*% V[nm_sp, nm_sp] %*% dvec))
  c(log_or = est, se = se)
}
viarms <- function(x1, x0) {
  ct <- contrast(f, list(min_below65 = x1), list(min_below65 = x0))
  c(log_or = as.numeric(ct$Contrast), se = as.numeric(ct$SE))
}
qq <- quantile(m$min_below65, c(.25, .75), names = FALSE)
cmp <- list(c("10 vs 0", 10, 0), c(sprintf("IQR %.0f vs %.0f", qq[2], qq[1]), qq[2], qq[1]), c("60 vs 0", 60, 0))
res <- rbindlist(lapply(cmp, function(cc) {
  x1 <- as.numeric(cc[2]); x0 <- as.numeric(cc[3]); r <- viarms(x1, x0); h <- hand(x1, x0)
  data.table(contrast = cc[1], x1 = x1, x0 = x0,
             or_rms = exp(r["log_or"]), lo_rms = exp(r["log_or"] - qnorm(.975) * r["se"]), hi_rms = exp(r["log_or"] + qnorm(.975) * r["se"]),
             or_hand = exp(h["log_or"]), lo_hand = exp(h["log_or"] - qnorm(.975) * h["se"]), hi_hand = exp(h["log_or"] + qnorm(.975) * h["se"]),
             diff_logor = abs(r["log_or"] - h["log_or"]), diff_se = abs(r["se"] - h["se"]))
}))
w("\n## 3. 对比：rms::contrast vs 手算（OR 与 95% CI；差值为 log OR 与 SE 的绝对差）")
w(table_text(res[, .(contrast, rms = sprintf("%.3f (%.3f-%.3f)", or_rms, lo_rms, hi_rms),
                     hand = sprintf("%.3f (%.3f-%.3f)", or_hand, lo_hand, hi_hand),
                     diff_logor = sprintf("%.2e", diff_logor), diff_se = sprintf("%.2e", diff_se))]))
ok <- max(res$diff_logor, res$diff_se) < 1e-8
w("两种算法一致（误差 <1e-8）：", if (ok) "PASS" else "FAIL")
w("说明：rms::contrast 的 CI 用 t/正态临界值 1.96（qnorm），与手算相同；协方差均取 vcov(f)。")
fwrite(res, file.path(OUT_DIR, "tables", "R3_spline_check.csv"))
rep_$close()
