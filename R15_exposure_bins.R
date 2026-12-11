# ============================================================
# 阶段 15：Figure 2 底部暴露分布的分箱计数（只输出分箱汇总，不输出患者行）
# 分析队列与 05_main_analysis.R 相同（主模型变量完整的 730 台手术）。
# 分箱：0 分钟单独一箱，其后每 10 分钟一箱，至 P95（曲线显示范围）为止，P95 以上合为一箱。
# 任何计数 <11 的箱从右向左与相邻箱合并，直到所有箱 ≥11，因此输出中不出现 <11 的计数。
# 输出：output_safe/tables/R15_exposure_bins.csv
# ============================================================
source("config.R")
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
need <- c("primary", "min_below65", "age", "female", "asa", "proc_group", "mis", "case_min", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
stopifnot(all(need %in% names(a)))
m <- a[complete.cases(a[, need, with = FALSE])]
stopifnot(nrow(m) == 730)
x <- m$min_below65
p95 <- ceiling(quantile(x, 0.95, names = FALSE))
brk <- c(0, seq(10, floor(p95 / 10) * 10, by = 10), p95)
brk <- unique(brk)
# 箱：[0]、(0,10]、(10,20]、…、(·, P95]、(P95, max]
lo <- c(0, head(brk, -1), p95); hi <- c(0, brk[-1], Inf)
bins <- data.table(lo = lo, hi = hi)
bins[, n := mapply(function(l, h) if (h == 0) sum(x == 0) else sum(x > l & x <= h), lo, hi)]
# 合并 <11 的箱（0 分钟一箱不与其他箱合并；若它 <11 则不显示，实际 ≥11）
i <- nrow(bins)
while (i > 2) {
  if (bins$n[i] < 11) { bins$n[i - 1] <- bins$n[i - 1] + bins$n[i]; bins$hi[i - 1] <- bins$hi[i]; bins <- bins[-i] }
  i <- i - 1
}
if (bins$n[2] < 11 && nrow(bins) > 2) { bins$n[3] <- bins$n[3] + bins$n[2]; bins$lo[3] <- bins$lo[2]; bins <- bins[-2] }
bins[, shown := n >= 11]
bins[shown == FALSE, n := NA_integer_]
bins[, p95 := p95]
stopifnot(sum(bins$n, na.rm = TRUE) <= 730)
fwrite(bins, file.path(OUT_DIR, "tables", "R15_exposure_bins.csv"))
cat("bins:", nrow(bins), "; all shown >= 11:", all(bins$shown), "; total:", sum(bins$n, na.rm = TRUE), "\n")
