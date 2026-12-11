# ============================================================
# 模块 A 区间引擎（U_moduleA_engine.R）单元测试：人工构造的合成序列，不含任何患者数据
# 运行：Rscript tests/test_U_moduleA_engine.R（在项目根目录）
# 输出：每个测试 PASS/FAIL；output_safe/U_moduleA_unit_tests.txt；任何 FAIL 时以错误退出
# ============================================================
suppressPackageStartupMessages(library(data.table))
source("R_exposure_engine.R")
source("U_moduleA_engine.R")
res <- list(); out <- character()
check <- function(name, got, want, tol = 1e-9) {
  ok <- isTRUE(all.equal(unname(got), unname(want), tolerance = tol))
  line <- sprintf("%s  %s  got=%s want=%s", if (ok) "PASS" else "FAIL", name, paste(signif(got, 6), collapse = ","), paste(signif(want, 6), collapse = ","))
  out <<- c(out, line); cat(line, "\n"); res[[name]] <<- ok
}
M <- 60
rd <- function(id, mins, maps) data.table(LOG_ID = id, t = mins * M, map = maps)
wn <- function(id, a, b) data.table(LOG_ID = id, ws = a * M, we = b * M)

# ---- T1 与 bp_metrics() 一致：规则读数、缺口、窗口外读数 ----
r <- rbind(rd("A", c(0, 10, 20, 30), c(70, 60, 50, 80)), rd("A", 101:106, rep(90, 6)))
iv <- readings_to_iv(r, wn("A", 0, 60), carry = 15 * M)
m <- iv_metrics(iv, wn("A", 0, 60))
check("T1 observed minutes (carry 15)", m$obs_min, 45)
check("T1 minutes MAP<65", m$min_below, 20)
check("T1 AUC65", m$auc, 5 * 10 + 15 * 10)

# ---- T2 随机合成序列：与 bp_metrics() 逐例一致（含不规则间隔与长缺口） ----
set.seed(1)
syn <- rbindlist(lapply(1:30, function(i) { k <- sample(5:60, 1); tt <- sort(sample(0:400, k)); rd(sprintf("S%02d", i), tt, round(runif(k, 40, 110))) }))
W <- syn[, .(ws = 0, we = 420 * M), by = LOG_ID]
for (cr in c(1, 2, 5, 15)) {
  a <- iv_metrics(readings_to_iv(syn, W, carry = cr * M), W)
  T0 <- as.POSIXct("2000-01-01", tz = "UTC")
  b <- bp_metrics(syn[, .(LOG_ID, t = T0 + t, map, is_map = TRUE, source = "有创动脉")],
                  W[, .(LOG_ID, win_start = T0 + ws, win_end = T0 + we)], carry = cr, art_min = 1)
  x <- merge(a, b, by = "LOG_ID")
  check(sprintf("T2 carry=%d: observed minutes = bp_metrics monitored_min (max |diff|)", cr), max(abs(x$obs_min - x$monitored_min)), 0, tol = 1e-8)
  check(sprintf("T2 carry=%d: minutes <65 = bp_metrics (max |diff|)", cr), max(abs(x$min_below.x - x$min_below.y)), 0, tol = 1e-8)
}

# ---- T3 阈值边界：65 不算低血压，64.9 算 ----
iv3 <- readings_to_iv(rd("B", c(0, 1, 2), c(65, 64.9, 65)), wn("B", 0, 3), carry = 2 * M)
check("T3 MAP=65 not below, 64.9 below", iv_metrics(iv3, wn("B", 0, 3))$min_below, 1)

# ---- T4 长缺口：超过延续上限的部分不计入任何类别 ----
iv4 <- readings_to_iv(rd("C", c(0, 30), c(50, 50)), wn("C", 0, 32), carry = 2 * M)
m4 <- iv_metrics(iv4, wn("C", 0, 32))
check("T4 long gap: observed minutes", m4$obs_min, 4)
check("T4 long gap: minutes <65", m4$min_below, 4)
check("T4 long gap splits episodes: longest", m4$longest, 2)
check("T4 longest episode adjacent to gap is censored", m4$longest_censored, TRUE)

# ---- T5 取样（D1/D2）：在参照中当时有效的值；未观测时刻没有读数；不同起点 ----
ref5 <- readings_to_iv(rd("D", 0:20, c(70:80, 60:69)), wn("D", 0, 21), carry = 2 * M)   # 每分钟一个读数
s0 <- sample_snapshots(ref5, wn("D", 0, 21), step = 3 * M, phase = 0)
check("T5 phase 0 sample times (min)", s0$t / M, c(0, 3, 6, 9, 12, 15, 18, 21)[1:7])
check("T5 phase 0 values", s0$map, c(70, 73, 76, 79, 61, 64, 67))
s1 <- sample_snapshots(ref5, wn("D", 0, 21), step = 3 * M, phase = 1 * M)
check("T5 phase 1 sample times", s1$t / M, c(1, 4, 7, 10, 13, 16, 19))
gap <- readings_to_iv(rd("E", c(0, 1, 10, 11), c(70, 70, 50, 50)), wn("E", 0, 12), carry = 2 * M)   # 3–10 分钟未观测
s5 <- sample_snapshots(gap, wn("E", 0, 12), step = 3 * M, phase = 0)
check("T5 samples at unobserved times (3, 6, 9, 12) dropped", s5$t / M, 0)
d1 <- readings_to_iv(s0, wn("D", 0, 21), carry = 3 * M)
check("T5 D1 intervals: observed minutes (carry 3, last to window end)", iv_metrics(d1, wn("D", 0, 21))$obs_min, 21)

# ---- T6 5 分钟窗口中位数（D3）：覆盖 ≥80% 才有效；残窗；偶数个读数取平均 ----
r6 <- rd("F", 0:9, c(60, 62, 64, 66, 68, 70, 70, 70, 90, 90))
iv6 <- readings_to_iv(r6, wn("F", 0, 10), carry = 1 * M)
d3 <- window_medians(iv6, r6, wn("F", 0, 10), len = 5 * M, phase = 0)
check("T6 two full windows valid", nrow(d3), 2)
check("T6 window medians", d3$map, c(64, 70))
r6b <- rd("G", c(0, 1, 2, 3), c(60, 60, 60, 60))                    # 观测 4 分钟 = 80%（边界，有效）
d3b <- window_medians(readings_to_iv(r6b, wn("G", 0, 5), carry = 1 * M), r6b, wn("G", 0, 5), len = 5 * M)
check("T6 exactly 80% coverage is valid", nrow(d3b), 1)
r6c <- rd("H", c(0, 1, 2), c(60, 60, 60))                           # 观测 3 分钟 = 60%（无效）
d3c <- window_medians(readings_to_iv(r6c, wn("H", 0, 5), carry = 1 * M), r6c, wn("H", 0, 5), len = 5 * M)
check("T6 60% coverage is invalid", nrow(d3c), 0)
d3p <- window_medians(iv6, r6, wn("F", 0, 10), len = 5 * M, phase = 2 * M)   # 残窗 0–2 分钟（40%）无效；2–7 有效；7–10 残窗无效
check("T6 phase 2: only the full window 2–7 is valid", d3p$t0 / M, 2)
check("T6 phase 2: median of readings at 2..6", d3p$map, 68)
r6d <- rd("I", c(0, 1, 2, 3), c(60, 62, 64, 66))
d3d <- window_medians(readings_to_iv(r6d, wn("I", 0, 5), carry = 2 * M), r6d, wn("I", 0, 5), len = 5 * M)
check("T6 even number of readings: mean of middle two", d3d$map, 63)

# ---- T7 分箱（D4）：最近分箱值；中点归低；超出范围取最外分箱值 ----
g <- c(59, 63, 66.33, 69)
check("T7 nearest bin", bin_nearest(c(60, 62, 64.6, 64.7, 68), g), c(59, 63, 63, 66.33, 69))
check("T7 exact midpoint goes to lower bin", bin_nearest(c(61, 64.5), c(59, 63, 66, 69)), c(59, 63))
check("T7 clamp outside range", bin_nearest(c(20, 200), g), c(59, 69))

# ---- T8 最长连续低血压：两段低血压之间有正常值；首尾在窗口端点不算截断 ----
r8 <- rd("J", 0:9, c(60, 60, 60, 80, 55, 55, 55, 55, 80, 80))
m8 <- iv_metrics(readings_to_iv(r8, wn("J", 0, 10), carry = 1 * M), wn("J", 0, 10))
check("T8 longest episode", m8$longest, 4)
check("T8 not censored", m8$longest_censored, FALSE)
check("T8 cumulative minutes <65", m8$min_below, 7)

# ---- T9 共同观测时间 ----
a9 <- data.table(LOG_ID = "K", t0 = c(0, 300), t1 = c(200, 600), map = c(60, 70))
b9 <- data.table(LOG_ID = "K", t0 = c(100), t1 = c(400), map = c(80))
x9 <- iv_intersect(a9, b9)
check("T9 intersection intervals", c(x9$t0, x9$t1), c(100, 300, 200, 400))
x9b <- iv_intersect(data.table(LOG_ID = "L", t0 = c(0, 100), t1 = c(100, 200), map = c(60, 61)),
                    data.table(LOG_ID = "L", t0 = 100, t1 = 150, map = 70))
check("T9b touching endpoints give no zero-length overlap", c(nrow(x9b), x9b$t0, x9b$t1, x9b$map_a), c(1, 100, 150, 61))
cm <- common_metrics(a9, b9, data.table(LOG_ID = "K", ws = 0, we = 600))
check("T9 common observed minutes", cm$obs_min_ref, 200 / 60)
check("T9 reference minutes <65 on common time", cm$min_below_ref, 100 / 60)
check("T9 version minutes <65 on common time", cm$min_below_ver, 0)

n_fail <- sum(!unlist(res))
dir.create("output_safe", showWarnings = FALSE)
writeLines(c(sprintf("模块 A 区间引擎单元测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out,
             sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)), "output_safe/U_moduleA_unit_tests.txt")
if (n_fail > 0) stop(n_fail, " 项单元测试失败")
cat("全部通过：", length(res), "项\n")
