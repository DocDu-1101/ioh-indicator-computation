# ============================================================
# 暴露引擎单元测试（人工构造的玩具序列，不含任何患者数据）
# 运行：Rscript tests/test_exposure_engine.R   （在项目根目录）
# 输出：每个测试 PASS/FAIL；output_safe/R5_unit_tests.txt
# ============================================================
suppressPackageStartupMessages(library(data.table))
source("R_exposure_engine.R")
T0 <- as.POSIXct("2000-01-01 08:00:00", tz = "UTC")
mk <- function(id, mins, maps, is_map = TRUE, source = "有创动脉")
  data.table(LOG_ID = id, t = T0 + mins * 60, map = maps, is_map = is_map, source = source)
win <- function(id, a, b) data.table(LOG_ID = id, win_start = T0 + a * 60, win_end = T0 + b * 60)
res <- list(); out <- character()
check <- function(name, got, want, tol = 1e-9) {
  ok <- isTRUE(all.equal(unname(got), unname(want), tolerance = tol))
  line <- sprintf("%s  %s  got=%s want=%s", if (ok) "PASS" else "FAIL", name, paste(signif(got, 6), collapse = ","), paste(signif(want, 6), collapse = ","))
  out <<- c(out, line); cat(line, "\n"); res[[name]] <<- ok
}

# ---- 测试 1：规则采样，延续上限 15 分钟起作用 ----
# 窗口 0–60 分钟；读数 0 分(70)、10(60)、20(50)、30(80)
# 时长：0–10 → 10（70）；10–20 → 10（60）；20–30 → 10（50）；30–45 → 15（80，受 15 分钟上限）
b1 <- mk(rep("A", 4), c(0, 10, 20, 30), c(70, 60, 50, 80))
b1 <- rbind(b1, mk(rep("A", 6), c(1, 2, 3, 4, 5, 6) + 100, rep(90, 6)))  # 窗口外的读数（应被丢弃）
r1 <- bp_metrics(b1, win("A", 0, 60), art_min = 1)
check("T1 monitored_min", r1$monitored_min, 45)
check("T1 min_below65", r1$min_below, 20)
check("T1 min_below55", r1$min_below55, 10)
check("T1 AUC65 (mmHg*min)", r1$auc, 5 * 10 + 15 * 10)
check("T1 TWA65 (mmHg)", r1$twa, 200 / 45)
check("T1 n_readings", r1$n_readings, 4)

# ---- 测试 2：监测缺口不能计入低血压或正常，也不能拼成连续事件 ----
# 窗口 0–50；读数 0 分(60)、40 分(60)；0–15 计 15 分钟，15–40 的 25 分钟缺口不计，40–50 计 10 分钟
r2 <- bp_metrics(mk(c("B", "B"), c(0, 40), c(60, 60)), win("B", 0, 50), art_min = 1)
check("T2 monitored_min (gap excluded)", r2$monitored_min, 25)
check("T2 min_below65 (gap not counted)", r2$min_below, 25)
r2b <- bp_metrics(mk(c("B", "B"), c(0, 40), c(60, 60)), win("B", 0, 50), art_min = 1, carry = 5)
check("T2 carry=5: min_below65", r2b$min_below, 10)

# ---- 测试 3：同一时间点直接 MAP 优先；最后一个读数截止于窗口末端 ----
b3 <- rbind(mk("C", 0, 60, is_map = TRUE), mk("C", 0, 90, is_map = FALSE), mk("C", 5, 70))
r3 <- bp_metrics(b3, win("C", 0, 8), art_min = 1)
check("T3 direct MAP preferred (below65 = 5)", r3$min_below, 5)
check("T3 last reading capped at window end", r3$monitored_min, 8)
# 两个直接 MAP 同一时间：取中位数 (60+64)/2 = 62 < 65
b3b <- rbind(mk("C2", 0, 60), mk("C2", 0, 64))
check("T3b median of simultaneous direct MAPs", bp_metrics(b3b, win("C2", 0, 4), art_min = 1)$auc, (65 - 62) * 4)

# ---- 测试 4：数据源规则（整台 vs 混合时间点） ----
# 有创读数 3 个（10、11、12 分），袖带读数在 0 与 20 分；art_min = 10 时整台用袖带；hybrid 时 10–12 用有创
b4 <- rbind(mk(rep("D", 3), 10:12, c(50, 50, 50), source = "有创动脉"),
            mk(c("D", "D"), c(0, 20), c(80, 80), source = "无创袖带"))
r4c <- bp_metrics(b4, win("D", 0, 30), art_min = 10, mode = "case")
check("T4 case rule: cuff only, below65 = 0", r4c$min_below, 0)
r4h <- bp_metrics(b4, win("D", 0, 30), art_min = 10, mode = "hybrid")
# 混合规则：10、11 分各延续 1 分钟，12 分的有创读数延续到 20 分的袖带读数（8 分钟）→ 1 + 1 + 8 = 10
check("T4 hybrid: arterial 10-20 counted as hypotension (10 min)", r4h$min_below, 10)
check("T4 hybrid: monitored 0-30 = 10+1+1+8+10", r4h$monitored_min, 30)

# ---- 测试 5：伪差范围 ----
r5 <- bp_metrics(mk(c("E", "E", "E"), c(0, 5, 10), c(15, 60, 210)), win("E", 0, 15), art_min = 1)
check("T5 artefacts (<20, >200) removed; only 5-15 kept", r5$monitored_min, 10)

# ---- 测试 6：不填补（每个读数最多代表 1 分钟） ----
r6 <- bp_metrics(mk(rep("F", 3), c(0, 5, 10), c(60, 60, 60)), win("F", 0, 20), art_min = 1, cap_fixed = 1)
check("T6 no fill: 3 readings x 1 min", r6$min_below, 3)

n_fail <- sum(!unlist(res))
out <- c(out, sprintf("\n合计：%d 项，FAIL %d 项", length(res), n_fail))
cat(tail(out, 1), "\n")
if (dir.exists("output_safe")) writeLines(c("暴露引擎单元测试（玩具序列）", out), "output_safe/R5_unit_tests.txt", useBytes = TRUE)
if (n_fail > 0) quit(status = 1)
