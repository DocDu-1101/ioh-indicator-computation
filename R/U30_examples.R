# ============================================================
# U30 E：合成示例（不用任何患者数据）。手算的结果写成断言，用冻结的模块 M 函数（R/U28_lib_m.R::m_run、m_segments、m_d3 等，经 source() 调用）复现；
#   并写成补充材料 S8 计算示例的格式（逐分钟列表）→ manuscript/_supp_parts/U30_examples.md
#   示例 1（聚合）：3 分钟 MAP 50、其余 70 的短暂发作，跨两个五分钟窗口——全分辨率、五分钟中位数、五分钟点采样各记录多少分钟；
#     另一个只有 3 分钟动脉记录的不完整窗口，说明有效性规则怎样把它变成未覆盖
#   示例 2（来源顺序）：袖带 80 在沿用期内，同时动脉记录到 55——「先合并来源再沿用」与「各自沿用再取较高者」各记录多少低血压分钟
#   运行：Rscript R/U30_examples.R（单元测试 tests/test_U30_examples.R 调用同一脚本）
# ============================================================
suppressPackageStartupMessages(library(data.table))
source("U_moduleA_engine.R"); source("R/U28_lib_m.R")
mins <- function(m) m * 60
mk <- function(id, t_min, map, src) data.table(LOG_ID = id, t = mins(t_min), map = map, is_map = TRUE, src = src)
win_of <- function(id, ws_min, we_min) data.table(LOG_ID = id, eng_ws = mins(ws_min), eng_we = mins(we_min), spec_ws = mins(ws_min), spec_we = mins(we_min))
# 五分钟点采样（与 R/U30_aggregation.R 的 D-b 相同的写法）
m_d3_point <- function(art_p, win, phase_min) {
  W <- win[, { b <- c(ws, sseq(ws + phase_min * 60, we, D3_LEN), we); b <- sort(unique(pmin(pmax(b, ws), we))); .(w0 = head(b, -1), w1 = tail(b, -1)) }, by = LOG_ID][w1 > w0]
  a <- art_p[, .(map = median(map)), by = .(LOG_ID, m = floor(t / 60) * 60)]
  merge(W[, m := floor(w0 / 60) * 60], a, by = c("LOG_ID", "m"))[, .(LOG_ID, t0 = w0, t1 = w1, map)] }
run_point <- function(rd, W) { win <- m_win(W, "spec"); pp <- m_points(rd, win, FALSE); IV <- m_d3_point(pp$p[src == "art"], win, 0L)
  m_count(m_segments(pp$p, IV, win, "spec", CARRY_SPEC, character()), win) }
seg_of <- function(rd, W, res, sep = FALSE) { win <- m_win(W, "spec"); pp <- m_points(rd, win, FALSE)
  IV <- if (identical(res, "full")) NULL else if (identical(res, "point")) m_d3_point(pp$p[src == "art"], win, 0L) else m_d3(pp$p[src == "art"], win, 0L)
  if (sep) m_segments_separate(pp$p, win, CARRY_SPEC)$seg else m_segments(pp$p, IV, win, "spec", CARRY_SPEC, character())$seg }
val_at <- function(seg, id, m) { r <- seg[LOG_ID == id & a <= mins(m) + 30 & b > mins(m) + 30]; if (nrow(r)) r$v[1] else NA_real_ }
fmt <- function(v) ifelse(is.na(v), "—", ifelse(v < 65, sprintf("**%g**", v), sprintf("%g", v)))
# ---------- 示例 1a：短暂发作跨两个窗口（窗口 0–20 分钟，动脉每分钟一个读数） ----------
map1 <- rep(70, 20); map1[9:11] <- 50                                                           # 第 8、9、10 分钟为 50
rd1 <- mk("ex1a", 0:19, map1, "art"); W1 <- win_of("ex1a", 0, 20)
r_full <- m_run(rd1, W1, "spec", "spec", CARRY_SPEC, "full"); r_med <- m_run(rd1, W1, "spec", "spec", CARRY_SPEC, 0L); r_pt <- run_point(rd1, W1)
stopifnot(r_full$H == 3, r_full$U == 0, r_med$H == 0, r_med$U == 0, r_pt$H == 5, r_pt$U == 0)   # 手算：3、0、5 分钟
# ---------- 示例 1b：只有 3 分钟动脉记录的不完整窗口（窗口 0–18 分钟；最后一个窗口 15–18 分钟只观测 180 秒 < 240 秒） ----------
map2 <- c(rep(70, 15), rep(50, 3)); rd2 <- mk("ex1b", 0:17, map2, "art"); W2 <- win_of("ex1b", 0, 18)
s_full <- m_run(rd2, W2, "spec", "spec", CARRY_SPEC, "full"); s_med <- m_run(rd2, W2, "spec", "spec", CARRY_SPEC, 0L)
stopifnot(s_full$H == 3, s_full$U == 0, s_med$H == 0, s_med$U == 3)                             # 手算：全分辨率 3 分钟低于 65；中位数下该窗口无效、无袖带值 → 3 分钟未覆盖
# ---------- 示例 2：来源顺序（窗口 0–10 分钟；袖带 80 在第 0 分钟；动脉 55 在第 2、3 分钟） ----------
rd3 <- rbind(mk("ex2", 0, 80, "cuff"), mk("ex2", c(2, 3), c(55, 55), "art")); W3 <- win_of("ex2", 0, 10)
o_first <- m_run(rd3, W3, "spec", "spec", CARRY_SPEC, "full", sep = FALSE); o_sep <- m_run(rd3, W3, "spec", "spec", CARRY_SPEC, "full", sep = TRUE)
stopifnot(o_first$H == 6, o_first$U == 2, o_sep$H == 3, o_sep$U == 2)                          # 手算：先合并 6 分钟；各自沿用再取较高者 3 分钟；两者都有 2 分钟未覆盖
# ---------- 逐分钟列表（S8 计算示例的格式） ----------
tab1 <- function(id, rd, W, n, cols) { sF <- seg_of(rd, W, "full"); sM <- seg_of(rd, W, 0L); sP <- seg_of(rd, W, "point")
  c(sprintf("| Minute | Arterial MAP | Full resolution | Five-minute median | Five-minute point sample |"), "|---|---|---|---|---|",
    vapply(0:(n - 1), function(m) { a <- rd[LOG_ID == id & t == mins(m) & src == "art"]$map; sprintf("| %d | %s | %s | %s | %s |", m, if (length(a)) fmt(a) else "—", fmt(val_at(sF, id, m)), fmt(val_at(sM, id, m)), fmt(val_at(sP, id, m))) }, "")) }
sF2 <- seg_of(rd3, W3, "full"); sS2 <- seg_of(rd3, W3, "full", sep = TRUE)
tab2 <- c("| Minute | Arterial MAP | Cuff MAP | Sources combined, then carried forward | Each source carried forward, then the higher value |", "|---|---|---|---|---|",
  vapply(0:9, function(m) { a <- rd3[t == mins(m) & src == "art"]$map; cf <- rd3[t == mins(m) & src == "cuff"]$map
    sprintf("| %d | %s | %s | %s | %s |", m, if (length(a)) fmt(a) else "—", if (length(cf)) fmt(cf) else "—", fmt(val_at(sF2, "ex2", m)), fmt(val_at(sS2, "ex2", m))) }, ""))
md <- c("**Synthetic examples of aggregation and source order (U30, post hoc; no patient data).** Values counted below 65 mmHg are in bold; — no value (uncovered). Computed with the frozen functions of Module M (specification rules: higher of two sources, 5-minute carry-forward, window start at minute 0); the hand-calculated results are checked in `tests/test_U30_examples.R`.", "",
  "**Example 1a: a brief episode across two five-minute windows.** Window 0–20 minutes; arterial MAP every minute, 50 mmHg at minutes 8–10 and 70 mmHg otherwise.", "", tab1("ex1a", rd1, W1, 20), "",
  sprintf("Minutes below 65 mmHg: full resolution %g; five-minute medians %g (both windows have a median of 70); five-minute point sample %g (the window starting at minute 10 takes the value 50 for all 5 minutes).", r_full$H, r_med$H, r_pt$H), "",
  "**Example 1b: an incomplete window.** Window 0–18 minutes; arterial MAP 70 at minutes 0–14 and 50 at minutes 15–17; no cuff readings.", "", tab1("ex1b", rd2, W2, 18), "",
  sprintf("Full resolution: %g minutes below 65, %g uncovered. Five-minute medians: the last window (minutes 15–18) is observed for 180 seconds, less than the 240 seconds required, so it has no valid median and no cuff value covers it: %g minutes below 65, %g uncovered.", s_full$H, s_full$U, s_med$H, s_med$U), "",
  "**Example 2: the order of the source and gap rules.** Window 0–10 minutes; cuff MAP 80 at minute 0; arterial MAP 55 at minutes 2 and 3.", "", tab2, "",
  sprintf("Sources combined first, then carried forward: %g minutes below 65 (the arterial value 55 is carried to minute 8), %g uncovered. Each source carried forward first, then the higher value: %g minutes below 65 (the cuff value 80, carried to minute 5, masks the arterial 55 at minutes 2–4), %g uncovered.", o_first$H, o_first$U, o_sep$H, o_sep$U))
writeLines(md, file.path("manuscript", "_supp_parts", "U30_examples.md"), useBytes = TRUE)
cat("U30 examples: all hand-calculated results reproduced\n")
