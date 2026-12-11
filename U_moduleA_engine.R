# ============================================================
# 模块 A（补充方案 §3.2–3.5）：血压记录方式的降级版本与测量误差——区间引擎
# 时间一律用「秒」（numeric），与具体日期无关。每个版本表示为一组互不重叠的观测区间
#   iv = data.table(LOG_ID, t0, t1, map)：[t0, t1) 内 MAP 取值为 map；区间以外视为未观测。
# 延续规则与 R_exposure_engine.R 的 bp_metrics() 相同：每个读数延续到下一个读数，最多 carry 秒，不超过窗口末端；
# 单元测试（tests/test_U_moduleA_engine.R）核对本引擎与 bp_metrics() 在同一输入上给出相同的监测时长和低血压分钟。
# ============================================================

# 安全的等差序列：起点晚于终点时返回空
sseq <- function(from, to, by) if (from <= to) seq(from, to, by = by) else numeric()

# 读数 → 区间。r：LOG_ID, t（秒）, map；win：LOG_ID, ws, we（秒）。只用窗口内的读数（同 R0）。
readings_to_iv <- function(r, win, carry) {
  b <- merge(r[!is.na(map) & !is.na(t)], win, by = "LOG_ID")[t >= ws & t <= we]
  if (!nrow(b)) return(data.table(LOG_ID = character(), t0 = numeric(), t1 = numeric(), map = numeric()))
  setorder(b, LOG_ID, t)
  b[, t_next := shift(t, type = "lead"), by = LOG_ID]
  b[, t1 := pmin(fifelse(is.na(t_next), we, t_next), t + carry, we)]
  b[t1 > t, .(LOG_ID, t0 = t, t1, map)]
}

# 同一时间点多个读数：直接 MAP 优先，再取中位数（同 R0）；只保留伪差范围内的读数
dedupe_readings <- function(r, rng = c(20, 200)) {
  r <- r[!is.na(map) & map >= rng[1] & map <= rng[2]]
  if (!"is_map" %in% names(r)) r[, is_map := TRUE]
  r[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
  r[keep == TRUE, .(map = median(map)), by = .(LOG_ID, t)]
}

# 在参照版本 ref（区间）上按固定间隔取样：取样时刻 s = ws + phase + k*step（s ≤ we）；
# 取 s 时刻参照版本中有效的值（t0 ≤ s < t1）；s 落在参照未观测的时段则该时刻没有读数。
sample_snapshots <- function(ref, win, step, phase) {
  s <- win[, .(t = sseq(ws + phase, we, step)), by = LOG_ID]
  ref <- copy(ref); setkey(ref, LOG_ID, t0)
  s[, t_join := t]
  j <- ref[, .(LOG_ID, t_join = t0, t0, t1, map)][s, on = .(LOG_ID, t_join), roll = TRUE]
  j[!is.na(map) & t < t1, .(LOG_ID, t, map)]
}

# 窗口中位数（D3）：窗口 [ws + phase + k*len, +len) 与 [ws, we] 的交集；开头不足 len 的残窗也作为一个窗口。
# 窗口有效 = 参照版本在窗口内的观测时长 ≥ min_frac × len（按完整长度计，所以残窗通常无效）；
# 窗口值 = 窗口内参照读数（时刻落在窗口内的原始读数 rd）的中位数；有效窗口在整个 [w0, w1) 内取该值。
window_medians <- function(ref_iv, ref_rd, win, len = 300, phase = 0, min_frac = 0.8) {
  W <- win[, { b <- c(ws, sseq(ws + phase, we, len), we); b <- sort(unique(pmin(pmax(b, ws), we)))
               .(w0 = head(b, -1), w1 = tail(b, -1)) }, by = LOG_ID][w1 > w0]
  # 观测时长：参照区间与窗口的重叠
  ov <- merge(W, ref_iv, by = "LOG_ID", allow.cartesian = TRUE)[t1 > w0 & t0 < w1]
  ov <- ov[, .(obs = sum(pmin(t1, w1) - pmax(t0, w0))), by = .(LOG_ID, w0, w1)]
  md <- merge(W, ref_rd, by = "LOG_ID", allow.cartesian = TRUE)[t >= w0 & t < w1]
  md <- md[, .(map = median(map)), by = .(LOG_ID, w0, w1)]
  out <- merge(merge(W, ov, by = c("LOG_ID", "w0", "w1"), all.x = TRUE), md, by = c("LOG_ID", "w0", "w1"), all.x = TRUE)
  out[is.na(obs), obs := 0]
  out[obs >= min_frac * len - 1e-9 & !is.na(map), .(LOG_ID, t0 = w0, t1 = w1, map)]
}

# 分箱（D4）：每个值换成最近的分箱值；恰在两个分箱值中点时归到较低者（同 U1「归低」）
bin_nearest <- function(x, grid) {
  g <- sort(unique(grid)); mids <- (head(g, -1) + tail(g, -1)) / 2
  g[findInterval(x, mids, left.open = TRUE) + 1]
}

# 暴露指标：观测分钟、MAP<thr 分钟、AUC、TWA、最长连续 MAP<thr（分钟）及其边界是否接触未观测时段
iv_metrics <- function(iv, win, thr = 65) {
  setorder(iv, LOG_ID, t0)
  d <- copy(iv)[, dur := (t1 - t0) / 60]
  m <- d[, .(obs_min = sum(dur), min_below = sum(dur[map < thr]), auc = sum(pmax(thr - map, 0) * dur),
             twa = sum(pmax(thr - map, 0) * dur) / sum(dur)), by = LOG_ID]
  # 连续段：相邻区间首尾相接（t0 == 上一区间 t1）且都 <thr
  d[, low := map < thr]
  d[, contig_prev := abs(t0 - shift(t1, fill = -Inf)) <= 1e-6, by = LOG_ID]     # 与上一区间首尾相接
  d[, contig_next := abs(shift(t0, type = "lead", fill = Inf) - t1) <= 1e-6, by = LOG_ID]
  d[, brk := !low | low != shift(low, fill = FALSE) | !contig_prev, by = LOG_ID]
  d[, ep := cumsum(brk), by = LOG_ID]
  e <- d[low == TRUE, .(len = sum(dur), s = t0[1], f = t1[.N], cp = contig_prev[1], cn = contig_next[.N]), by = .(LOG_ID, ep)]
  # 边界接触未观测：段首不在窗口起点且不紧接上一观测区间；段尾不在窗口末端且下一观测区间不紧接
  e <- merge(e, win, by = "LOG_ID")
  e[, censored := (s > ws + 1e-6 & !cp) | (f < we - 1e-6 & !cn)]
  L <- e[order(LOG_ID, -len), .SD[1], by = LOG_ID][, .(LOG_ID, longest = len, longest_censored = censored)]
  m <- merge(m, L, by = "LOG_ID", all.x = TRUE)
  m[is.na(longest), `:=`(longest = 0, longest_censored = FALSE)]
  m[]
}

# 两个版本在共同观测时间上的交集：返回 LOG_ID, t0, t1, map_a, map_b
# 用区间重叠连接（foverlaps），避免逐对比较；foverlaps 按闭区间匹配，首尾相接的零长度重叠在最后去掉
iv_intersect <- function(a, b) {
  A <- a[, .(LOG_ID, s = t0, e = t1, map_a = map)]; B <- b[, .(LOG_ID, s = t0, e = t1, map_b = map)]
  setkey(B, LOG_ID, s, e)
  j <- foverlaps(A, B, by.x = c("LOG_ID", "s", "e"), by.y = c("LOG_ID", "s", "e"), nomatch = NULL)
  j[, .(LOG_ID, t0 = pmax(s, i.s), t1 = pmin(e, i.e), map_a, map_b)][t1 > t0][order(LOG_ID, t0)]
}

# 共同观测时间上的指标（误差分析用）：两个版本各自的 MAP<thr 分钟等
common_metrics <- function(a, b, win, thr = 65) {
  x <- iv_intersect(a, b)
  ma <- iv_metrics(x[, .(LOG_ID, t0, t1, map = map_a)], win, thr)
  mb <- iv_metrics(x[, .(LOG_ID, t0, t1, map = map_b)], win, thr)
  merge(ma, mb, by = "LOG_ID", suffixes = c("_ref", "_ver"))
}
