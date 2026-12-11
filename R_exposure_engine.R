# ============================================================
# 术中低血压暴露计算引擎（投稿前审查阶段 5：从 03 中抽出，供单元测试和敏感性分析共用）
# 规则与 03_intraop_bp_exposure.R 完全相同：
#   1. 只保留时间窗 [win_start, win_end] 内、MAP 在伪差范围内的读数
#   2. 数据源：mode = "case" 时，有创读数 ≥ art_min 的手术整台用有创，否则整台用袖带（03 的规则）；
#              mode = "hybrid" 时，每个时间点有有创读数就用有创，没有就用袖带（post hoc）
#   3. 同一时间点多个读数：直接 MAP 优先，再取中位数
#   4. 每个读数延续到下一个读数，最多 carry 分钟，且不超过 win_end；
#      超过 carry 的缺口不计入任何类别（既不算低血压，也不算正常）
# 输入 bp：data.table，列 LOG_ID, t (POSIXct), map, is_map (逻辑), source（"有创动脉"/"无创袖带"）
#       win：data.table，列 LOG_ID, win_start, win_end
# 输出：每台手术一行：n_readings, bp_source, monitored_min, min_below<thr>, min_below55, auc, twa, map_median
# ============================================================
bp_metrics <- function(bp, win, carry = 15, thr = 65, thr2 = 55, rng = c(20, 200), art_min = 10,
                       mode = c("case", "hybrid"), cap_fixed = NULL) {
  mode <- match.arg(mode)
  b <- bp[!is.na(map) & !is.na(t) & map >= rng[1] & map <= rng[2]]
  b <- merge(b, win[!is.na(win_start) & !is.na(win_end), .(LOG_ID, win_start, win_end)], by = "LOG_ID")
  b <- b[t >= win_start & t <= win_end]
  if (mode == "case") {
    b[, n_art := sum(source == "有创动脉"), by = LOG_ID]
    b <- b[(n_art >= art_min & source == "有创动脉") | (n_art < art_min & source == "无创袖带")]
  } else {
    b[, has_art := any(source == "有创动脉"), by = .(LOG_ID, t)]
    b <- b[(has_art & source == "有创动脉") | (!has_art & source == "无创袖带")]
  }
  b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
  b <- b[keep == TRUE, .(map = median(map), source = source[1]), by = .(LOG_ID, t, win_start, win_end)]
  setorder(b, LOG_ID, t)
  b[, t_next := shift(t, type = "lead"), by = LOG_ID]
  # cap_fixed：每个读数最多只代表 cap_fixed 分钟（用于「不填补」）；否则用 carry
  cap <- if (is.null(cap_fixed)) carry else cap_fixed
  b[, t_stop := pmin(fifelse(is.na(t_next), win_end, t_next), t + cap * 60, win_end)]
  b[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]
  b[, .(n_readings = .N,
        bp_source = if (mode == "case") source[1] else if (all(source == "有创动脉")) "有创动脉" else if (all(source == "无创袖带")) "无创袖带" else "混合",
        monitored_min = sum(dur),
        min_below = sum(dur[map < thr]),
        min_below55 = sum(dur[map < thr2]),
        auc = sum(pmax(thr - map, 0) * dur),
        twa = sum(pmax(thr - map, 0) * dur) / sum(dur),
        map_median = median(map)), by = LOG_ID]
}

# 与 03 相同的读数预处理：从 flow_bp_parts 的原始行得到 map / is_map / source
prep_bp_rows <- function(bp) {
  nm <- bp$FLO_DISPLAY_NAME
  bp[, is_map  := grepl("MAP", nm)]
  bp[, is_pair := !is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)]
  bp[, source  := fifelse(grepl("ART|A-line", nm, ignore.case = TRUE), "有创动脉", "无创袖带")]
  bp <- bp[is_map | is_pair]
  v <- bp$MEAS_VALUE
  sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v)))
  dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
  bp[, map := fifelse(is_map, suppressWarnings(as.numeric(v)),
                      fifelse(grepl("/", v) & sys > dia, (sys + 2 * dia) / 3, NA_real_))]
  bp[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
  bp[!is.na(map) & !is.na(t)]
}
