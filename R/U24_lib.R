# ============================================================
# U24 共用函数（2026-10-20；post hoc）：发作列表、MOVER 肌酐（按 MRN + 时间窗）、KDIGO、同次住院再次手术
# 需先 source：config.R、U_moduleA_engine.R、U_vitaldb_prep.R、R_exposure_engine.R、U_retry.R、U9_tools.R、U9b_lib.R、U10_outcome_guard.R、
#   U10_T5_lib.R、U11_gamma.R、U12_lib.R（与 R/U23_posthoc_clinical.R 相同）
# 不改任何已有函数；这里的函数只复制已有规则的步骤，并在调用处与已有结果逐台核对
# ============================================================
suppressPackageStartupMessages(library(arrow))

# ---------- 发作 ----------
# bp_intervals：与 R_exposure_engine.R::bp_metrics(mode = "case") 第 17–34 行完全相同的步骤，保留每个读数的代表区间 [t, t_stop)
bp_intervals <- function(bp, win, carry = 15, rng = c(20, 200), art_min = 10) {
  b <- bp[!is.na(map) & !is.na(t) & map >= rng[1] & map <= rng[2]]
  b <- merge(b, win[!is.na(win_start) & !is.na(win_end), .(LOG_ID, win_start, win_end)], by = "LOG_ID")
  b <- b[t >= win_start & t <= win_end]
  b[, n_art := sum(source == "有创动脉"), by = LOG_ID]
  b <- b[(n_art >= art_min & source == "有创动脉") | (n_art < art_min & source == "无创袖带")]
  b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
  b <- b[keep == TRUE, .(map = median(map), source = source[1]), by = .(LOG_ID, t, win_start, win_end)]
  setorder(b, LOG_ID, t)
  b[, t_next := shift(t, type = "lead"), by = LOG_ID]
  b[, t_stop := pmin(fifelse(is.na(t_next), win_end, t_next), t + carry * 60, win_end)]
  b[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]
  b[]
}
# 发作：相邻两个区间首尾相接（上一区间的 t_stop 恰好等于下一读数时刻，即中间没有超过 carry 的缺口）且都 MAP < thr 时属于同一发作；
#   长度为 0 的发作（只有落在窗口末端的单个读数）不计。各发作长度之和 = bp_metrics 的 min_below（调用处逐台核对）
episodes_of <- function(b, thr = 65) {
  x <- b[, .(LOG_ID, low = map < thr, cont = !is.na(t_next) & t_stop == t_next, dur)]
  x[, joined := shift(low, fill = FALSE) & shift(cont, fill = FALSE), by = LOG_ID]
  x[, ep := cumsum(low & !joined), by = LOG_ID]
  x[low == TRUE, .(len = sum(dur)), by = .(LOG_ID, ep)][len > 0]
}
# 每台手术的累计分钟：各发作截断到 cap 分钟后求和（cap = Inf 即原值）；没有发作的手术为 0
capped_minutes <- function(ep, ids, cap = Inf) {
  s <- ep[, .(m = sum(pmin(len, cap))), by = LOG_ID]
  out <- data.table(LOG_ID = ids)[s, m := i.m, on = "LOG_ID"]; out[is.na(m), m := 0]; out$m
}
# MOVER：R0 的时间窗（03 / R5_exposure_audit.R 第 19–24 行）与血压读数（flow_bp_parts，prep_bp_rows）
mover_bp_inputs <- function(ids) {
  info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ids]
  info[, `:=`(in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM), an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
  info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
  info[, win_end   := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
  info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]
  raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)
  raw <- raw[LOG_ID %in% ids]
  list(bp = prep_bp_rows(raw), win = info[, .(LOG_ID, win_start, win_end)])
}
# VitalDB：与 U12_lib.R::pop_VDB() 相同的读数（每分钟中位数）与麻醉时间窗
vdb_bp_inputs <- function() {
  sens <- fread(file.path("vitaldb_local", "cohort_r2_sens_ids.csv"))[pop == "主分析（参照）"]
  cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "anestart", "aneend"), na.strings = NA_STRINGS)[caseid %in% sens$caseid]
  win <- cs[, .(LOG_ID = as.character(caseid), win_start = T0_U12 + as.numeric(anestart), win_end = T0_U12 + as.numeric(aneend))][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
  rd <- as.data.table(read_parquet(file.path("vitaldb_local", "bp_readings_r2.parquet")))[caseid %in% sens$caseid]
  rdm <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
  list(bp = rdm[, .(LOG_ID = as.character(caseid), t = T0_U12 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))], win = win)
}

# ---------- 肌酐与 KDIGO ----------
# MOVER 肌酐行（MRN、时间、mg/dL）：清理规则同 04_outcomes_covariates.R 第 154–174 行（umol/L ÷ 88.4；保留 0.1–20 mg/dL）
#   src：化验行（列 MRN、Lab Name、Observation Value、Measurement Units、Collection Datetime），来自 04 的缓存或 U24 的重新提取
clean_cr <- function(src) {
  lab <- as.data.table(src)
  setnames(lab, c("MRN", "Lab Name", "Observation Value", "Measurement Units", "Collection Datetime"), c("MRN", "lab", "val_raw", "unit", "time_raw"))
  lab <- lab[tolower(lab) == "creatinine"]
  lab[, t := parse_dt(time_raw, "Collection Datetime")]
  lab[, val := suppressWarnings(as.numeric(gsub("[<>= ]", "", val_raw)))]
  lab[grepl("mol", unit, ignore.case = TRUE), val := val / 88.4]
  lab[!is.na(val) & !is.na(t) & val >= 0.1 & val <= 20, .(MRN, t = as.numeric(t), v = val)]
}
# KDIGO（U24 计划 H1）：基线 = 进手术室前 base_days 天内最近一次（最近一次即优先 7 天内）；术后 = 出手术室后 (0, 7 天]；
#   AKI（≥1 期）= 48 小时内最大值 − 基线 ≥ 0.3，或 7 天内最大值 ≥ 1.5 × 基线；≥2 期 = 7 天内最大值 ≥ 2.0 × 基线；可评估 = 有基线（≤ excl）且有术后肌酐
#   w：LOG_ID、key（MRN 或 caseid）、t_in、t_out（秒）；cr：key、t（秒）、v；base：给出时为每台手术的基线（VitalDB 的 preop_cr），不从 cr 中取
kdigo <- function(w, cr, base = NULL, base_days = 30, excl = 4) {
  x <- merge(w, cr, by = "key", allow.cartesian = TRUE)
  if (is.null(base)) {
    b <- x[t < t_in & t >= t_in - base_days * 86400][order(LOG_ID, -t)][, .(base = v[1], base_gap_d = (t_in[1] - t[1]) / 86400, base_7d = (t_in[1] - t[1]) <= 7 * 86400), by = LOG_ID]
  } else b <- base
  p <- x[t > t_out & t <= t_out + 7 * 86400][, .(n_post = .N, max7 = max(v), max48 = if (any(t <= t_out + 48 * 3600)) max(v[t <= t_out + 48 * 3600]) else NA_real_), by = LOG_ID]
  d <- merge(merge(w[, .(LOG_ID)], b, by = "LOG_ID", all.x = TRUE), p, by = "LOG_ID", all.x = TRUE)
  d[is.na(n_post), n_post := 0L]
  d[, has_base := !is.na(base)][, eval := has_base & base <= excl & n_post > 0]
  d[, aki := as.integer(eval & ((!is.na(max48) & max48 - base >= 0.3) | max7 >= 1.5 * base))]
  d[, aki2 := as.integer(eval & max7 >= 2.0 * base)]
  d[!eval == TRUE, c("aki", "aki2") := NA_integer_]
  d[]
}

# ---------- 同次住院再次手术 ----------
# 同一 MRN 的另一个 LOG_ID，其 IN_OR_DTTM 在本台 OUT_OR_DTTM 之后、本次 HOSP_DISCH_TIME 之前（与 N1 的「同次住院再次手术」规则相同）
REOP_EXCL <- paste0("\\b(", paste(c("TRACHEOSTOMY", "GASTROSTOMY", "CENTRAL LINE", "PORT", "CATHETER", "BRONCHOSCOPY", "ENDOSCOPY", "EGD", "COLONOSCOPY", "WOUND VAC", "DRESSING"), collapse = "|"), ")\\b")
reop_pairs <- function(ids) {
  info <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "MRN", "IN_OR_DTTM", "OUT_OR_DTTM", "HOSP_DISCH_TIME", "PRIMARY_PROCEDURE_NM"),
                       colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), disch = parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME"))]
  me <- info[LOG_ID %in% ids, .(LOG_ID, MRN, out_or, disch)]
  oth <- info[MRN %in% me$MRN, .(MRN, LOG_ID2 = LOG_ID, in_or2 = in_or, name2 = PRIMARY_PROCEDURE_NM)]
  x <- merge(me, oth, by = "MRN", allow.cartesian = TRUE)[LOG_ID2 != LOG_ID & !is.na(in_or2) & !is.na(out_or) & !is.na(disch) & in_or2 > out_or & in_or2 < disch]
  x[, minor := grepl(REOP_EXCL, toupper(name2), perl = TRUE)]
  x[, .(LOG_ID, LOG_ID2, name2, minor)]
}
