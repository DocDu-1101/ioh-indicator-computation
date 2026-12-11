# ============================================================
# 模块 A 暴露构建（补充方案 §3.1–3.4）：A-MOVER 与 A-VitalDB 的参照版本与降级版本 D1–D4（不涉及结局）
# 版本（时间单位：秒；伪差范围 20–200）：
#   VitalDB R-hi：原始 ART_MBP（约每 2 秒），每个值延续 ≤10 秒（只用于 VitalDB）
#   R1：MOVER 为 flowsheet 有创 MAP（约每分钟），VitalDB 为 ART_MBP 每分钟中位数（分钟格与本例模块 A 窗口起点对齐）；延续 ≤2 分钟
#   D1：在 R1 上每 3 分钟取样一次（起点 0/1/2 分钟），延续 ≤3 分钟
#   D2：每 5 分钟取样一次（起点 0–4 分钟），延续 ≤5 分钟
#   D3：R1 读数的 5 分钟窗口中位数（起点 0–4 分钟；窗口内 R1 观测 ≥80% 才有效）
#   D4：D3（起点 0–4，方案 v1.1）的值换成最近的分位数分箱值（P2.5、P5、P10…P95、P97.5；中点归低）
# 模块 A 窗口：时间窗内首个到末个有效有创读数（MOVER：入/出手术室窗；VitalDB：麻醉开始至结束）
# 输出（只含汇总）：output_safe/U5_moduleA_versions.txt；逐例指标存本地：
#   derived_local/U5_moduleA_mover.rds、vitaldb_local/U5_moduleA_vitaldb.rds（版本指标、共同时间指标、窗口）
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("R_exposure_engine.R")
source("U_moduleA_engine.R")
options(width = 220)
M <- 60
PROBS <- c(.025, .05, seq(.10, .90, by = .05), .95, .975)

# 由 R1 生成全部版本，返回各版本的区间
make_versions <- function(r1_rd, win, extra = NULL) {
  R1 <- readings_to_iv(r1_rd, win, carry = 2 * M)
  V <- list(R1 = list(`0` = R1))
  V$D1 <- setNames(lapply(0:2, function(p) readings_to_iv(sample_snapshots(R1, win, 3 * M, p * M), win, carry = 3 * M)), 0:2)
  V$D2 <- setNames(lapply(0:4, function(p) readings_to_iv(sample_snapshots(R1, win, 5 * M, p * M), win, carry = 5 * M)), 0:4)
  V$D3 <- setNames(lapply(0:4, function(p) window_medians(R1, r1_rd, win, len = 5 * M, phase = p * M)), 0:4)
  c(extra, V)
}
metrics_all <- function(V, win) rbindlist(lapply(names(V), function(v) rbindlist(lapply(names(V[[v]]), function(p)
  iv_metrics(V[[v]][[p]], win)[, `:=`(version = v, phase = as.integer(p))]))))
common_all <- function(V, ref, win) rbindlist(lapply(setdiff(names(V), ref), function(v) rbindlist(lapply(names(V[[v]]), function(p)
  common_metrics(V[[ref]][["0"]], V[[v]][[p]], win)[, `:=`(version = v, phase = as.integer(p))]))))

rep_ <- open_report(file.path(OUT_DIR, "U5_moduleA_versions.txt"))
w <- rep_$w
w("模块 A 暴露构建：参照与降级版本（不涉及结局）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("引擎：U_moduleA_engine.R（单元测试 tests/test_U_moduleA_engine.R 全部通过，见 output_safe/U_moduleA_unit_tests.txt）")

# ================= A-MOVER =================
ana <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"), select = c("LOG_ID", "bp_source"))
idsM <- ana[bp_source == "有创动脉"]$LOG_ID
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% idsM]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM), an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
info[, win_end   := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE),
                        function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% idsM]
bp <- prep_bp_rows(raw); rm(raw)
art <- bp[source == "有创动脉"]
art <- merge(art, info[, .(LOG_ID, win_start, win_end)], by = "LOG_ID")[t >= win_start & t <= win_end]
art[, t := as.numeric(difftime(t, win_start, units = "secs"))]          # 相对手术室窗起点的秒数
artM <- dedupe_readings(art[, .(LOG_ID, t, map, is_map)])
winM <- artM[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]
artM <- artM[LOG_ID %in% winM$LOG_ID]
VM <- make_versions(artM, winM)
# D4 分箱值：U1 的分析队列术中 MAP 百分位（全部读数；P2.5–P97.5）
gridM <- fread(file.path(OUT_DIR, "tables", "U1_map_percentiles.csv"))$全部读数
VM$D4 <- lapply(VM$D3, function(x) copy(x)[, map := bin_nearest(map, gridM)][])   # v1.1：D4 做全部起点 0–4
metM <- metrics_all(VM, winM); comM <- common_all(VM, "R1", winM)
winM[, win_min := (we - ws) / 60]
saveRDS(list(metrics = metM, common = comM, win = winM, grid = gridM), file.path(LOCAL_DIR, "U5_moduleA_mover.rds"), compress = FALSE)

# ================= A-VitalDB =================
LOC <- "vitaldb_local"
ids <- fread(file.path(LOC, "cohort_r2_ids.csv"))[cohort == "main"]
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
rd <- as.data.table(read_parquet(file.path(LOC, "bp_readings_r2.parquet")))[caseid %in% ids$caseid]
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
an <- cs[, .(caseid, a0 = as.numeric(anestart), a1 = as.numeric(aneend))]
# 主分析中按 R0 规则选定为有创来源的病例（每分钟版本，与 U3b 相同）
rd_min_all <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
e_src <- bp_metrics(rd_min_all[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE,
                                   source = fifelse(src == "art", "有创动脉", "无创袖带"))],
                    an[, .(LOG_ID = as.character(caseid), win_start = T0 + a0, win_end = T0 + a1)], carry = 15)
idsV <- as.integer(e_src[bp_source == "有创动脉"]$LOG_ID)
# D4 分箱值：主分析人群术中 MAP 百分位（每分钟版本、选定来源、麻醉窗内；与 U1 对 MOVER 的做法对应）
pv <- merge(rd_min_all, an, by = "caseid")[sec >= a0 & sec <= a1]
pv <- merge(pv, e_src[, .(caseid = as.integer(LOG_ID), src = fifelse(bp_source == "有创动脉", "art", "nibp"))], by = c("caseid", "src"))
gridV <- quantile(pv$val, PROBS, names = FALSE)
# 原始有创读数（麻醉窗内、20–200）
artV <- merge(rd[src == "art" & caseid %in% idsV & val >= 20 & val <= 200], an, by = "caseid")[sec >= a0 & sec <= a1]
artV <- artV[, .(LOG_ID = as.character(caseid), t = sec, map = as.numeric(val))]
winV <- artV[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]
artV <- artV[LOG_ID %in% winV$LOG_ID]
artV <- merge(artV, winV, by = "LOG_ID")
r1V <- artV[, .(map = median(map)), by = .(LOG_ID, t = ws + floor((t - ws) / M) * M)]   # 每分钟中位数，与窗口起点对齐
artV <- artV[, .(LOG_ID, t, map)]
RHI <- readings_to_iv(artV, winV, carry = 10)
VV <- make_versions(r1V, winV, extra = list(Rhi = list(`0` = RHI)))
VV$D4 <- lapply(VV$D3, function(x) copy(x)[, map := bin_nearest(map, gridV)][])   # v1.1：D4 做全部起点 0–4
metV <- metrics_all(VV, winV); comV <- common_all(VV, "Rhi", winV)
winV[, win_min := (we - ws) / 60]
saveRDS(list(metrics = metV, common = comV, win = winV, grid = gridV), file.path(LOC, "U5_moduleA_vitaldb.rds"), compress = FALSE)

# ================= 汇总 =================
q3 <- function(x, d = 1) { s <- quantile(x, c(.25, .5, .75), na.rm = TRUE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), s[2], s[1], s[3]) }
pc <- function(b) { k <- sum(b, na.rm = TRUE); n <- sum(!is.na(b)); if (k < MIN_CELL || n - k < MIN_CELL) "--" else sprintf("%.1f%%", 100 * k / n) }
summ <- function(met, lab) met[, .(队列 = lab, 例数 = fmt_n(.N), 观测分钟 = q3(obs_min, 0), MAP65分钟 = q3(min_below), 任一低于65 = pc(min_below > 0),
                                   至少15分钟 = pc(min_below >= 15), AUC65 = q3(auc, 0), TWA65 = q3(twa, 2), 最长连续段 = q3(longest)), by = .(version, phase)]
w("\n## A-MOVER（R0 有创来源手术）")
w("有创来源手术 ", fmt_n(length(idsM)), "；有 ≥2 个有效有创读数、可定义模块 A 窗口 ", fmt_n(nrow(winM)))
w("模块 A 窗口长度（分钟）中位（IQR）：", q3(winM$win_min, 0), "；R1 观测比例中位：",
  sprintf("%.1f%%", 100 * median(merge(metM[version == "R1"], winM, by = "LOG_ID")[, obs_min / win_min])))
w("D4 分箱值（U1，MOVER 分析队列全部读数）：", paste(round(gridM, 2), collapse = ", "))
w(table_text(summ(metM, "MOVER")))
w("\n## A-VitalDB（主分析人群中按 R0 规则选定为有创来源的病例）")
w("主分析人群 ", fmt_n(nrow(ids)), "；选定为有创来源 ", fmt_n(length(idsV)), "；可定义模块 A 窗口 ", fmt_n(nrow(winV)))
w("模块 A 窗口长度（分钟）中位（IQR）：", q3(winV$win_min, 0), "；R-hi 观测比例中位：",
  sprintf("%.1f%%", 100 * median(merge(metV[version == "Rhi"], winV, by = "LOG_ID")[, obs_min / win_min])))
w("D4 分箱值（VitalDB 主分析人群，每分钟版本、选定来源、麻醉窗内）：", paste(round(gridV, 2), collapse = ", "))
w(table_text(summ(metV, "VitalDB")))
w("\n说明：版本 R1/D1/D2/D3/D4（MOVER）与 Rhi/R1/D1–D4（VitalDB）；phase = 取样或窗口起点（分钟）。指标在各版本自身的观测时间上计算；",
  "与参照的比较（测量误差）只在两者共同观测的时间上计算，见 U5_moduleA_measurement.md。")
rep_$close()
