# ============================================================
# v2.1 第一批：重建模块 A 各版本的观测区间（只用暴露数据，不涉及结局）
# U5_moduleA_versions.R 只保存了逐例指标，没有保存各版本的区间；T2（按发作长度的丢失分钟）与有效观察时间检查需要区间。
# 构建代码逐行照抄 U5_moduleA_versions.R（不 source 它，以免改写 U5 的输出），重建后与 U5 已保存的逐例指标、
# 共同时间指标、窗口与分箱值逐项比较（差 ≤1e-9），一致才保存区间。
# 输出：derived_local/U9_moduleA_iv_mover.rds、vitaldb_local/U9_moduleA_iv_vitaldb.rds（区间，本地）；
#       output_safe/U9_moduleA_rebuild.txt（只含核对结果）
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("R_exposure_engine.R")
source("U_moduleA_engine.R")
source("U9_tools.R")
M <- 60
PROBS <- c(.025, .05, seq(.10, .90, by = .05), .95, .975)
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
rep_ <- open_report(file.path(U9_DIR, "U9_moduleA_rebuild.txt")); w <- rep_$w
w("模块 A 区间重建与核对（v2.1 第一批；只用暴露数据）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

# ================= A-MOVER（照抄 U5_moduleA_versions.R 第 43–62 行） =================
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
art[, t := as.numeric(difftime(t, win_start, units = "secs"))]
artM <- dedupe_readings(art[, .(LOG_ID, t, map, is_map)])
winM <- artM[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]
artM <- artM[LOG_ID %in% winM$LOG_ID]
VM <- make_versions(artM, winM)
gridM <- fread(file.path(OUT_DIR, "tables", "U1_map_percentiles.csv"))$全部读数
VM$D4 <- lapply(VM$D3, function(x) copy(x)[, map := bin_nearest(map, gridM)][])
metM <- metrics_all(VM, winM); comM <- common_all(VM, "R1", winM)
winM[, win_min := (we - ws) / 60]
oldM <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))
okM <- c(指标 = same_table(metM, oldM$metrics, c("LOG_ID", "version", "phase")), 共同时间指标 = same_table(comM, oldM$common, c("LOG_ID", "version", "phase")),
         窗口 = same_table(winM, oldM$win, "LOG_ID"), 分箱值 = same_num(gridM, oldM$grid, 0))
w("A-MOVER：重建 ", length(VM), " 个版本、", sum(lengths(VM)), " 个版本×起点；与 U5 已保存结果比较：", paste(names(okM), ifelse(okM, "一致", "不一致"), sep = " ", collapse = "；"))

# ================= A-VitalDB（照抄 U5_moduleA_versions.R 第 67–94 行） =================
LOC <- "vitaldb_local"
ids <- fread(file.path(LOC, "cohort_r2_ids.csv"))[cohort == "main"]
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
rd <- as.data.table(read_parquet(file.path(LOC, "bp_readings_r2.parquet")))[caseid %in% ids$caseid]
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
an <- cs[, .(caseid, a0 = as.numeric(anestart), a1 = as.numeric(aneend))]
rd_min_all <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
e_src <- bp_metrics(rd_min_all[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE,
                                   source = fifelse(src == "art", "有创动脉", "无创袖带"))],
                    an[, .(LOG_ID = as.character(caseid), win_start = T0 + a0, win_end = T0 + a1)], carry = 15)
idsV <- as.integer(e_src[bp_source == "有创动脉"]$LOG_ID)
pv <- merge(rd_min_all, an, by = "caseid")[sec >= a0 & sec <= a1]
pv <- merge(pv, e_src[, .(caseid = as.integer(LOG_ID), src = fifelse(bp_source == "有创动脉", "art", "nibp"))], by = c("caseid", "src"))
gridV <- quantile(pv$val, PROBS, names = FALSE)
artV <- merge(rd[src == "art" & caseid %in% idsV & val >= 20 & val <= 200], an, by = "caseid")[sec >= a0 & sec <= a1]
artV <- artV[, .(LOG_ID = as.character(caseid), t = sec, map = as.numeric(val))]
winV <- artV[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]
artV <- artV[LOG_ID %in% winV$LOG_ID]
artV <- merge(artV, winV, by = "LOG_ID")
r1V <- artV[, .(map = median(map)), by = .(LOG_ID, t = ws + floor((t - ws) / M) * M)]
artV <- artV[, .(LOG_ID, t, map)]
RHI <- readings_to_iv(artV, winV, carry = 10)
VV <- make_versions(r1V, winV, extra = list(Rhi = list(`0` = RHI)))
VV$D4 <- lapply(VV$D3, function(x) copy(x)[, map := bin_nearest(map, gridV)][])
metV <- metrics_all(VV, winV); comV <- common_all(VV, "Rhi", winV)
winV[, win_min := (we - ws) / 60]
oldV <- readRDS(file.path(LOC, "U5_moduleA_vitaldb.rds"))
okV <- c(指标 = same_table(metV, oldV$metrics, c("LOG_ID", "version", "phase")), 共同时间指标 = same_table(comV, oldV$common, c("LOG_ID", "version", "phase")),
         窗口 = same_table(winV, oldV$win, "LOG_ID"), 分箱值 = same_num(gridV, oldV$grid, 0))
w("A-VitalDB：重建 ", length(VV), " 个版本、", sum(lengths(VV)), " 个版本×起点；与 U5 已保存结果比较：", paste(names(okV), ifelse(okV, "一致", "不一致"), sep = " ", collapse = "；"))

if (!all(okM) || !all(okV)) { w("结论：重建结果与 U5 不一致，不保存区间，停止。"); rep_$close(); stop("重建与 U5 不一致") }
saveRDS(list(V = VM, win = winM, metrics = metM, common = comM, ref = "R1"), file.path(LOCAL_DIR, "U9_moduleA_iv_mover.rds"), compress = FALSE)
saveRDS(list(V = VV, win = winV, metrics = metV, common = comV, ref = "Rhi"), file.path(LOC, "U9_moduleA_iv_vitaldb.rds"), compress = FALSE)
w("结论：两个队列的重建结果与 U5 已保存的逐例指标、共同时间指标、窗口和分箱值全部一致（差 ≤1e-9）；区间已存本地。")
rep_$close()
