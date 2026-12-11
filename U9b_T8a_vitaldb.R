# ============================================================
# T8a（v2.1）VitalDB 全库：有 ART_MBP 通道的病例 → 按 R0/U3b 规则的有创来源且合格者 → 模块 A 版本（R-hi、R1、D1–D4）
# 读数解析与 U3b 相同（每个通道文件为 gzip csv；列 sec, val；NIBP 去掉相邻重复值，即每次测量一行）
# 来源选择与质量：每分钟中位数版本（同 U3b、U5）+ bp_metrics(carry = 15)，时间窗为麻醉开始至结束；合格 = 读数 ≥10 且覆盖 ≥50%
# 年龄（「>99」按 99，同 U_vitaldb_prep）≥18；同一 subjectid 只保留 caseid 最小者（VitalDB 没有绝对日期）
# 模块 A：照抄 U5_moduleA_versions.R 第 84–94 行（R-hi = 原始约 2 秒读数延续 ≤10 秒；R1 = 每分钟中位数），D4 分箱值沿用 U5（主分析人群）
# 结局保护：clinical_data 只读允许的字段（断言）；术后住院 ≥1 天只由 los_flag_vital() 取得标记
# 输出：vitaldb_local/U9b_bp_readings_full.parquet、U9b_vitaldb_cohort.csv、U9b_moduleA_vitaldb_full.rds（本地，不进 git）；
#       output_safe/U9_tables/U9b_T8a_vitaldb_flow.csv、U9b_T8a_vitaldb_moduleA.txt（只含计数与核对结果）
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("R_exposure_engine.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R")
LOC <- "vitaldb_local"; TRK_DIR <- file.path(LOC, "trk"); TR <- c(art = "Solar8000/ART_MBP", nibp = "Solar8000/NIBP_MBP")
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
COLS <- c("caseid", "subjectid", "age", "sex", "asa", "approach", "anestart", "aneend", "optype", "department", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb")
assert_no_outcome(COLS, OUTCOME_FIELDS_VITAL)
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = COLS, na.strings = NA_STRINGS)
assert_no_outcome(names(cs), OUTCOME_FIELDS_VITAL)
trk <- suppressWarnings(fread(text = readLines(gzfile(file.path(VITALDB_DIR, "trks_raw")), warn = FALSE)))[tname %in% TR]
art_cases <- sort(unique(trk[tname == TR["art"]]$caseid))
dl <- trk[caseid %in% art_cases]
dl[, have := file.exists(file.path(TRK_DIR, paste0(tid, ".raw"))) & file.size(file.path(TRK_DIR, paste0(tid, ".raw"))) > 0]

# ---------- 读数（可断点：已生成则直接读取） ----------
RD <- file.path(LOC, "U9b_bp_readings_full.parquet")
parse_trk <- function(tid, tname, caseid) {
  d <- tryCatch(suppressWarnings(fread(text = readLines(gzfile(file.path(TRK_DIR, paste0(tid, ".raw"))), warn = FALSE))), error = function(e) NULL)
  if (is.null(d) || !nrow(d) || ncol(d) < 2) return(NULL)
  setnames(d, 1:2, c("sec", "val")); d <- d[!is.na(sec) & !is.na(val), .(sec, val)]
  if (tname == TR["nibp"]) d <- d[c(TRUE, diff(val) != 0)]
  d[, `:=`(caseid = caseid, src = names(TR)[match(tname, TR)])]
}
if (!file.exists(RD)) {
  todo <- dl[have == TRUE]
  rd <- rbindlist(lapply(seq_len(nrow(todo)), function(i) parse_trk(todo$tid[i], todo$tname[i], todo$caseid[i])))
  write_parquet(rd, RD)
} else rd <- as.data.table(read_parquet(RD))
art_ok <- intersect(art_cases, unique(rd[src == "art"]$caseid))     # ART 通道已下载且可解析

# ---------- 来源选择与质量（每分钟中位数，同 U3b） ----------
cv <- vitaldb_covariates(cs)
cv[, win_ok := !is.na(anestart) & !is.na(aneend) & as.numeric(aneend) > as.numeric(anestart)]
win <- cv[win_ok == TRUE & caseid %in% art_ok, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))]
rd_min <- rd[caseid %in% art_ok & val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
e <- bp_metrics(rd_min[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))], win, carry = 15)
e <- merge(e, win[, .(LOG_ID, win_min = as.numeric(difftime(win_end, win_start, units = "mins")))], by = "LOG_ID")
e[, adequate := n_readings >= 10 & monitored_min / win_min >= 0.5]
d <- merge(cv[, .(caseid, subjectid, age_num, win_ok)], e[, .(caseid = as.integer(LOG_ID), n_readings, bp_source, adequate)], by = "caseid", all.x = TRUE)
FL <- list(); st <- function(lab, x) { FL[[length(FL) + 1]] <<- data.table(步骤 = lab, 病例 = nrow(x), 患者 = uniqueN(x$subjectid)); x }
s0 <- st("VitalDB 全部病例", d)
s1 <- st("有 Solar8000/ART_MBP 通道", s0[caseid %in% art_cases])
s2 <- st("ART_MBP 通道已下载且可解析", s1[caseid %in% art_ok])
s3 <- st("年龄 ≥18 岁", s2[(age_num >= 18) %in% TRUE])
s4 <- st("有有效麻醉时间窗", s3[win_ok == TRUE])
s5 <- st("时间窗内有血压读数", s4[!is.na(n_readings)])
s6 <- st("血压数据合格（≥10 个读数且覆盖 ≥50%）", s5[adequate %in% TRUE])
s7 <- st("其中按 R0 规则以有创血压为来源", s6[bp_source == "有创动脉"])
setorder(s7, subjectid, caseid)
s8 <- st("同一患者保留第一台（caseid 最小；全库有创队列）", s7[, .SD[1], by = subjectid])
fwrite(rbindlist(FL), file.path(U9_DIR, "U9b_T8a_vitaldb_flow.csv"))
co <- merge(s8[, .(caseid)], cv[, .(caseid, age = age_num, asa3, spec = optype, mis, log_dur)], by = "caseid")
co <- merge(co, los_flag_vital(), by = "caseid", all.x = TRUE)
co[, LOG_ID := as.character(caseid)]
fwrite(co, file.path(LOC, "U9b_vitaldb_cohort.csv"))
message("全库有创队列 ", nrow(co), " 例")

# ---------- 模块 A（照抄 U5，分批 300 例） ----------
gridV <- readRDS(file.path(LOC, "U5_moduleA_vitaldb.rds"))$grid
an <- cs[caseid %in% co$caseid, .(caseid, a0 = as.numeric(anestart), a1 = as.numeric(aneend))]
ids <- co$caseid; batches <- split(ids, ceiling(seq_along(ids) / 300))
MAV <- file.path(LOC, "U9b_vitaldb_moduleA"); dir.create(MAV, showWarnings = FALSE)
for (k in seq_along(batches)) {
  outb <- file.path(MAV, sprintf("batch_%03d.rds", k)); if (file.exists(outb)) next
  bi <- batches[[k]]
  artV <- merge(rd[src == "art" & caseid %in% bi & val >= 20 & val <= 200], an, by = "caseid")[sec >= a0 & sec <= a1]
  artV <- artV[, .(LOG_ID = as.character(caseid), t = sec, map = as.numeric(val))]
  winV <- artV[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]
  artV <- artV[LOG_ID %in% winV$LOG_ID]
  artV <- merge(artV, winV, by = "LOG_ID")
  r1V <- artV[, .(map = median(map)), by = .(LOG_ID, t = ws + floor((t - ws) / M) * M)]
  artV <- artV[, .(LOG_ID, t, map)]
  RHI <- readings_to_iv(artV, winV, carry = 10)
  VV <- make_versions(r1V, winV, extra = list(Rhi = list(`0` = RHI)))
  VV$D4 <- lapply(VV$D3, function(x) copy(x)[, map := bin_nearest(map, gridV)][])
  met <- metrics_all(VV, winV); com <- common_all(VV, "Rhi", winV); lo <- lost_all(VV, "Rhi")
  winV[, win_min := (we - ws) / 60]
  saveRDS(list(metrics = met, common = com, win = winV, L = lo$L, G = lo$G), outb)
  rm(artV, r1V, RHI, VV, met, com, lo); invisible(gc())
  message(format(Sys.time(), "%H:%M:%S"), " 批 ", k, " / ", length(batches), " 完成")
}
parts <- lapply(sort(list.files(MAV, "\\.rds$", full.names = TRUE)), readRDS)
R <- list(metrics = rbindlist(lapply(parts, `[[`, "metrics")), common = rbindlist(lapply(parts, `[[`, "common")), win = rbindlist(lapply(parts, `[[`, "win")),
          L = rbindlist(lapply(parts, `[[`, "L")), G = rbindlist(lapply(parts, `[[`, "G")), ref = "Rhi", grid = gridV)
saveRDS(R, file.path(LOC, "U9b_moduleA_vitaldb_full.rds"), compress = FALSE)
old <- readRDS(file.path(LOC, "U5_moduleA_vitaldb.rds"))
ov <- intersect(old$win$LOG_ID, R$win$LOG_ID)
ok_met <- same_table(R$metrics[LOG_ID %in% ov], old$metrics[LOG_ID %in% ov], c("LOG_ID", "version", "phase"))
ok_com <- same_table(R$common[LOG_ID %in% ov], old$common[LOG_ID %in% ov], c("LOG_ID", "version", "phase"))
ok_win <- same_table(R$win[LOG_ID %in% ov], old$win[LOG_ID %in% ov], "LOG_ID")
fail <- if (file.exists(file.path(LOC, "U9b_dl_failed.csv"))) fread(file.path(LOC, "U9b_dl_failed.csv")) else data.table()
writeLines(c(sprintf("VitalDB 全库模块 A 构建    %s", format(Sys.time(), "%Y-%m-%d %H:%M")),
             sprintf("有 ART_MBP 通道 %d 例；ART 通道已下载且可解析 %d 例；下载失败的通道 %d 个（ART %d、NIBP %d）", length(art_cases), length(art_ok),
                     nrow(fail), if (nrow(fail)) sum(fail$tname == TR["art"]) else 0L, if (nrow(fail)) sum(fail$tname == TR["nibp"]) else 0L),
             sprintf("队列 %d 例；可定义模块 A 窗口 %d 例", nrow(co), nrow(R$win)),
             sprintf("与第一批 745 例重叠 %d 例：版本指标 %s；共同时间指标 %s；窗口 %s（与 U5 逐项比较，差 ≤1e-9）", length(ov),
                     if (ok_met) "一致" else "不一致", if (ok_com) "一致" else "不一致", if (ok_win) "一致" else "不一致")),
           file.path(U9_DIR, "U9b_T8a_vitaldb_moduleA.txt"))
if (!(ok_met && ok_com && ok_win)) stop("与第一批重叠部分不一致")
message("完成")
