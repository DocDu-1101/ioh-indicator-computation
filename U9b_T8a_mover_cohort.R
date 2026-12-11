# ============================================================
# T8a（v2.1）MOVER 全库队列：按 R0 规则计算每台 EPIC 手术的血压来源与质量，筛出有创来源且合格的手术（只用暴露数据）
# R0 规则（03_intraop_bp_exposure.R / R_exposure_engine.R / 04_outcomes_covariates.R）：
#   时间窗 = 入/出手术室（两者都有时），否则麻醉开始/结束；结束 ≤ 开始则无效；时长 = 窗口长度（分钟）
#   bp_metrics(carry = 15)：伪差 20–200、有创读数 ≥10 则整台用有创、同一时间点直接 MAP 优先再取中位数
#   合格 = 读数 ≥10 且 监测分钟 / 时长 ≥ 0.5；年龄（BIRTH_DATE 字段，实为年龄）≥18；同一 MRN 按入室时间保留第一台
# 输入：derived_local/U9b_flow/（U9b_T8a_mover_extract.R）；patient_information 只读允许的字段（断言不含结局字段）
# 逐桶（LOG_ID 末两位，100 桶）计算，结果存 derived_local/U9b_mover_bucket/（可断点续跑）；
# 队列与有创读数：derived_local/U9b_mover_cohort.csv、derived_local/U9b_mover_art/<桶>.parquet
# 输出摘要（只含计数）：output_safe/U9_tables/U9b_T8a_mover_flow.csv
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("R_exposure_engine.R"); source("U_moduleA_engine.R"); source("U9_tools.R"); source("U9b_lib.R")
FLOW <- file.path(LOCAL_DIR, "U9b_flow"); BK <- file.path(LOCAL_DIR, "U9b_mover_bucket"); ART <- file.path(LOCAL_DIR, "U9b_mover_art")
dir.create(BK, showWarnings = FALSE); dir.create(ART, showWarnings = FALSE)
stopifnot(length(list.files(FLOW, "^_done_")) == 19)        # 19 个 flowsheet 文件都已扫描完成

COLS <- c("LOG_ID", "MRN", "BIRTH_DATE", "ASA_RATING_C", "PRIMARY_PROCEDURE_NM", "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "AN_STOP_DATETIME")
assert_no_outcome(COLS, OUTCOME_FIELDS_MOVER)
info <- unique(fread(find_file("patient_information"), select = COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
assert_no_outcome(names(info), OUTCOME_FIELDS_MOVER)
info[, `:=`(in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM), an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
info[, win_end   := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]
info[, case_min := as.numeric(difftime(win_end, win_start, units = "mins"))]
info[, age := suppressWarnings(as.numeric(BIRTH_DATE))]
info[, bucket := substr(LOG_ID, pmax(nchar(LOG_ID) - 1L, 1L), nchar(LOG_ID))]

buckets <- sort(unique(sub("^bucket=", "", basename(list.dirs(FLOW, recursive = TRUE)[grepl("bucket=", list.dirs(FLOW, recursive = TRUE))]))))
message("桶数：", length(buckets))
for (b in buckets) {
  outb <- file.path(BK, paste0(b, ".rds")); if (file.exists(outb)) next
  fs <- Sys.glob(file.path(FLOW, "*", paste0("bucket=", b), "*.parquet"))
  raw <- rbindlist(lapply(fs, function(p) as.data.table(read_parquet(p))), fill = TRUE)
  raw[, bucket := NULL]
  bp <- prep_bp_rows(raw); rm(raw)
  win <- info[bucket == b & !is.na(win_start), .(LOG_ID, win_start, win_end)]
  e <- bp_metrics(bp, win, carry = 15)
  # 模块 A 用的有创读数（同 U5：手术室窗内、有创来源的全部行，秒数相对窗口起点），只存有创来源的手术
  art <- merge(bp[source == "有创动脉"], win, by = "LOG_ID")[t >= win_start & t <= win_end]
  art <- art[LOG_ID %in% e[bp_source == "有创动脉"]$LOG_ID, .(LOG_ID, t = as.numeric(difftime(t, win_start, units = "secs")), map, is_map)]
  write_parquet(art, file.path(ART, paste0(b, ".parquet")))
  saveRDS(e, outb); rm(bp, art, e); invisible(gc())
  message(format(Sys.time(), "%H:%M:%S"), " 桶 ", b, " 完成")
}
E <- rbindlist(lapply(file.path(BK, paste0(buckets, ".rds")), readRDS))
stopifnot(!anyDuplicated(E$LOG_ID))
d <- merge(info[, .(LOG_ID, MRN, age, in_or, case_min, win_ok = !is.na(win_start), ASA_RATING_C, PRIMARY_PROCEDURE_NM)], E, by = "LOG_ID", all.x = TRUE)
d[, adequate := (!is.na(n_readings) & n_readings >= 10 & monitored_min / case_min >= 0.5) %in% TRUE]
FL <- list(); st <- function(lab, x) { FL[[length(FL) + 1]] <<- data.table(步骤 = lab, 手术 = nrow(x), 患者 = uniqueN(x$MRN)); x }
s0 <- st("EPIC 部分全部手术（LOG_ID 去重）", d)
s1 <- st("年龄 ≥18 岁", s0[(age >= 18) %in% TRUE])
s2 <- st("有有效时间窗（入/出手术室，或麻醉起止）", s1[win_ok == TRUE])
s3 <- st("时间窗内有血压读数", s2[!is.na(n_readings)])
s4 <- st("血压数据合格（≥10 个读数且覆盖 ≥50%）", s3[adequate == TRUE])
s5 <- st("其中按 R0 规则以有创血压为来源", s4[bp_source == "有创动脉"])
setorder(s5, MRN, in_or)
s6 <- st("同一患者保留第一台（全库有创队列）", s5[, .SD[1], by = MRN])
FL <- rbindlist(FL)
fwrite(FL, file.path(U9_DIR, "U9b_T8a_mover_flow.csv"))
# 队列：协变量（λc 用，与 04 的编码相同）与专科；不含 MRN
co <- s6[, .(LOG_ID, age, asa = suppressWarnings(as.integer(as.numeric(ASA_RATING_C))), spec = spec_mover(PRIMARY_PROCEDURE_NM),
             mis = as.integer(grepl("LAPAROSCOP|ROBOT", toupper(PRIMARY_PROCEDURE_NM)) & !grepl("LAPAROTOMY", toupper(PRIMARY_PROCEDURE_NM))), case_min)]
co[asa == 6, asa := NA]
# (d) 的子集：术后住院 ≥1 天（只用住院天数做筛选；出院时间只在 los_flag_mover() 内读取，不进入本队列表）
co <- merge(co, los_flag_mover(), by = "LOG_ID", all.x = TRUE)
fwrite(co, file.path(LOCAL_DIR, "U9b_mover_cohort.csv"))
message("完成：全库有创队列 ", nrow(co), " 台；流程见 ", file.path(U9_DIR, "U9b_T8a_mover_flow.csv"))
