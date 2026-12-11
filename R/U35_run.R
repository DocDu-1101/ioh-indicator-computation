# ============================================================
# U35：全库层面的 BP-03 达标率随实现方式的变化（事后分析，只用暴露数据；计划 protocol/U35_plan.md，tag u35-plan-r1）
#   运行：U35_OUT=derived_local/U35/run1 Rscript R/U35_run.R <MOVER|VDB> [本进程最多处理的块数]（两次独立运行 run1、run2；完成标记断点续跑）
#   人群：U9b T8a 的合格定义重建（MOVER 52,461 台；VitalDB 3,653 例，限有动脉通道者），各步人数与 U9b 流程相同（断言）
#   六种实现方式：冻结的 m_run（R/U28_lib_m.R）不同参数；第 4 种用 U33 的 G2（g2_bad、with_g2 与常数从 R/U33_run.R 按名称取出原样执行）
#   实现检查（不符即停止）：引擎组合逐台重现冻结引擎 bp_metrics(carry = 15)；三个研究队列落在人群内的病例逐台与 v3-real-r1 的 M_<队列>_cases.csv 相同
#   输出（U35_OUT）：<库>_flow.csv、<库>_pop.csv、<库>/c_<块>.csv（逐台结果，只在本地）与 <库>/check_<块>.csv。不读结局字段，不设口令，不打印逐行数据
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_data.R")
suppressPackageStartupMessages(library(arrow))
db <- commandArgs(TRUE)[1]; stopifnot(db %in% c("MOVER", "VDB")); MAXC <- if (length(commandArgs(TRUE)) > 1) as.integer(commandArgs(TRUE)[2]) else 1000L
OUT <- gsub("\\\\", "/", Sys.getenv("U35_OUT")); stopifnot(grepl("^derived_local/U35/run[12]$", OUT)); dir.create(file.path(OUT, db), recursive = TRUE, showWarnings = FALSE)
of <- function(...) file.path(OUT, ...)
REG <- file.path(LOCAL_DIR, "U29_real", "run1")                                    # v3-real-r1 的模块 M 结果
TOL <- 1e-6

# ---------- U33 的 G2 规则：从 R/U33_run.R 中按名称取出顶层赋值，原样执行（不另抄写） ----------
local({ ex <- parse("R/U33_run.R", encoding = "UTF-8"); want <- c("BASE_THR", "G2_LO", "G2_DIFF", "with_g2", "m_readings_mover_g2", "m_readings_vitaldb_g2", "g2_bad")
  lhs <- vapply(ex, function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) as.character(e[[2]]) else "", "")
  for (nm in want) { i <- which(lhs == nm); stopifnot(length(i) == 1); eval(ex[[i]], envir = globalenv()) } })
stopifnot(BASE_THR == 65, G2_LO == 10, G2_DIFF == 5)
# 计划第 2.3 节的名称规则与麻醉类型
RX_CARD <- "CARDIAC|CORONARY|CABG|CARDIOPULMONARY BYPASS|AORTIC VALVE|MITRAL|TRICUSPID|HEART TRANSPLANT|STERNOTOMY"   # U31F
RX_PROC <- "PROCUREMENT|BRAIN[ -]?DEAD|CADAVER|DECEASED DONOR|ORGAN HARVEST|HARVEST(ING)? OF ORGAN"                    # U31F
RX_TX1 <- "TRANSPLANT"; RX_TX2 <- "LIVER|HEPATIC|LUNG|HEART"; RX_LABOR <- "LABOR|LABOUR"
ANES_IN <- list(MOVER = c("General", "Monitored Anesthesia Care (MAC)", "Regional", "Epidural", "Spinal"), VDB = c("General", "Spinal", "Sedationalgesia"))
flags <- function(nm, asa, anes) data.table(x_asa = asa %in% c(5, 6), x_anes = !(anes %in% ANES_IN[[db]]), x_card = grepl(RX_CARD, nm, ignore.case = TRUE),
  x_tx = grepl(RX_TX1, nm, ignore.case = TRUE) & grepl(RX_TX2, nm, ignore.case = TRUE), x_proc = grepl(RX_PROC, nm, ignore.case = TRUE), x_labor = grepl(RX_LABOR, nm, ignore.case = TRUE))
pidx <- function(x) match(x, sort(unique(x)))                                       # 患者的内部序号（只用于计数，不写出原编号）

# ---------- 1. 合格人群（U9b T8a 的定义重建）与排除标记 ----------
FLW <- list(); st <- function(lab, x, pid) { FLW[[length(FLW) + 1]] <<- data.table(库 = db, 步骤 = lab, 病例 = nrow(x), 患者 = uniqueN(x[[pid]])); x }
if (db == "MOVER") {
  COLS <- c("LOG_ID", "MRN", "BIRTH_DATE", "ASA_RATING_C", "PRIMARY_ANES_TYPE_NM", "PRIMARY_PROCEDURE_NM", "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "AN_STOP_DATETIME")
  assert_no_outcome(COLS, OUTCOME_FIELDS_MOVER)
  info <- unique(fread(find_file("patient_information"), select = COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  assert_no_outcome(names(info), OUTCOME_FIELDS_MOVER)
  info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), an_s = parse_dt(AN_START_DATETIME, "AN_START_DATETIME"), an_e = parse_dt(AN_STOP_DATETIME, "AN_STOP_DATETIME"))]
  info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)][, win_end := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
  info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]
  info[, case_min := as.numeric(difftime(win_end, win_start, units = "mins"))][, age := suppressWarnings(as.numeric(BIRTH_DATE))]
  info[, chunk := substr(LOG_ID, pmax(nchar(LOG_ID) - 1L, 1L), nchar(LOG_ID))]
  BK <- file.path(LOCAL_DIR, "U9b_mover_bucket")
  E9 <- rbindlist(lapply(sort(list.files(BK, "\\.rds$", full.names = TRUE)), function(f) readRDS(f)[, .(LOG_ID, n_readings, monitored_min, bp_source, min_below)]))
  stopifnot(!anyDuplicated(E9$LOG_ID))
  d <- merge(info, E9, by = "LOG_ID", all.x = TRUE)
  d[, adequate := (!is.na(n_readings) & n_readings >= 10 & monitored_min / case_min >= 0.5) %in% TRUE]
  s0 <- st("EPIC 部分全部手术（LOG_ID 去重）", d, "MRN"); s1 <- st("年龄 ≥18 岁", s0[(age >= 18) %in% TRUE], "MRN")
  s2 <- st("有有效时间窗（入／出手术室，或麻醉起止）", s1[!is.na(win_start)], "MRN"); s3 <- st("时间窗内有血压读数", s2[!is.na(n_readings)], "MRN")
  el <- st("血压数据合格（≥10 个读数且覆盖 ≥50%）", s3[adequate == TRUE], "MRN")
  FLW <- rbindlist(FLW); stopifnot(identical(FLW$病例, c(64354L, 64320L, 59105L, 55775L, 52461L)), identical(FLW$患者, c(39683L, 39661L, 38679L, 36949L, 35577L)))   # 实现检查 1
  setorder(el, LOG_ID)
  pop <- cbind(el[, .(LOG_ID, pid = pidx(MRN), chunk, anes = fifelse(is.na(PRIMARY_ANES_TYPE_NM), "（缺失）", PRIMARY_ANES_TYPE_NM))],
               flags(el$PRIMARY_PROCEDURE_NM, suppressWarnings(as.numeric(el$ASA_RATING_C)), el$PRIMARY_ANES_TYPE_NM))
  COH <- c("R0", "C")
}
if (db == "VDB") {
  LOC <- "vitaldb_local"; TR <- c(art = "Solar8000/ART_MBP", nibp = "Solar8000/NIBP_MBP"); T0 <- as.POSIXct("2000-01-01", tz = "UTC")
  COLS <- c("caseid", "subjectid", "age", "sex", "asa", "approach", "anestart", "aneend", "optype", "department", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb",
            "casestart", "caseend", "ane_type", "opname")
  assert_no_outcome(COLS, OUTCOME_FIELDS_VITAL)
  cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = COLS, na.strings = NA_STRINGS); assert_no_outcome(names(cs), OUTCOME_FIELDS_VITAL)
  trk <- suppressWarnings(fread(text = readLines(gzfile(file.path(VITALDB_DIR, "trks_raw")), warn = FALSE)))[tname %in% TR]
  art_cases <- sort(unique(trk[tname == TR["art"]]$caseid))
  rdall <- as.data.table(read_parquet(file.path(LOC, "U9b_bp_readings_full.parquet")))   # U9b 的读数（ART 与 NIBP；解析同 U3b）
  art_ok <- intersect(art_cases, unique(rdall[src == "art"]$caseid))
  cv <- vitaldb_covariates(cs); cv[, win_ok := !is.na(anestart) & !is.na(aneend) & as.numeric(aneend) > as.numeric(anestart)]
  win9 <- cv[win_ok == TRUE & caseid %in% art_ok, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))]
  rd_min <- rdall[caseid %in% art_ok & val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
  e9 <- bp_metrics(rd_min[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))], win9, carry = 15)
  e9 <- merge(e9, win9[, .(LOG_ID, win_min = as.numeric(difftime(win_end, win_start, units = "mins")))], by = "LOG_ID")
  e9[, adequate := n_readings >= 10 & monitored_min / win_min >= 0.5]
  d <- merge(cv[, .(caseid, subjectid, age_num, win_ok)], e9[, .(caseid = as.integer(LOG_ID), n_readings, bp_source, adequate)], by = "caseid", all.x = TRUE)
  s0 <- st("VitalDB 全部病例", d, "subjectid"); s1 <- st("有 Solar8000/ART_MBP 通道", s0[caseid %in% art_cases], "subjectid")
  s2 <- st("ART_MBP 通道已下载且可解析", s1[caseid %in% art_ok], "subjectid"); s3 <- st("年龄 ≥18 岁", s2[(age_num >= 18) %in% TRUE], "subjectid")
  s4 <- st("有有效麻醉时间窗", s3[win_ok == TRUE], "subjectid"); s5 <- st("时间窗内有血压读数", s4[!is.na(n_readings)], "subjectid")
  el <- st("血压数据合格（≥10 个读数且覆盖 ≥50%）", s5[adequate %in% TRUE], "subjectid")
  FLW <- rbindlist(FLW); stopifnot(identical(FLW$病例, c(6388L, 3724L, 3724L, 3683L, 3682L, 3682L, 3653L)), identical(FLW$患者, c(6090L, 3579L, 3579L, 3547L, 3546L, 3546L, 3520L)))   # 实现检查 1
  el <- merge(el[, .(caseid, subjectid)], cs[, .(caseid, asa, ane_type, opname, optype, casestart, caseend, anestart, aneend)], by = "caseid"); setorder(el, caseid)
  E9 <- e9[, .(LOG_ID, min_below, bp_source)]
  pop <- cbind(el[, .(LOG_ID = as.character(caseid), pid = pidx(subjectid), chunk = sprintf("%d", caseid %% 10L), anes = fifelse(is.na(ane_type), "（缺失）", ane_type))],
               flags(paste(el$opname, el$optype), suppressWarnings(as.numeric(el$asa)), el$ane_type))
  COH <- "VDB"
}
fwrite(FLW, of(sprintf("%s_flow.csv", db))); fwrite(pop, of(sprintf("%s_pop.csv", db)))
REGC <- lapply(setNames(COH, COH), function(p) { r <- fread(file.path(REG, sprintf("M_%s_cases.csv", p)), colClasses = list(character = "LOG_ID")); r[LOG_ID %in% pop$LOG_ID] })

# ---------- 2. 逐块：六种实现方式 ----------
chr <- function(z) { z <- as.character(z); z[is.na(z)] <- ""; z }
same_v <- function(a, b) if (is.numeric(a) || is.numeric(b)) all((is.na(a) & is.na(b)) | abs(as.numeric(a) - as.numeric(b)) < TOL, na.rm = FALSE) %in% TRUE else identical(chr(a), chr(b))
pk <- function(x, p, cols = c("H", "U", "gt_bound")) setnames(x[, c("LOG_ID", cols), with = FALSE], cols, paste0(p, "_", cols))
fl <- db == "MOVER"; todo <- setdiff(sort(unique(pop$chunk)), sub("^\\.done_", "", list.files(of(db), "^\\.done_", all.files = TRUE))); nd <- 0L
for (k in todo) {
  if (nd >= MAXC) break
  ids <- pop[chunk == k]$LOG_ID
  if (db == "MOVER") {
    raw <- rbindlist(lapply(Sys.glob(file.path(LOCAL_DIR, "U9b_flow", "*", paste0("bucket=", k), "*.parquet")), function(p) as.data.table(read_parquet(p))), fill = TRUE)
    if ("bucket" %in% names(raw)) raw[, bucket := NULL]; raw <- raw[LOG_ID %in% ids]
    it <- info[LOG_ID %in% ids]; tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
    pb <- prep_bp_rows(copy(raw))[RECORD_TYPE == "PRE-OP" & map >= MAP_LO & map <= MAP_HI, .(LOG_ID, t = as.numeric(t), map)]   # 基线：同 U33 的 G1
    B1 <- merge(pb, it[, .(LOG_ID, io = as.numeric(in_or))], by = "LOG_ID")[!is.na(io) & t <= io & t >= io - 24 * 3600, .(base = max(map)), by = LOG_ID]
    rd <- m_readings_mover(copy(raw)); g <- g2_bad(raw); rd2 <- m_readings_mover_g2(copy(raw[!g$drop])); rm(raw, pb)
  } else {
    e1 <- el[as.character(caseid) %in% ids]; rv <- rdall[as.character(caseid) %in% ids]
    tm <- m_tm_vitaldb(e1$caseid, e1$casestart, e1$caseend, e1$anestart, e1$aneend)
    B1 <- data.table(LOG_ID = character(), base = numeric())                        # 基线排除不适用（没有术前血压字段）
    rd <- m_readings_vitaldb(rv); rd2 <- m_readings_vitaldb_g2(rv); rm(rv)
  }
  W <- m_windows(rd, tm); W2 <- m_windows(rd2, tm)
  M2 <- m_run(rd, W, "eng", "eng", CARRY_ENG, "full", FALSE, FALSE)                # 第 2 种：引擎组合
  k9 <- merge(M2[, .(LOG_ID, H, art_src)], E9[LOG_ID %in% ids], by = "LOG_ID")       # 实现检查 2：逐台重现冻结引擎
  if (nrow(k9) != length(ids) || max(abs(k9$H - k9$min_below)) >= 1e-9 || any(k9$art_src != (k9$bp_source == "有创动脉"))) stop(sprintf("实现检查 2 不符：%s 块 %s", db, k))
  art <- M2[art_src == TRUE]$LOG_ID
  M1 <- m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", FALSE, fl)                # 第 1 种：规格组合
  M3 <- m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", TRUE, fl)                 # 第 3 种：先各自沿用、再取较高值
  M4 <- m_run(rd2, W2, "spec", "spec", CARRY_SPEC, "full", FALSE, fl)              # 第 4 种：U33 G2 的读数
  M5a <- if (length(art)) m_run(rd[LOG_ID %in% art], W[LOG_ID %in% art], "spec", "spec", CARRY_SPEC, 0L, FALSE, fl) else M1[0]   # 第 5 种：动脉线病例五分钟中位数（起点 0）
  M6 <- m_run(rd, W, "spec", "spec", CARRY_ENG, "full", FALSE, fl)                 # 第 6 种：沿用上限 15 分钟
  M5 <- rbind(M5a, M1[!(LOG_ID %in% art)], fill = TRUE)
  R <- data.table(LOG_ID = ids, art = ids %in% art, spec_def = ids %in% m_win(W, "spec")$LOG_ID, spec_def2 = ids %in% m_win(W2, "spec")$LOG_ID)
  R <- merge(R, B1, by = "LOG_ID", all.x = TRUE)[, x_base := !is.na(base) & base < BASE_THR][, base := NULL]
  R <- Reduce(function(a, b) merge(a, b, by = "LOG_ID", all.x = TRUE), list(R, pk(M1, "m1"), pk(M2, "m2"), pk(M3, "m3"), pk(M4, "m4"), pk(M5, "m5"), pk(M6, "m6")))
  setorder(R, LOG_ID)
  # 实现检查 3：研究队列落在本块的病例逐台与登记结果相同（第 4 种在收尾时对照 U33 的计数）
  CK <- rbindlist(lapply(COH, function(p) { rc <- REGC[[p]][LOG_ID %in% ids]; setorder(rc, LOG_ID); x <- R[LOG_ID %in% rc$LOG_ID]; a <- rc$art
    tests <- list(art = same_v(x$art, rc$art), m1_H = same_v(x$m1_H, rc$spec_H), m1_U = same_v(x$m1_U, rc$spec_U), m1_b = same_v(x$m1_gt_bound, rc$spec_gt_bound),
                  m2_H = same_v(x$m2_H, rc$eng_H), m2_U = same_v(x$m2_U, rc$eng_U), m2_b = same_v(x$m2_gt_bound, rc$eng_gt_bound),
                  m3_H = same_v(x$m3_H, rc$sep_H), m3_U = same_v(x$m3_U, rc$sep_U), m3_gt = identical(x$m3_H > FLAG_MIN, as.logical(rc$sep_gt)),
                  m5_H = same_v(x$m5_H[a], rc$d3_0_H[a]), m5_U = same_v(x$m5_U[a], rc$d3_0_U[a]), m5_b = same_v(x$m5_gt_bound[a], rc$d3_0_gt_bound[a]),
                  m6_H = same_v(x$m6_H[a], rc$f_spec_15_full_H[a]), m6_U = same_v(x$m6_U[a], rc$f_spec_15_full_U[a]), m6_b = same_v(x$m6_gt_bound[a], rc$f_spec_15_full_gt_bound[a]))
    data.table(库 = db, 块 = k, 队列 = p, 病例 = nrow(rc), 动脉线 = sum(a), 不符的项 = paste(names(tests)[!unlist(tests)], collapse = " ")) }))
  fwrite(CK, of(db, sprintf("check_%s.csv", k)))
  if (any(nzchar(CK$不符的项))) stop(sprintf("实现检查 3 不符：%s 块 %s：%s", db, k, paste(CK$队列, CK$不符的项, collapse = "；")))
  fwrite(R, of(db, sprintf("c_%s.csv", k))); writeLines("done", of(db, paste0(".done_", k))); nd <- nd + 1L
  message(format(Sys.time(), "%H:%M:%S"), " U35 ", db, " chunk ", k, " done (", length(ids), " cases)"); invisible(gc())
}
left <- setdiff(sort(unique(pop$chunk)), sub("^\\.done_", "", list.files(of(db), "^\\.done_", all.files = TRUE)))
if (!length(left)) { writeLines("done", of(paste0(".done_", db))); message("U35 ", db, " all chunks done") } else message("U35 ", db, ": ", length(left), " chunks left")
