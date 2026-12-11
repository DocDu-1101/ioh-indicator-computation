# ============================================================
# U28 驱动共用：运行模式、输出目录、三个人群的暴露数据与结局量（OSF v3.0 §2、§4、§7）
#   模式（环境变量 U28_MODE）：
#     masked —— 登记前的遮蔽演练（§7）：须 U28_MASKED = 1，输出目录 U28_OUT 必须在 u28_masked/ 之下；结局量在病人之间整体打乱（c_permute，固定种子）后才形成结局
#     real   —— 登记之后（U29）：须 U_REAL_OUTCOME = YES_AFTER_OSF_V3（只在运行命令的进程中设置）
#   其他任何情况：在读取任何数据之前停止
# ============================================================
u28_mode <- function() {
  m <- Sys.getenv("U28_MODE"); o <- Sys.getenv("U28_OUT")
  if (identical(m, "masked")) { if (!identical(Sys.getenv("U28_MASKED"), "1") || !grepl("(^|/)u28_masked/", gsub("\\\\", "/", o))) stop("已拦截：遮蔽模式须由演练脚本设置，输出须在 u28_masked/ 之下"); return("masked") }
  if (identical(m, "real")) { if (!identical(Sys.getenv("U_REAL_OUTCOME"), "YES_AFTER_OSF_V3")) stop("已拦截：真实模式须在 OSF v3.0 登记之后设置口令"); return("real") }
  stop("已拦截：未设置 U28_MODE（masked 或 real）") }
u28_out <- function(...) { o <- Sys.getenv("U28_OUT"); dir.create(o, showWarnings = FALSE, recursive = TRUE); file.path(o, ...) }
u28_done <- function(job) writeLines("done", u28_out(paste0(".done_", job)))       # 完成标记（演练脚本据此判断是否完成）

# ---------- 暴露侧 ----------
C_COLS28 <- c("LOG_ID", "g8", "H1", "age", "female", "asa3", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "neo_any3", "nonelective", "art", "in_n4")
load_C <- function() { d <- as.data.table(arrow::read_parquet(file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"), col_select = tidyselect::all_of(C_COLS28)))
  ids <- fread(file.path(LOCAL_DIR, "C0b3_confirm_ids.csv"), colClasses = "character"); d <- merge(d, ids, by = "LOG_ID"); setorder(d, LOG_ID)
  stopifnot(nrow(d) == 1690, sum(d$art) == 534); d }
r0_ids <- function() { cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
  a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "age", "female", "asa", "proc_group", "mis", "case_min", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "bp_source"),
             colClasses = list(character = "LOG_ID"))[LOG_ID %in% cand$LOG_ID]
  a[, `:=`(asa3 = asa3_of(asa), proc = factor(proc_group, levels = names(GRP_LAB)), log_dur = log(case_min))]
  a <- a[complete.cases(a[, COV_FULL, with = FALSE])]; stopifnot(nrow(a) == 730, sum(a$bp_source == "有创动脉") == 320)
  a <- merge(a, cand, by = "LOG_ID"); setorder(a, LOG_ID); a }
info_times <- function(ids) { x <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "AN_STOP_DATETIME"),
                                                colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ids]
  x[, .(LOG_ID, in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), an_s = parse_dt(AN_START_DATETIME, "AN_START_DATETIME"), an_e = parse_dt(AN_STOP_DATETIME, "AN_STOP_DATETIME"))] }
rd_parts <- function(dir) rbindlist(lapply(list.files(file.path(LOCAL_DIR, dir), "\\.parquet$", full.names = TRUE), function(p) as.data.table(arrow::read_parquet(p))), fill = TRUE)
raw_C <- function(ids) { r1 <- fread(file.path(LOCAL_DIR, "uc0b_candidate_ids.csv"), colClasses = "character")$LOG_ID
  rbind(rd_parts("uc0b_bp_parts"), rd_parts("uc0b2_bp_parts")[!LOG_ID %in% r1], fill = TRUE)[LOG_ID %in% ids] }
raw_R0 <- function(ids) rd_parts("flow_bp_parts")[LOG_ID %in% ids]
vdb_main <- function() { ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]; stopifnot(nrow(ids) == 1363)
  cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "casestart", "caseend", "anestart", "aneend"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
  rd <- as.data.table(arrow::read_parquet(file.path("vitaldb_local", "bp_readings_r2.parquet"), col_select = c("caseid", "src", "sec", "val")))[caseid %in% ids$caseid]
  list(ids = ids, cs = cs, rd = rd) }

# ---------- 结局量（只在 masked／real 模式下调用） ----------
# 人群 C 与 R0：术后住院小时（出院时间缺失或早于出手术室为 NA）、院内死亡（DISCH_DISP = Expired，与 R0 代码相同）、去向（Home 开头为 home）、
#   回手术室（U24 的同次住院再次手术配对 + U24b H2c 的名称规则，机械地用于所有名称；住院小时为 NA 时为 NA）
mover_quantities <- function(ids) {
  x <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "OUT_OR_DTTM", "HOSP_DISCH_TIME", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS,
                    showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ids]
  x[, `:=`(out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), disch = parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME"))]
  x[, stay_h := as.numeric(difftime(disch, out_or, units = "hours"))][!(stay_h >= 0) %in% TRUE, stay_h := NA_real_]
  rp <- reop_pairs(ids); rp[, keep2 := h2c_keep(rp)]
  x[, `:=`(death = as.integer(DISCH_DISP %in% "Expired"), dispo = fifelse(is.na(DISCH_DISP), NA_character_, fifelse(grepl("^Home", DISCH_DISP), "home", "nonhome")),
           reop = fifelse(is.na(stay_h), NA_integer_, as.integer(LOG_ID %in% rp[keep2 == TRUE]$LOG_ID)))]
  x <- x[match(ids, LOG_ID)]; stopifnot(identical(x$LOG_ID, ids)); x[, .(LOG_ID, stay_h, death, dispo, reop)] }
# R0 的结局（R0 代码 04 第 238–250 行的写法；手术类型例数 <30 并为「其他」；R0 的 O3 = U24b H2c，O4 = U26 H4c）
r0_outcomes <- function(Q, proc_group) {
  gn <- table(proc_group); lg <- ifelse(proc_group %in% names(gn)[gn >= 30], proc_group, "其他")
  sd <- Q$stay_h / 24; p75 <- vapply(split(sd, lg), function(x) { x <- x[!is.na(x)]; if (length(x)) unname(quantile(x, .75, type = 7)) else NA_real_ }, 0)
  O1 <- fifelse(Q$death == 1, 1L, as.integer(sd > p75[lg]))
  O2 <- fifelse(Q$death == 1 | is.na(Q$dispo), NA_integer_, as.integer(Q$dispo == "nonhome")); O3 <- Q$reop
  O4 <- fifelse(Q$death == 1 | O3 %in% 1L | O2 %in% 1L, 1L, fifelse(Q$death == 0 & O3 %in% 0L & O2 %in% 0L, 0L, NA_integer_))
  data.table(O1, O2, O3, O4) }
# VitalDB：术后住院天数 = (dis − opend)/86400（负值为 NA）、院内死亡；v1.1 主要结局（U_vitaldb_prep.R::vitaldb_outcome 的写法，在主要人群 1,363 例中算 P75）
vdb_quantities <- function(caseids) { cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "dis", "opend", "death_inhosp"), na.strings = NA_STRINGS)
  x <- cs[match(caseids, caseid)]; stopifnot(identical(x$caseid, caseids))
  x[, .(LOG_ID = as.character(caseid), stay_d = fifelse((as.numeric(dis) - as.numeric(opend)) / 86400 < 0, NA_real_, (as.numeric(dis) - as.numeric(opend)) / 86400), death = as.integer(death_inhosp == 1))] }
vdb_outcome1 <- function(Q, grp) { gn <- table(grp); lg <- ifelse(grp %in% names(gn)[gn >= 30], grp, "其他")
  p75 <- vapply(split(Q$stay_d, lg), function(x) { x <- x[!is.na(x)]; if (length(x)) unname(quantile(x, .75, type = 7)) else NA_real_ }, 0)
  fifelse(Q$death == 1, 1L, as.integer(Q$stay_d > p75[lg])) }
