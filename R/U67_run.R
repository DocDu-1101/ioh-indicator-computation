# ============================================================
# U67：因血压数据不足而被排除的病例（事后、描述性；只用暴露数据与非结局变量；计划 protocol/U67_plan.md，tag u67-plan-r1）
#   运行：U67_OUT=derived_local/U67/run1 Rscript R/U67_run.R <C|R0|VDB>（两次独立运行 run1、run2，每个队列一个进程；完成标记 .done_<队列>；调试用 dev<k>）
#   人群：照各队列原有的流程重建「血压数据合格」这一步之前的病例（计划第 2 节）；A 被排除的原因与描述；B 规格组合下的分类（冻结的模块 M 函数）；C 确认队列被排除与纳入病例的特征
#   读取：每个文件都在读入时限定列（fread(select = )、read_parquet(col_select = )、scan 跳过不读的字段；计划第 1 节的表）；只写汇总 CSV（不写逐例结果），不打印逐行数据
#   实现时与计划第 1.4 节的一处不同（运行之前）：引擎时间窗不调用 uc0_windows（它要用一个结局字段名单中的列），改用冻结的 info_times + m_tm_mover（同一定义：进出手术室，缺失时麻醉起止），
#     由合格标记与 03（exposure_ioh.csv）、C0b3（C0b3_confirm_exposure.parquet）逐台相同的实现检查确认
#   实现检查（不符即停止）：计划第 2–3 节的断言
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("R_exposure_engine.R"); source("R/U28_lib_m.R")
source("R/UC0_lib.R"); source("R/UC0b_lib.R"); source("R/UC0b2_lib.R"); source("R/UC0b3_lib.R")
source("R/U28_data.R")                                                                     # 只用其中的 info_times()（只读 4 个时间列）；该文件中其他读数据的函数都不调用
suppressPackageStartupMessages(library(arrow))
pop <- commandArgs(TRUE)[1]; stopifnot(pop %in% c("C", "R0", "VDB"))
OUT <- gsub("\\\\", "/", Sys.getenv("U67_OUT")); stopifnot(grepl("^derived_local/U67/(run[12]|dev[0-9]+)$", OUT)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
of <- function(...) file.path(OUT, ...)
if (file.exists(of(paste0(".done_", pop)))) { message("U67 ", pop, ": already done"); quit(save = "no") }
TOL <- 1e-9; ST <- c("flag", "indet", "noflag")
J1 <- file.path(dirname(normalizePath(".", winslash = "/")), "repro_20261027", "u42-J1", "derived_local", "U29_real", "run1"); stopifnot(dir.exists(J1))   # u42-d3fix-r1 更正后的模块 M
NFIN <- c(C = 1690L, R0 = 730L, VDB = 1363L)
EXPN <- list(C = c(pre = 2010L, pre_p = 1923L, adq = 1776L, adq_p = 1732L, exc = 234L), R0 = c(pre = 823L, pre_p = 780L, adq = 758L, adq_p = 735L, exc = 65L),
             VDB = c(pre = 1372L, pre_p = NA, adq = 1363L, adq_p = NA, exc = 9L))
CHK <- data.table(item = character(), value = character()); ck <- function(item, value) CHK <<- rbind(CHK, data.table(item = item, value = as.character(value)))
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
mx <- function(a, b) { stopifnot(length(a) > 0, length(a) == length(b), identical(is.na(a), is.na(b))); if (all(is.na(a))) 0 else max(abs(a - b), na.rm = TRUE) }   # 逐台最大差（两列须等长、缺失位置相同）
q3 <- function(x) { x <- as.numeric(x[!is.na(x)]); if (length(x)) unname(stats::quantile(x, c(.25, .5, .75))) else rep(NA_real_, 3) }
BPCOLS <- c("LOG_ID", "FLO_DISPLAY_NAME", "RECORDED_TIME", "MEAS_VALUE")                       # prep_bp_rows 所用的全部列
rd_bp <- function(dir) rbindlist(lapply(list.files(file.path(LOCAL_DIR, dir), "\\.parquet$", full.names = TRUE), function(p) as.data.table(arrow::read_parquet(p, col_select = tidyselect::all_of(BPCOLS)))), fill = TRUE)
INFO_COLS <- c("LOG_ID", "MRN", "BIRTH_DATE", "SEX", "ASA_RATING_C", "PATIENT_CLASS_NM", "PRIMARY_PROCEDURE_NM", "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "AN_STOP_DATETIME")
read_info <- function(ids) unique(fread(find_file("patient_information"), select = INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ids]
Mcases <- function() { x <- fread(file.path(J1, sprintf("M_%s_cases.csv", pop)), select = c("LOG_ID", "art", "spec_defined", "spec_H", "spec_U", "spec_gt_bound", "spec_ge_bound"), colClasses = list(character = "LOG_ID"))
  stopifnot(nrow(x) == NFIN[[pop]], !anyDuplicated(x$LOG_ID)); setorder(x, LOG_ID); x }
# 引擎时间窗（冻结的 m_tm_mover：进出手术室，缺失时麻醉起止；先后颠倒时无定义）→ bp_metrics 所用的 POSIXct
eng_win <- function(tm) tm[!is.na(eng_ws) & !is.na(eng_we), .(LOG_ID, win_start = as.POSIXct(eng_ws, origin = "1970-01-01", tz = "UTC"), win_end = as.POSIXct(eng_we, origin = "1970-01-01", tz = "UTC"))]

# ---------- 1. 这一步之前的病例、读数与时间界限 ----------
if (pop %in% c("C", "R0")) {
  if (pop == "C") { cand <- unique(fread(file.path(LOCAL_DIR, "uc0b3_candidate_ids.csv"), select = c("LOG_ID", "MRN"), colClasses = "character"), by = "LOG_ID")
    ids_r1 <- fread(file.path(LOCAL_DIR, "uc0b_candidate_ids.csv"), select = "LOG_ID", colClasses = "character")$LOG_ID
    raw <- rbind(rd_bp("uc0b_bp_parts"), rd_bp("uc0b2_bp_parts")[!LOG_ID %in% ids_r1], fill = TRUE)[LOG_ID %in% cand$LOG_ID] }       # 同 R/UC0b3_exposure.R 第 36 行、R/U28_data.R 第 31–32 行
  if (pop == "R0") { cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), select = c("LOG_ID", "MRN"), colClasses = "character"), by = "LOG_ID")
    raw <- rd_bp("flow_bp_parts")[LOG_ID %in% cand$LOG_ID] }                                                                     # 同 R/U28_data.R 第 33 行
  info <- read_info(cand$LOG_ID); stopifnot(nrow(info) == nrow(cand), setequal(info$LOG_ID, cand$LOG_ID))
  it <- info_times(cand$LOG_ID); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
  bp <- prep_bp_rows(copy(raw)); rd <- m_readings_mover(copy(raw)); rm(raw); invisible(gc())
  win <- eng_win(tm); fl <- TRUE
  pre <- merge(cand, info[, !"MRN"], by = "LOG_ID"); pid <- "MRN"
}
if (pop == "VDB") {
  source("U3_whitelist.R"); MAIN_GROUPS <- c("结直肠", "胃", "胰腺"); TR <- c(art = "Solar8000/ART_MBP", nibp = "Solar8000/NIBP_MBP")
  cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "subjectid", "casestart", "caseend", "anestart", "aneend", "department", "optype", "dx", "opname"), na.strings = NA_STRINGS)
  cs[, `:=`(dx = trimws(dx), opname = trimws(opname))]
  m_dx <- DX_WL[match(cs$dx, DX_WL$text)]; m_op <- OP_WL[match(cs$opname, OP_WL$text)]                                          # U3b_vitaldb_cohort_r2.R 第 29–32 行
  cs[, `:=`(dx_lab = fifelse(is.na(m_dx$label), DX_DEFAULT$label, m_dx$label), op_lab = fifelse(is.na(m_op$label), OP_DEFAULT$label, m_op$label), grp = m_op$group)]
  cs[, in_scope := (department == "General surgery" & optype %in% c("Colorectal", "Stomach", "Biliary/Pancreas", "Hepatic")) |
                   (department == "Thoracic surgery" & (grepl("esoph", dx, ignore.case = TRUE) | grepl("esoph", opname, ignore.case = TRUE)))]
  tk <- scan(gzfile(file.path(VITALDB_DIR, "trks_raw")), what = list(caseid = 0L, tname = "", NULL), sep = ",", skip = 1, quiet = TRUE)   # 第 3 个字段（tid）在读入时跳过
  has_trk <- unique(tk$caseid[tk$tname %in% TR]); rm(tk)
  fl_n <- c(all = nrow(cs)); d <- cs[in_scope == TRUE]; fl_n["scope"] <- nrow(d); d <- d[dx_lab %in% "纳入"]; fl_n["dx"] <- nrow(d); d <- d[op_lab %in% "纳入"]; fl_n["op"] <- nrow(d)
  d <- d[grp %in% MAIN_GROUPS]; fl_n["grp"] <- nrow(d)
  # 原流程在此有一步要用一个结局时间列（计划第 2 节），U67 不读；原流程在这一步排除 0 例（1,378 → 1,378），略去后是同一组病例
  rid <- d[, .N, by = subjectid][N > 1]$subjectid; d <- d[!subjectid %in% rid]; fl_n["repeat"] <- nrow(d); d <- d[caseid %in% has_trk]; fl_n["track"] <- nrow(d)
  EXPF <- c(all = 6388L, scope = 3136L, dx = 1810L, op = 1642L, grp = 1378L, `repeat` = 1372L, track = 1372L)                     # output_safe/U29d_vitaldb_flow_check.md 的剩余例数
  if (!identical(as.integer(fl_n[names(EXPF)]), unname(EXPF))) stop(sprintf("VitalDB 流程人数与原流程不符：%s", paste(names(fl_n), fl_n, collapse = " ")))
  ck("VDB_flow_steps_equal_original", paste(fl_n, collapse = "/"))
  rdv <- as.data.table(arrow::read_parquet(file.path("vitaldb_local", "bp_readings_r2.parquet"), col_select = c("caseid", "src", "sec", "val")))[caseid %in% d$caseid]
  rd <- m_readings_vitaldb(rdv); tm <- m_tm_vitaldb(d$caseid, d$casestart, d$caseend, d$anestart, d$aneend)
  rd_min <- rdv[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]                  # U3b 第 125 行
  bp <- rd_min[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))]
  win <- d[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))][!is.na(win_start) & !is.na(win_end) & win_end > win_start]   # U3b 第 122–123 行
  rm(rdv, rd_min); fl <- FALSE
  pre <- d[, .(LOG_ID = as.character(caseid), MRN = as.character(subjectid))]; pid <- "subjectid"
}
setorder(pre, LOG_ID)

# ---------- 2. 合格（引擎时间窗，沿用 15 分钟；读数 ≥10 且覆盖 ≥50%） ----------
e <- bp_metrics(bp[LOG_ID %in% pre$LOG_ID], win, carry = 15)
G <- merge(pre[, .(LOG_ID, MRN)], win[, .(LOG_ID, case_min = as.numeric(difftime(win_end, win_start, units = "mins")))], by = "LOG_ID", all.x = TRUE)
G <- merge(G, e[, .(LOG_ID, n_readings, monitored_min, bp_source, min_below)], by = "LOG_ID", all.x = TRUE)
G[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]
artany <- merge(bp[LOG_ID %in% pre$LOG_ID & map >= 20 & map <= 200 & source == "有创动脉", .(LOG_ID, t)], win, by = "LOG_ID")[t >= win_start & t <= win_end, .(n_art_any = .N), by = LOG_ID]
G <- merge(G, artany, by = "LOG_ID", all.x = TRUE); G[is.na(n_art_any), n_art_any := 0L]; setorder(G, LOG_ID)
nf <- c(pre = nrow(G), pre_p = uniqueN(G$MRN), adq = sum(G$adequate), adq_p = uniqueN(G[adequate == TRUE]$MRN), exc = sum(!G$adequate))
ex <- EXPN[[pop]]; okn <- vapply(names(ex), function(k) is.na(ex[[k]]) || nf[[k]] == ex[[k]], TRUE)
if (!all(okn)) stop(sprintf("「之前 / 合格 / 被排除」与计划第 2 节的表不符：%s", paste(names(nf), nf, collapse = " ")))
ck("flow_counts_equal_plan_table", paste(names(nf), nf, sep = "=", collapse = " "))
# 与原流程逐台相同
if (pop == "R0") { x3 <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), select = c("LOG_ID", "case_min", "n_readings", "bp_source", "monitored_min", "coverage", "adequate", "min_below65"), colClasses = list(character = "LOG_ID"))
  x3[, adequate := as.logical(adequate) %in% TRUE]; k <- merge(G, x3, by = "LOG_ID", suffixes = c("", "_03")); stopifnot(nrow(k) == nrow(G))
  same_adq <- identical(k$adequate, k$adequate_03); kk <- k[!is.na(n_readings_03)]
  same_n <- identical(as.integer(kk$n_readings), as.integer(kk$n_readings_03)) && mx(kk$coverage, kk$coverage_03) < TOL && identical(kk$bp_source, kk$bp_source_03) && mx(kk$min_below, kk$min_below65) < TOL &&
    mx(k$case_min, k$case_min_03) < TOL
  if (!(same_adq && same_n)) stop("发现队列：重算的合格标记或指标与 03 的 exposure_ioh.csv 不同")
  ck("R0_adequacy_and_metrics_equal_exposure_ioh", sprintf("%d cases", nrow(k))) }
if (pop == "C") { x0 <- as.data.table(arrow::read_parquet(file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"), col_select = c("LOG_ID", "g8", "age", "female", "asa3", "mis", "case_min", "n_readings", "monitored_min", "coverage",
          "bp_source", "art", "H1", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")))
  ids0 <- fread(file.path(LOCAL_DIR, "C0b3_confirm_ids.csv"), select = c("LOG_ID", "MRN"), colClasses = "character"); x0 <- merge(x0, ids0, by = "LOG_ID"); stopifnot(nrow(x0) == NFIN[["C"]])
  k <- merge(G, x0, by = "LOG_ID", suffixes = c("", "_0")); stopifnot(nrow(k) == NFIN[["C"]], all(k$adequate))
  if (!(mx(k$case_min, k$case_min_0) < TOL && identical(as.integer(k$n_readings), as.integer(k$n_readings_0)) && mx(k$monitored_min, k$monitored_min_0) < TOL &&
        mx(k$coverage, k$coverage_0) < TOL && identical(k$bp_source, k$bp_source_0) && mx(k$min_below, k$H1) < TOL)) stop("确认队列：最终队列的指标与 C0b3_confirm_exposure.parquet 不同")
  ck("C_final_cohort_metrics_equal_C0b3", sprintf("%d cases", nrow(k))) }
if (pop == "VDB") { fin <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"), select = c("caseid", "grp", "cohort"))[cohort == "main"]
  if (!setequal(as.character(fin$caseid), G[adequate == TRUE]$LOG_ID)) stop("VitalDB：合格病例与 cohort_r2_ids.csv 的主分析人群不同")
  ck("VDB_adequate_equal_cohort_r2_ids_main", nrow(fin)) }

# ---------- 3. 患者数 ----------
M <- Mcases(); fin_ids <- M$LOG_ID; stopifnot(all(fin_ids %in% G[adequate == TRUE]$LOG_ID))
fin_p <- unique(G[LOG_ID %in% fin_ids]$MRN); exc_p <- unique(G[adequate == FALSE]$MRN); adq_p <- unique(G[adequate == TRUE]$MRN)
FL <- data.table(item = c("before_cases", "before_patients", "adequate_cases", "adequate_patients", "excluded_cases", "excluded_patients", "excluded_patients_with_another_adequate_case", "excluded_patients_in_final_cohort", "final_cohort"),
                 n = c(nf[["pre"]], nf[["pre_p"]], nf[["adq"]], nf[["adq_p"]], nf[["exc"]], length(exc_p), length(intersect(exc_p, adq_p)), length(intersect(exc_p, fin_p)), length(fin_ids)))
fwrite(FL, of(sprintf("U67_%s_flow.csv", pop)))

# ---------- A：被排除的原因与描述 ----------
X <- G[adequate == FALSE]
X[, reason := fcase(is.na(case_min), "window_undefined", is.na(n_readings) | n_readings == 0, "no_valid_reading", n_readings < 10, "readings_1_9", coverage < 0.5, "coverage_lt_0.50", default = "other")]
if (any(X$reason == "other")) stop("被排除的病例中有不属于第 3 节 A 各类的")
RS <- c("no_valid_reading", "readings_1_9", "coverage_lt_0.50", "window_undefined")
X[is.na(n_readings) & !is.na(case_min), n_readings := 0L]                                                                      # 时间窗有定义而没有有效读数：0；时间窗无定义：缺失
desc <- function(v, lab) { q <- q3(X[[v]]); data.table(kind = "describe", item = lab, n = sum(!is.na(X[[v]])), q1 = q[1], median = q[2], q3 = q[3]) }
A <- rbind(data.table(kind = "reason", item = RS, n = vapply(RS, function(r) sum(X$reason == r), 0L), q1 = NA_real_, median = NA_real_, q3 = NA_real_),
  desc("case_min", "window_min"), desc("n_readings", "valid_readings"), desc("coverage", "coverage"),
  data.table(kind = "count", item = c("arterial_line_table1_definition", "any_valid_arterial_reading_in_window"), n = c(sum(X$bp_source %in% "有创动脉"), sum(X$n_art_any >= 1)), q1 = NA_real_, median = NA_real_, q3 = NA_real_))
stopifnot(sum(A[kind == "reason"]$n) == nf[["exc"]])
fwrite(A, of(sprintf("U67_%s_A.csv", pop)))

# ---------- B：规格组合下的分类（冻结的模块 M 函数） ----------
W <- m_windows(rd, tm)
S <- m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", FALSE, fl)
E <- m_run(rd, W, "eng", "eng", CARRY_ENG, "full", FALSE, FALSE)
Bc <- merge(G[, .(LOG_ID, adequate)], S[, .(LOG_ID, H, U, gt_bound, ge_bound)], by = "LOG_ID", all.x = TRUE)
Bc[, `:=`(art = LOG_ID %in% E[art_src == TRUE]$LOG_ID, gt = fifelse(is.na(gt_bound), "uncomputable", gt_bound), ge = fifelse(is.na(ge_bound), "uncomputable", ge_bound))]
stopifnot(identical(is.na(Bc$H), !Bc$LOG_ID %in% W[!is.na(spec_ws)]$LOG_ID))                                                   # 「无法计算」= 规格时间窗无定义
# 实现检查：最终队列逐例与模块 M 登记结果（u42-d3fix-r1）相同
k <- merge(M, Bc, by = "LOG_ID"); stopifnot(nrow(k) == NFIN[[pop]])
okM <- identical(as.logical(k$spec_defined), !is.na(k$H)) && identical(as.logical(k$art.x), k$art.y) &&
  all(abs(k$spec_H - k$H) < TOL, na.rm = TRUE) && identical(is.na(k$spec_H), is.na(k$H)) && all(abs(k$spec_U - k$U) < TOL, na.rm = TRUE) && identical(is.na(k$spec_U), is.na(k$U)) &&
  identical(fifelse(is.na(k$spec_gt_bound) | k$spec_gt_bound == "", "uncomputable", k$spec_gt_bound), k$gt) && identical(fifelse(is.na(k$spec_ge_bound) | k$spec_ge_bound == "", "uncomputable", k$spec_ge_bound), k$ge)
if (!okM) stop("B 部分：最终队列病例的分类与模块 M 登记结果不同")
ck("B_final_cohort_equal_module_M_cases", nrow(k))
CAT <- c(ST, "uncomputable")
brow <- function(x, rowlab, sub, bnd) { v <- x[[bnd]]; data.table(row = rowlab, subset = sub, boundary = bnd, N = nrow(x), flag = sum(v == "flag"), indet = sum(v == "indet"), noflag = sum(v == "noflag"), uncomputable = sum(v == "uncomputable")) }
SUBS <- list(all = function(x) x, arterial = function(x) x[art == TRUE], other = function(x) x[art == FALSE]); ROWS <- list(adequate = function(x) x[adequate == TRUE], excluded = function(x) x[adequate == FALSE], total = function(x) x)
B <- rbindlist(lapply(c("gt", "ge"), function(bb) rbindlist(lapply(names(ROWS), function(r) rbindlist(lapply(names(SUBS), function(u) brow(SUBS[[u]](ROWS[[r]](Bc)), r, u, bb)))))))
stopifnot(all(B$flag + B$indet + B$noflag + B$uncomputable == B$N))
for (bb in c("gt", "ge")) for (u in names(SUBS)) { z <- B[boundary == bb & subset == u]; stopifnot(all(unlist(z[row == "adequate", ..CAT]) + unlist(z[row == "excluded", ..CAT]) == unlist(z[row == "total", ..CAT]))) }
for (bb in c("gt", "ge")) for (r in names(ROWS)) { z <- B[boundary == bb & row == r]; stopifnot(all(unlist(z[subset == "arterial", ..CAT]) + unlist(z[subset == "other", ..CAT]) == unlist(z[subset == "all", ..CAT]))) }
ck("B_rows_sum_consistent", "TRUE")
fwrite(B, of(sprintf("U67_%s_B.csv", pop)))

# ---------- C：被排除与纳入病例的特征（只做确认队列） ----------
if (pop == "C") {
  Z <- merge(G[adequate == FALSE, .(LOG_ID, MRN, case_min, bp_source, min_below, n_readings)], info[, !"MRN"], by = "LOG_ID")
  P <- toupper(Z$PRIMARY_PROCEDURE_NM); pn <- tolower(Z$PRIMARY_PROCEDURE_NM); cg <- uc0b3_category(P, pn); Z[, `:=`(big = cg$big, proc_group = cg$sub)]
  stopifnot(!anyNA(Z$big))
  Z <- uc0_covariates(Z); Z[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), g8 = uc0b3_group8(pnU, proc_group, big))]
  Z[, `:=`(art = as.integer(bp_source %in% "有创动脉"), H1 = min_below)]
  Z[is.na(n_readings) | n_readings == 0, art := NA_integer_]                                                                    # 没有有效读数：动脉线与引擎分钟无值
  stopifnot(!any(Z$g8 == "未归入"))
  GRPS <- list(excluded = Z, included = x0)
  PR <- list(Gastrointestinal = c("结直肠", "上消化道", "肝胆胰"), Colorectal = "结直肠", Urological = c("膀胱切除", "肾或肾输尿管切除", "前列腺切除"), Hysterectomy = "子宫切除", `Exenteration, cytoreduction or HIPEC` = "廓清/减灭/HIPEC")
  cont <- function(var, lab) rbindlist(lapply(names(GRPS), function(g) { x0v <- GRPS[[g]][[var]]; x <- as.numeric(x0v[!is.na(x0v)]); q <- q3(x)
    data.table(variable = lab, level = "", type = "continuous", group = g, n_group = length(x0v), n_nonmiss = length(x), count = NA_integer_, p = NA_real_, median = q[2], q1 = q[1], q3 = q[3],
               mean = if (length(x)) mean(x) else NA_real_, sd = if (length(x) > 1) sd(x) else NA_real_) }))
  binv <- function(var, lab, level = "", f = function(z) z == 1) rbindlist(lapply(names(GRPS), function(g) { x0v <- GRPS[[g]][[var]]; ok <- !is.na(x0v); kk <- sum(f(x0v[ok]))
    data.table(variable = lab, level = level, type = "binary", group = g, n_group = length(x0v), n_nonmiss = sum(ok), count = as.integer(kk), p = if (sum(ok)) kk / sum(ok) else NA_real_,
               median = NA_real_, q1 = NA_real_, q3 = NA_real_, mean = NA_real_, sd = NA_real_) }))
  CT <- rbindlist(c(list(cont("age", "Age, yr"), binv("female", "Sex", "Female"), binv("female", "Sex", "Male", function(z) z == 0)),
    lapply(c("1-2", "3", "4-5"), function(l) binv("asa3", "ASA physical status", sub("-", "–", l, fixed = TRUE), function(z) as.character(z) == l)),
    lapply(names(PR), function(l) binv("g8", "Procedure group", l, function(z) z %in% PR[[l]])),
    list(binv("mis", "Minimally invasive approach"), cont("case_min", "Case duration, min"), binv("art", "Arterial line"),
         cont("H1", "Cumulative minutes with MAP <65 mmHg (engine)"), binv("H1", "More than 15 minutes with MAP <65 mmHg (engine)", "", function(z) z > 15),
         binv("dx_htn", "Hypertension"), binv("dx_dm", "Diabetes"), binv("dx_ckd", "Chronic kidney disease"), binv("dx_anemia", "Anemia"))))
  # 实现检查：纳入组与 Table 1 确认队列一列相同（manuscript_v16.md）
  ms <- readLines(file.path("manuscript", "manuscript_v16.md"), encoding = "UTF-8", warn = FALSE); a <- which(startsWith(ms, "**Table 1.**")); stopifnot(length(a) == 1)
  t1 <- ms[a:(a + 40)]; t1 <- t1[startsWith(t1, "| ")]; t1c <- lapply(strsplit(t1, " | ", fixed = TRUE), function(z) c(sub("^\\| *", "", z[1]), z[2]))
  t1v <- setNames(vapply(t1c, `[`, "", 2), trimws(vapply(t1c, `[`, "", 1)))
  rhu <- function(v, d) floor(v * 10^d + 0.5 + 1e-9) / 10^d                                                                      # 四舍五入（.5 进位，同 V8c）
  fmtb <- function(r) sprintf("%s (%.1f)", format(r$count, big.mark = ","), rhu(100 * r$p, 1)); fmtc <- function(r) sprintf("%.0f (%.0f–%.0f)", rhu(r$median, 0), rhu(r$q1, 0), rhu(r$q3, 0))
  inc <- CT[group == "included"]; lab1 <- ifelse(nzchar(inc$level), inc$level, inc$variable)
  lab1[inc$variable == "Procedure group" & inc$level == "Colorectal"] <- "Colorectal (part of gastrointestinal)"
  got <- ifelse(inc$type == "binary", vapply(seq_len(nrow(inc)), function(i) fmtb(inc[i]), ""), vapply(seq_len(nrow(inc)), function(i) fmtc(inc[i]), ""))
  okT1 <- vapply(seq_along(lab1), function(i) lab1[i] %in% names(t1v) && t1v[[lab1[i]]] == got[i], TRUE)
  if (!all(okT1)) stop("C 部分：纳入组与 Table 1 确认队列一列不同：", paste(lab1[!okT1], collapse = "、"))
  ck("C_included_equal_Table1_confirmation_column", sprintf("%d rows", length(okT1)))
  fwrite(CT, of(sprintf("U67_%s_C.csv", pop)))
}
fwrite(CHK, of(sprintf("U67_%s_checks.csv", pop)))
writeLines("done", of(paste0(".done_", pop))); message("U67 ", pop, ": all implementation checks passed")
