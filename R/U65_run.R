# ============================================================
# U65：「无法判定」的补充描述（事后、描述性；只用暴露数据与基线协变量；计划 protocol/U65_plan.md，tag u65-plan-r1）
#   运行：U65_OUT=derived_local/U65/run1 Rscript R/U65_run.R <R0|C|VDB>（两次独立运行 run1、run2，每个队列一个进程；完成标记 .done_<队列>）
#   A：动脉线病例全分辨率（f_spec_5_full）× 五分钟中位数起点 0（f_spec_5_0）的 3×3 配对交叉表；只读 u42-d3fix-r1 更正后的模块 M 逐例结果（u42-J1 克隆），不重算暴露
#   B：按纳入标准所用的覆盖率（monitored_min / case_min）分层；R0、人群 C 读已有的逐例覆盖率，VitalDB 用冻结的 bp_metrics 按 U3b 的写法重算
#   C：规格组合全分辨率 >15 的三组（明确超标、无法判定、明确未超标）的基线特征；协变量用生成 Table 1 的读取函数，只取协变量列
#   只用 source() 调用冻结函数；只写汇总 CSV（不写逐例结果），不打印逐行数据；不读取结局字段，不设置真实模式口令
#   实现检查（不符即停止）：见计划第 2–4 节的断言
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_data.R")
suppressPackageStartupMessages(library(arrow))
pop <- commandArgs(TRUE)[1]; stopifnot(pop %in% c("R0", "C", "VDB"))
OUT <- gsub("\\\\", "/", Sys.getenv("U65_OUT")); stopifnot(grepl("^derived_local/U65/(run[12]|dev[0-9]+)$", OUT)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)   # dev<k>：调试用（正式运行只用 run1、run2）
of <- function(...) file.path(OUT, ...)
if (file.exists(of(paste0(".done_", pop)))) { message("U65 ", pop, ": already done"); quit(save = "no") }
TOL <- 1e-6
J1 <- file.path(dirname(normalizePath(".", winslash = "/")), "repro_20261027", "u42-J1", "derived_local", "U29_real", "run1"); stopifnot(dir.exists(J1))   # u42-d3fix-r1 更正后的模块 M（同 R/U46_number_check.R 第 9 行）
REG <- file.path(LOCAL_DIR, "U29_real", "run1")                                    # v3-real-r1（只用于核对更正不影响的列）
NCOH <- c(R0 = 730L, C = 1690L, VDB = 1363L); NART <- c(R0 = 320L, C = 534L, VDB = 745L)
ST <- c("flag", "indet", "noflag")
CHK <- data.table(item = character(), value = character())
ck <- function(item, value) CHK <<- rbind(CHK, data.table(item = item, value = as.character(value)))

# ---------- 模块 M 的逐例结果 ----------
COLS <- c("LOG_ID", "art", "spec_defined", "eng_H", "eng_U", "eng_dur", "eng_gt", "eng_gt_bound", "spec_H", "spec_U", "spec_dur", "spec_gt_bound", "spec_ge_bound",
          "f_spec_5_full_H", "f_spec_5_full_U", "f_spec_5_full_gt_bound", "f_spec_5_full_ge_bound", "f_spec_5_0_H", "f_spec_5_0_U", "f_spec_5_0_gt_bound", "f_spec_5_0_ge_bound")
rc <- function(dir) { x <- fread(file.path(dir, sprintf("M_%s_cases.csv", pop)), select = COLS, colClasses = list(character = "LOG_ID")); setorder(x, LOG_ID); x }
M <- rc(J1); M0 <- rc(REG); stopifnot(identical(M$LOG_ID, M0$LOG_ID))
same <- function(a, b) { if (is.numeric(a) && is.numeric(b)) identical(is.na(a), is.na(b)) && (all(is.na(a)) || max(abs(a - b), na.rm = TRUE) < 1e-9) else identical(as.character(a), as.character(b)) }
UNAFF <- c("art", "spec_defined", "eng_H", "eng_U", "eng_dur", "eng_gt_bound", "spec_H", "spec_U", "spec_dur", "spec_gt_bound", "spec_ge_bound",
           "f_spec_5_full_H", "f_spec_5_full_U", "f_spec_5_full_gt_bound", "f_spec_5_full_ge_bound")
u0 <- vapply(UNAFF, function(v) same(M[[v]], M0[[v]]), TRUE); if (!all(u0)) stop("更正不影响的列与 v3-real-r1 不同：", paste(UNAFF[!u0], collapse = " "))
ck("unaffected_columns_identical_to_v3_real_r1", "TRUE")
ck("cases_where_correction_changed_f_spec_5_0_gt_bound", sum(M$f_spec_5_0_gt_bound != M0$f_spec_5_0_gt_bound, na.rm = TRUE))
it4 <- fread(file.path(J1, sprintf("M_%s_item4.csv", pop)), encoding = "UTF-8")
r4 <- function(rule, sub, b) { r <- it4[规则 == rule & 子集 == sub & 边界 == b]; stopifnot(nrow(r) == 1); c(flag = r$一定标记, indet = r$无法确定, noflag = r$一定不标记, n = r$n) }
dd <- M[spec_defined == TRUE]; stopifnot(nrow(dd) == NCOH[[pop]], nrow(M) == NCOH[[pop]])
for (v in c("spec_gt_bound", "eng_gt_bound")) stopifnot(all(dd[[v]] %in% ST))
ck("cohort_cases", nrow(dd))

# ---------- A：3×3 配对交叉表（动脉线病例） ----------
da <- dd[art == TRUE]; stopifnot(nrow(da) == NART[[pop]])
for (v in c("f_spec_5_full_gt_bound", "f_spec_5_full_ge_bound", "f_spec_5_0_gt_bound", "f_spec_5_0_ge_bound")) stopifnot(all(da[[v]] %in% ST))
xt <- function(a, b) { t <- table(factor(a, ST), factor(b, ST)); data.table(from = rep(ST, 3), to = rep(ST, each = 3), n = as.integer(t)) }
A <- rbind(cbind(boundary = "gt15", xt(da$f_spec_5_full_gt_bound, da$f_spec_5_0_gt_bound)), cbind(boundary = "ge15", xt(da$f_spec_5_full_ge_bound, da$f_spec_5_0_ge_bound)))
A <- A[order(boundary != "gt15", match(from, ST), match(to, ST))]
EXP_A <- list(R0 = c(148, 22, 11, 0, 21, 5, 0, 9, 104), C = c(183, 48, 17, 2, 33, 6, 1, 22, 222), VDB = c(241, 47, 5, 5, 112, 13, 0, 69, 253))   # S11.3 A（行：全分辨率 flag、indet、noflag；列：聚合后同序）
EXP_M <- list(R0 = list(c(181, 26, 113), c(148, 52, 120)), C = list(c(248, 41, 245), c(186, 103, 245)), VDB = list(c(293, 130, 322), c(246, 228, 271)))   # 第 4 项的边际
a1 <- A[boundary == "gt15"]
if (!identical(as.integer(a1$n), as.integer(EXP_A[[pop]]))) stop(sprintf("A 部分 >15 的 9 格与 S11.3 A 不符：%s（应为 %s）", paste(a1$n, collapse = "/"), paste(EXP_A[[pop]], collapse = "/")))
rowm <- a1[, .(n = sum(n)), by = from]$n; colm <- a1[, .(n = sum(n)), by = to][match(ST, to)]$n
m_full <- r4("f_spec_5_full", "动脉线", ">15"); m_agg <- r4("f_spec_5_0", "动脉线", ">15")
if (!identical(as.integer(rowm), as.integer(EXP_M[[pop]][[1]])) || !identical(as.integer(colm), as.integer(EXP_M[[pop]][[2]])) ||
    !identical(as.integer(rowm), as.integer(m_full[ST])) || !identical(as.integer(colm), as.integer(m_agg[ST]))) stop("A 部分 >15 的边际与第 4 项不符")
a2 <- A[boundary == "ge15"]; g_full <- r4("f_spec_5_full", "动脉线", "≥15"); g_agg <- r4("f_spec_5_0", "动脉线", "≥15")
if (!identical(as.integer(a2[, .(n = sum(n)), by = from]$n), as.integer(g_full[ST])) || !identical(as.integer(a2[, .(n = sum(n)), by = to][match(ST, to)]$n), as.integer(g_agg[ST]))) stop("A 部分 ≥15 的边际与第 4 项不符")
ck("A_gt15_cells_equal_S11_3_A", "TRUE"); ck("A_margins_equal_item4", "TRUE")
fwrite(A, of(sprintf("U65_%s_A.csv", pop)))

# ---------- B：覆盖率（纳入标准所用；计划 3.1） ----------
if (pop == "R0") cv <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), select = c("LOG_ID", "case_min", "monitored_min", "n_readings", "coverage"), colClasses = list(character = "LOG_ID"))[LOG_ID %in% dd$LOG_ID]
if (pop == "C") cv <- as.data.table(arrow::read_parquet(file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"), col_select = c("LOG_ID", "case_min", "monitored_min", "n_readings", "coverage")))[LOG_ID %in% dd$LOG_ID]
if (pop == "VDB") {                                                                 # U3b_vitaldb_cohort_r2.R 第 107–115 行的写法，只调用冻结的 bp_metrics
  v <- vdb_main(); T0 <- as.POSIXct("2000-01-01", tz = "UTC")
  win_e <- v$cs[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
  rd_min <- v$rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
  e <- bp_metrics(rd_min[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))], win_e, carry = 15)
  cv <- merge(e[, .(LOG_ID, monitored_min, n_readings)], win_e[, .(LOG_ID, case_min = as.numeric(difftime(win_end, win_start, units = "mins")))], by = "LOG_ID")
  cv[, coverage := monitored_min / case_min]; cv <- cv[LOG_ID %in% dd$LOG_ID]; rm(rd_min, e) }
setorder(cv, LOG_ID)
if (nrow(cv) != NCOH[[pop]] || !setequal(cv$LOG_ID, dd$LOG_ID) || anyNA(cv$coverage)) stop(sprintf("覆盖率的人数与队列人数不符：%d / %d", nrow(cv), NCOH[[pop]]))
if (any(cv$coverage < 0.5) || any(cv$n_readings < 10)) stop(sprintf("有病例的覆盖率 <0.50（%d 例）或读数 <10（%d 例）", sum(cv$coverage < 0.5), sum(cv$n_readings < 10)))
stopifnot(all(cv$coverage <= 1 + 1e-9))
ck("coverage_cases", nrow(cv)); ck("coverage_min", sprintf("%.6f", min(cv$coverage))); ck("coverage_all_ge_0.50", "TRUE")
B <- merge(dd, cv, by = "LOG_ID"); stopifnot(nrow(B) == NCOH[[pop]])
# 计划 3.2：覆盖率与 1 − eng_U / eng_dur
B[, cov_eng := 1 - eng_U / eng_dur]; dc <- abs(B$coverage - B$cov_eng)
ck("coverage_equals_1_minus_engU_over_engdur_cases", sum(dc < TOL)); ck("coverage_minus_engine_max_abs_diff", sprintf("%.9f", max(dc)))
ck("window_equals_eng_dur_cases", sum(abs(B$case_min - B$eng_dur) < TOL)); ck("monitored_equals_engdur_minus_engU_cases", sum(abs(B$monitored_min - (B$eng_dur - B$eng_U)) < TOL))
B[, cov_spec := 1 - spec_U / spec_dur]; stopifnot(!anyNA(B$cov_spec), all(B$cov_spec <= 1 + 1e-9), all(B$cov_spec >= -1e-9))
ck("spec_window_coverage_min", sprintf("%.6f", min(B$cov_spec))); ck("spec_window_coverage_below_0.50_cases", sum(B$cov_spec < 0.5))
SL <- c("[0.50, 0.70)", "[0.70, 0.90)", "[0.90, 1.00]")
strat <- function(x) fifelse(x < 0.5, "<0.50", fifelse(x < 0.7, SL[1], fifelse(x < 0.9, SL[2], SL[3])))
B[, s_cov := strat(coverage)][, s_spec := strat(cov_spec)]
q3 <- function(x) if (length(x)) unname(stats::quantile(x, c(.25, .5, .75))) else rep(NA_real_, 3)   # 显式写 stats::（dev1 人群 C 一次报 could not find function "quantile"，本机 R 的随机环境错误）
srow <- function(x, kind, stratum, subset) { q <- q3(x$spec_U)
  data.table(kind = kind, stratum = stratum, subset = subset, N = nrow(x), spec_flag = sum(x$spec_gt_bound == "flag"), spec_indet = sum(x$spec_gt_bound == "indet"), spec_noflag = sum(x$spec_gt_bound == "noflag"),
             eng_flag = sum(x$eng_gt_bound == "flag"), eng_indet = sum(x$eng_gt_bound == "indet"), eng_noflag = sum(x$eng_gt_bound == "noflag"), specU_q1 = q[1], specU_med = q[2], specU_q3 = q[3]) }
SUBS <- list(all = function(x) x, arterial = function(x) x[art == TRUE], other = function(x) x[art == FALSE])
BT <- rbindlist(c(
  lapply(c(SL, "= 1.00"), function(s) rbindlist(lapply(names(SUBS), function(u) { x <- if (s == "= 1.00") B[abs(coverage - 1) < 1e-9] else B[s_cov == s]; srow(SUBS[[u]](x), "coverage", s, u) }))),
  lapply(c("<0.50", SL, "= 1.00"), function(s) { x <- if (s == "= 1.00") B[abs(cov_spec - 1) < 1e-9] else B[s_spec == s]; srow(x, "spec_window_coverage", s, "all") })))
# 断言：各层 N 之和 = 队列人数；各层三种状态之和 = 该层 N；合计 = 第 4 项（规格组合与引擎组合；全部、动脉线、其他）
stopifnot(all(B$s_cov %in% SL))
SUBL <- c(all = "全部", arterial = "动脉线", other = "其他")
for (u in names(SUBS)) { b <- BT[kind == "coverage" & subset == u & stratum %in% SL]
  if (sum(b$N) != nrow(SUBS[[u]](B))) stop("B 部分各层 N 之和与队列人数不符：", u)
  if (any(b$spec_flag + b$spec_indet + b$spec_noflag != b$N) || any(b$eng_flag + b$eng_indet + b$eng_noflag != b$N)) stop("B 部分各层三种状态之和与该层 N 不符：", u)
  s4 <- r4("规格组合", SUBL[[u]], ">15"); e4 <- r4("引擎组合", SUBL[[u]], ">15")
  if (!identical(as.integer(c(sum(b$spec_flag), sum(b$spec_indet), sum(b$spec_noflag))), as.integer(s4[ST])) ||
      !identical(as.integer(c(sum(b$eng_flag), sum(b$eng_indet), sum(b$eng_noflag))), as.integer(e4[ST]))) stop("B 部分合计与第 4 项不符：", u) }
b <- BT[kind == "spec_window_coverage" & stratum != "= 1.00"]; stopifnot(sum(b$N) == nrow(B), all(b$spec_flag + b$spec_indet + b$spec_noflag == b$N))
ck("B_strata_sums_equal_cohort_and_item4", "TRUE")
fwrite(BT, of(sprintf("U65_%s_B.csv", pop)))

# ---------- C：三组的基线特征（协变量用生成 Table 1 的读取函数，只取协变量列） ----------
EN8 <- c(结直肠 = "Colorectal", 上消化道 = "Upper gastrointestinal", 肝胆胰 = "Hepatopancreatobiliary", 膀胱切除 = "Cystectomy", 肾或肾输尿管切除 = "Nephrectomy or nephroureterectomy",
         前列腺切除 = "Prostatectomy", 子宫切除 = "Hysterectomy", `廓清/减灭/HIPEC` = "Exenteration, cytoreduction or HIPEC")
EN_R0 <- c(结直肠 = "Colorectal", 胰腺 = "Pancreatic", 胃 = "Gastric", 食管 = "Esophageal", 肝胆 = "Hepatobiliary")
EN_V <- c(结直肠 = "Colorectal", 胃 = "Gastric", 胰腺 = "Pancreatic")
if (pop == "C") { X <- load_C(); X[, `:=`(dur = exp(log_dur), proc = unname(EN8[as.character(g8)]))]; rdr <- m_readings_mover(copy(raw_C(X$LOG_ID))); it <- info_times(X$LOG_ID)
  tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); fl <- TRUE; PROC_L <- unname(EN8) }
if (pop == "R0") { X <- r0_ids(); X[, `:=`(dur = case_min, proc = unname(EN_R0[as.character(proc)]))]; rdr <- m_readings_mover(copy(raw_R0(X$LOG_ID))); it <- info_times(X$LOG_ID)
  tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); fl <- TRUE; PROC_L <- unname(EN_R0) }
if (pop == "VDB") { cvv <- vitaldb_covariates(fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb"),
                               na.strings = NA_STRINGS)[caseid %in% v$ids$caseid])
  X <- merge(v$ids[, .(caseid, grp)], cvv, by = "caseid", all.x = TRUE); X[, `:=`(LOG_ID = as.character(caseid), age = age_num, dur = dur_min, proc = unname(EN_V[as.character(grp)]))]
  rdr <- m_readings_vitaldb(v$rd); tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend); fl <- FALSE; PROC_L <- unname(EN_V) }
stopifnot(nrow(X) == NCOH[[pop]], setequal(X$LOG_ID, dd$LOG_ID), !anyNA(X$proc))
# 规格时间窗内的有效读数个数：冻结 m_points 的行数（两个来源各自在同一时刻只计一个）；同时核对规格时间窗长度与模块 M 的 spec_dur 相同
W <- m_windows(rdr, tm); win <- m_win(W, "spec"); stopifnot(setequal(win$LOG_ID, dd$LOG_ID))
kw <- merge(win[, .(LOG_ID, len = (we - ws) / 60)], dd[, .(LOG_ID, spec_dur)], by = "LOG_ID"); stopifnot(nrow(kw) == NCOH[[pop]])
if (max(abs(kw$len - kw$spec_dur)) >= TOL) stop("规格时间窗长度与模块 M 的 spec_dur 不同")
ck("spec_window_length_equals_spec_dur", "TRUE")
P <- m_points(rdr, win, fl)$p; nv <- P[, .(n_valid = .N), by = LOG_ID]; rm(P, rdr, W)
XC <- intersect(c("LOG_ID", "age", "female", "asa3", "proc", "mis", "dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia"), names(X))   # 只取 Table 1 的协变量列（动脉线、引擎分钟取自模块 M，同 Table 1）
G <- Reduce(function(a, b) merge(a, b, by = "LOG_ID", all.x = TRUE), list(dd[, .(LOG_ID, art, eng_H, eng_gt, spec_H, spec_U, spec_dur, grp3 = spec_gt_bound)], X[, ..XC], cv[, .(LOG_ID, coverage)], nv))
G[is.na(n_valid), n_valid := 0L]; stopifnot(nrow(G) == NCOH[[pop]])
s4 <- r4("规格组合", "全部", ">15"); ng <- G[, .N, by = grp3][match(ST, grp3)]$N
if (!identical(as.integer(ng), as.integer(s4[ST]))) stop("C 部分三组人数与第 4 项不符")
ck("C_group_sizes_equal_item4", paste(ng, collapse = "/"))
GRP <- function(g) G[grp3 == g]
cont <- function(var, lab) rbindlist(lapply(ST, function(g) { x0 <- GRP(g)[[var]]; x <- as.numeric(x0[!is.na(x0)]); q <- q3(x)
  data.table(variable = lab, level = "", type = "continuous", group = g, n_group = length(x0), n_nonmiss = length(x), count = NA_integer_, p = NA_real_,
             median = q[2], q1 = q[1], q3 = q[3], mean = if (length(x)) mean(x) else NA_real_, sd = if (length(x) > 1) sd(x) else NA_real_) }))
binv <- function(var, lab, level = "", f = function(z) z == 1) rbindlist(lapply(ST, function(g) { x0 <- GRP(g)[[var]]; ok <- !is.na(x0); k <- sum(f(x0[ok]))
  data.table(variable = lab, level = level, type = "binary", group = g, n_group = length(x0), n_nonmiss = sum(ok), count = as.integer(k), p = if (sum(ok)) k / sum(ok) else NA_real_,
             median = NA_real_, q1 = NA_real_, q3 = NA_real_, mean = NA_real_, sd = NA_real_) }))
CT <- rbindlist(c(list(
  cont("age", "Age, yr"), binv("female", "Sex", "Female"), binv("female", "Sex", "Male", function(z) z == 0)),
  lapply(c("1-2", "3", "4-5"), function(l) binv("asa3", "ASA physical status", sub("-", "–", l, fixed = TRUE), function(z) as.character(z) == l)),
  lapply(PROC_L, function(l) binv("proc", "Procedure group", l, function(z) z == l)),
  list(binv("mis", "Minimally invasive approach"), cont("dur", "Case duration, min"), binv("art", "Arterial line", "", function(z) z %in% TRUE),
       cont("eng_H", "Cumulative minutes with MAP <65 mmHg (engine)"), binv("eng_gt", "More than 15 minutes with MAP <65 mmHg (engine)", "", function(z) z %in% TRUE)),
  if (pop != "VDB") list(binv("dx_htn", "Hypertension"), binv("dx_dm", "Diabetes"), binv("dx_ckd", "Chronic kidney disease"), binv("dx_anemia", "Anemia")) else list(),
  list(cont("spec_dur", "Specification window length, min"), cont("n_valid", "Valid readings in the specification window, n"),
       cont("spec_H", "Minutes with MAP <65 mmHg under the specification approximation (H)"), cont("spec_U", "Uncovered minutes under the specification approximation (U)"),
       cont("coverage", "Coverage (eligibility definition)"))))
fwrite(CT, of(sprintf("U65_%s_C.csv", pop)))
fwrite(CHK, of(sprintf("U65_%s_checks.csv", pop)))
writeLines("done", of(paste0(".done_", pop))); message("U65 ", pop, ": all implementation checks passed")
