# ============================================================
# C0b r3（2026-10-21 17:40 作者指令）：登记前的人群与协变量定稿（不含结局）。写法与 R/UC0b2_exposure.R 相同（复制；r1、r2 的脚本与输出都不改）
#   人群：R/UC0b3_lib.R::uc0b3_candidates（前列腺切除 r3 规则）；r3 候选必须是 r2 候选的子集，血压行沿用 uc0b_bp_parts + uc0b2_bp_parts（不重提）
#   新增三列：g8（8 组术式）、neo_any3（修订后的任何恶性肿瘤）、in_n4（病人是否在 N4 人群中出现过；N5 人群是其子集）与 n4_half
#     N4 的对照表 C:/mover/N1_timing_feasibility/local/N4_split.csv（MRN → 半数）与 N4_base.rds 只在本机读取，不进任何 git
# 规则同 C0b：只算暴露和协变量，不读、不算、不连接任何结局；没有读取 DISCH_DISP、LOS、HOSP_DISCH_TIME
# 输出：derived_local/C0b3_confirm_exposure.parquet、C0b3_confirm_ids.csv、C0b3_confirm_episodes.parquet、uc0b3_candidate_ids.csv；output_safe/C0b_exposure_r3.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/UC0_lib.R"); source("R/UC0b_lib.R")
source("R/UC0b2_lib.R"); source("R/UC0b3_lib.R")
suppressPackageStartupMessages(library(arrow))
say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
must <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) stop("步骤重试 3 次仍失败：", r$msg); r }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fn <- function(n) vapply(n, function(x) if (is.na(x)) "NA" else if (x == 0) "0" else fmt_n(x), "")      # 作者指令：0 直接写 0，<11 只用于 1–10
np <- function(x, n) ifelse(x == 0, "0", ifelse(x < MIN_CELL, "<11", ifelse(n - x > 0 & n - x < MIN_CELL, "隐藏", sprintf("%s (%.1f%%)", fn(x), 100 * x / n))))
qd <- function(x, d = 1) { x <- x[!is.na(x)]; if (length(x) < MIN_CELL) return("—"); q <- quantile(x, c(.5, .25, .75, .9), names = FALSE)
  sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f); P90 %.", d, "f"), q[1], q[2], q[3], q[4]) }
segs3 <- function(x) data.table(s1 = pmin(x, 15), s2 = pmin(pmax(x - 15, 0), 15), s3 = pmax(x - 30, 0))
PROC8 <- c("结直肠", "胰腺", "胃", "食管", "肝胆", "泌尿", "妇科", "其他")
N4_LOCAL <- "C:/mover/N1_timing_feasibility/local"

# ---------- 数据 ----------
r0 <- pop_R0(FALSE)
cand_r0 <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
r0_mrns <- unique(cand_r0[LOG_ID %in% r0$LOG_ID]$MRN); stopifnot(length(r0_mrns) == 730)
cc <- must(uc0b3_candidates, r0_mrns)
ids_r2c <- fread(file.path(LOCAL_DIR, "uc0b2_candidate_ids.csv"), colClasses = "character")$LOG_ID
stopifnot(all(cc$d$LOG_ID %in% ids_r2c))                                           # r3 候选是 r2 候选的子集：血压行不需重提
fwrite(cc$d[, .(LOG_ID, MRN)], file.path(LOCAL_DIR, "uc0b3_candidate_ids.csv"))
ids_r1 <- fread(file.path(LOCAL_DIR, "uc0b_candidate_ids.csv"), colClasses = "character")$LOG_ID
rd_parts <- function(dir) rbindlist(lapply(list.files(file.path(LOCAL_DIR, dir), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)
stopifnot(length(list.files(file.path(LOCAL_DIR, "uc0b_bp_parts"), "\\.parquet$")) == 19, length(list.files(file.path(LOCAL_DIR, "uc0b2_bp_parts"), "\\.parquet$")) == 19)
say("读取血压行"); raw <- must(function() rbind(rd_parts("uc0b_bp_parts"), rd_parts("uc0b2_bp_parts")[!LOG_ID %in% ids_r1], fill = TRUE)); bp <- must(prep_bp_rows, raw); rm(raw); invisible(gc())

# ---------- 1. R0 核对 ----------
say("R0 核对")
infoR <- uc0_windows(unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% cand_r0$LOG_ID])
eR <- must(bp_metrics, bp[LOG_ID %in% cand_r0$LOG_ID], infoR[, .(LOG_ID, win_start, win_end)], 15)
eR <- merge(infoR[, .(LOG_ID, case_min)], eR, by = "LOG_ID", all.x = TRUE)
eR[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]
ex03 <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))[, adequate := as.logical(adequate) %in% TRUE]
cmp <- merge(ex03, eR, by = "LOG_ID", suffixes = c("_03", "_c0"))
same_adeq <- identical(cmp$adequate_03, cmp$adequate_c0); same_src <- identical(cmp[!is.na(n_readings_03)]$bp_source_03, cmp[!is.na(n_readings_03)]$bp_source_c0)
h1R <- merge(r0[, .(LOG_ID, H1)], eR[, .(LOG_ID, mb = min_below)], by = "LOG_ID"); d730 <- max(abs(h1R$H1 - h1R$mb))
stopifnot(nrow(cmp) == nrow(cand_r0), nrow(h1R) == 730)
if (!(d730 == 0 && same_adeq)) stop("C0b r3 的暴露代码在 R0 上没有逐台重现：730 台累计分钟最大差 ", d730, "；合格标记一致 ", same_adeq)
# 作者指令第 2 节第 4 项：R0「有动脉监测」（bp_source，03 的规则：时间窗内有创读数 ≥10 才以有创为数据源）与 M_prep_coverage.md「时间窗内有任何有创 MAP」（≥1 条）的差别
na <- merge(bp[LOG_ID %in% r0$LOG_ID & map >= 20 & map <= 200, .(LOG_ID, t, source)], infoR[, .(LOG_ID, win_start, win_end)], by = "LOG_ID")[t >= win_start & t <= win_end, .(n_art = sum(source == "有创动脉")), by = LOG_ID]
art_any <- sum(na$n_art >= 1); art_10 <- sum(na$n_art >= 10); art_1_9 <- sum(na$n_art >= 1 & na$n_art < 10)

# ---------- 2. 扩大确认人群（r3） ----------
say("扩大确认人群 r3")
d <- uc0_windows(copy(cc$d))
e <- must(bp_metrics, bp[LOG_ID %in% d$LOG_ID], d[, .(LOG_ID, win_start, win_end)], 15)
d <- merge(d, e, by = "LOG_ID", all.x = TRUE)
d[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]
flow <- cc$flow
st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
d <- st(d[adequate == TRUE], "术中血压数据合格（读数 ≥10 且覆盖 ≥50% 手术时长；03）")
d <- must(uc0_covariates, d); d <- must(uc0b_any_malignancy, d); d <- must(uc0b3_any_malignancy, d)
d <- st(d[dx_esrd == 0], "无透析／终末期肾病诊断（04）")
setorder(d, MRN, in_or); d <- st(d[, .SD[1], by = MRN], "每名患者保留首次符合条件的手术（扩大确认人群 r3）")
d[, proc := factor(proc_group, levels = PROC8)]
d[, `:=`(H1 = min_below, H5 = min_below55, auc65 = auc, twa65 = twa, art = as.integer(bp_source == "有创动脉"), log_dur = log(case_min))]
d[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]
ivC <- must(bp_intervals, bp[LOG_ID %in% d$LOG_ID], d[, .(LOG_ID, win_start, win_end)]); epC <- episodes_of(ivC)
d_ep <- max(abs(capped_minutes(epC, d$LOG_ID) - d$H1)); stopifnot(d_ep < 1e-9)
ed <- rbind(rd_parts("uc0b_ed_parts"), rd_parts("uc0b2_ed_parts"), fill = TRUE)[LOG_ID %in% d$LOG_ID]; ed[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
ed <- merge(unique(ed), d[, .(LOG_ID, in_or)], by = "LOG_ID")[!is.na(t) & !is.na(in_or) & t >= in_or - 86400 & t < in_or]
d[, `:=`(D1 = as.integer(LOG_ID %in% ed$LOG_ID), adm2or = as.numeric(difftime(in_or, adm, units = "hours")))]
d[, D3 := as.integer(PATIENT_CLASS_NM %in% "Inpatient Admission" & !is.na(adm2or) & adm2or >= 0 & adm2or <= 24)]
d[, nonelective := as.integer(D1 == 1 | D3 == 1)]
d[, pnU := toupper(PRIMARY_PROCEDURE_NM)][, g8 := uc0b3_group8(pnU, proc_group, big)]
stopifnot(!any(d$g8 == "未归入"))
# N4／N5 人群中出现过（只读本机的对照表；N5 人群 = N4 封存半数中 D 级、有时段的手术）
spl <- fread(file.path(N4_LOCAL, "N4_split.csv"), colClasses = "character", encoding = "UTF-8"); stopifnot(identical(names(spl), c("MRN", "half")))
n4b <- as.data.table(readRDS(file.path(N4_LOCAL, "N4_base.rds")))
n5_mrn <- unique(n4b[half == "封存" & cls == "D 择期" & !is.na(sd)]$MRN)
d[, `:=`(in_n4 = as.integer(MRN %in% spl$MRN), n4_half = spl$half[match(MRN, spl$MRN)], in_n5 = as.integer(MRN %in% n5_mrn))]
rm(n4b)
keep <- c("LOG_ID", "big", "proc_group", "proc", "g8", "case_min", "n_readings", "monitored_min", "coverage", "bp_source", "art", "H1", "seg_0_15", "seg_15_30", "seg_gt30",
          "H5", "auc65", "twa65", "map_median", "age", "female", "asa", "asa3", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_hf", "dx_anemia",
          "neo_visit", "neo_patient", "neo_r0", "neo_any_visit", "neo_any", "neo_any3_visit", "neo_any3", "D1", "D3", "nonelective", "in_n4", "n4_half", "in_n5")
write_parquet(as.data.frame(d[, ..keep]), file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"))
fwrite(d[, .(LOG_ID, MRN)], file.path(LOCAL_DIR, "C0b3_confirm_ids.csv"))
write_parquet(as.data.frame(epC[LOG_ID %in% d$LOG_ID]), file.path(LOCAL_DIR, "C0b3_confirm_episodes.parquet"))

# ---------- 3. 与 r2 对照 ----------
say("与 r2 对照")
r2 <- fread(file.path(LOCAL_DIR, "C0b2_confirm_ids.csv"), colClasses = "character"); r2x <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0b2_confirm_exposure.parquet")))
r2x <- merge(r2x, r2, by = "LOG_ID")
gone <- r2x[!MRN %in% d$MRN]; newp <- d[!MRN %in% r2$MRN]
both <- merge(r2x[, .(MRN, LOG_ID2 = LOG_ID, H1_2 = H1)], d[, .(MRN, LOG_ID, H1)], by = "MRN")
cand_gone <- setdiff(ids_r2c, cc$d$LOG_ID)
infoN <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "PRIMARY_PROCEDURE_NM"), colClasses = "character", showProgress = FALSE), by = "LOG_ID")
gone_nm <- infoN[LOG_ID %in% gone$LOG_ID, .N, by = .(手术名称 = PRIMARY_PROCEDURE_NM)][order(-N)]
cgone_nm <- infoN[LOG_ID %in% cand_gone, .N, by = .(手术名称 = PRIMARY_PROCEDURE_NM)][order(-N)]
cmp_r2 <- data.table(项目 = c("r2 人群（台）", "r3 人群（台）", "r2 中有、r3 中没有的病人", "r3 中有、r2 中没有的病人", "两者都有的病人", "其中首台改变（不同 LOG_ID）",
                            "两者都有且首台相同者累计 MAP<65 分钟逐台最大差", "r2 候选中、r3 候选中没有的手术（候选阶段）"),
                     结果 = c(fn(nrow(r2)), fn(nrow(d)), fn(nrow(gone)), fn(nrow(newp)), fn(nrow(both)), fn(sum(both$LOG_ID != both$LOG_ID2)),
                            sprintf("%.1e", if (any(both$LOG_ID == both$LOG_ID2)) max(abs(both[LOG_ID == LOG_ID2]$H1 - both[LOG_ID == LOG_ID2]$H1_2)) else 0), fn(length(cand_gone))))
# 恶性肿瘤：r2 定义（neo_any）与 r3 定义（neo_any3）
neo_tab <- data.table(项目 = c("任何恶性肿瘤：r2 定义", "任何恶性肿瘤：r3 定义（排除词加 hypertens、increased cancer syndrome）", "r2 定义为是、r3 定义为否的台数", "r2 定义为否、r3 定义为是的台数"),
                      结果 = c(np(sum(d$neo_any), nrow(d)), np(sum(d$neo_any3), nrow(d)), fn(sum(d$neo_any == 1 & d$neo_any3 == 0)), fn(sum(d$neo_any == 0 & d$neo_any3 == 1))))
n8 <- vapply(G8, function(k) sum(d$g8 == k), 0)
ov <- data.table(项目 = c("在 N4 人群中出现过的病人（= 台数，每人一台）", "　在 N4 探索半数", "　在 N4 封存半数", "　　其中在 N5 人群中（封存半数 D 级择期、有时段）", "不在 N4 人群中"),
                 台数 = c(fn(sum(d$in_n4)), fn(sum(d$n4_half %in% "探索")), fn(sum(d$n4_half %in% "封存")), fn(sum(d$in_n5)), fn(sum(d$in_n4 == 0))))

# ---------- 报告 ----------
say("报告")
C0 <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0_confirm_exposure.parquet")))
ex_r0 <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "bp_source", "twa65", "monitored_min"), colClasses = list(character = "LOG_ID"))
R <- merge(r0, ex_r0, by = "LOG_ID"); R[, `:=`(art = as.integer(bp_source == "有创动脉"), auc65 = H4, case_min = exp(log_dur))]
P3 <- list(d, r2x, C0, R); N3 <- vapply(P3, nrow, 0L)
row3 <- function(lab, f) { v <- vapply(seq_along(P3), function(i) f(P3[[i]], N3[i]), ""); data.table(项目 = lab, a = v[1], b = v[2], c = v[3], e = v[4]) }
gtk <- function(k) function(x, n) np(sum(x$H1 > k), n)
dist <- rbind(row3("累计 MAP<65 分钟：中位数 (IQR); P90", function(x, n) qd(x$H1)), row3("MAP<65 > 0 分钟", function(x, n) np(sum(x$H1 > 0), n)),
  row3("> 15 分钟", gtk(15)), row3("> 30 分钟", gtk(30)), row3("> 60 分钟", gtk(60)),
  row3("MAP<55 分钟", function(x, n) qd(x$H5)), row3("TWA65（mmHg）", function(x, n) qd(x$twa65, 2)), row3("AUC65（mmHg·min）", function(x, n) qd(x$auc65, 0)),
  row3("监测分钟数", function(x, n) qd(x$monitored_min, 0)), row3("手术时长（分钟）", function(x, n) qd(x$case_min, 0)), row3("有动脉监测", function(x, n) np(sum(x$art), n)))
setnames(dist, c("a", "b", "c", "e"), c(sprintf("C0b r3（n = %s）", fmt_n(N3[1])), sprintf("C0b r2（n = %s）", fmt_n(N3[2])), sprintf("C0（n = %s）", fmt_n(N3[3])), "R0（n = 730）"))
nC <- nrow(d)
mcov <- c(age = "年龄", female = "性别", asa3 = "ASA 三类（ASA 6 设为缺失）", g8 = "术式（8 组）", mis = "入路", log_dur = "log 手术时长", dx_htn = "高血压", dx_dm = "糖尿病",
          dx_ckd = "慢性肾病", dx_anemia = "贫血（诊断）", neo_any3 = "任何恶性肿瘤诊断（r3）", nonelective = "择期与否", in_n4 = "是否在 N4／N5 人群中出现过")
miss <- data.table(变量 = unname(mcov), 缺失 = vapply(names(mcov), function(v) np(sum(is.na(d[[v]])), nC), ""))
names_tab <- d[, .N, by = .(八组 = g8, 手术名称 = PRIMARY_PROCEDURE_NM)][order(match(八组, G8), -N)][, .(八组, 手术名称, 台数 = fn(N))]
out <- c("# C0b r3：登记前的人群与协变量定稿（不含结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/UC0b3_exposure.R`（人群与定义：`R/UC0b3_lib.R`；血压行沿用 r1、r2 的提取）。r1、r2 的脚本与输出不改，本文件为 r3。"), "",
  "- 规则同 C0b：只算暴露和协变量，不读、不算、不连接任何结局；没有读取 DISCH_DISP、LOS、HOSP_DISCH_TIME。计数 1–10 显示为 <11，0 直接写 0。",
  "- 相对 r2 的改动（作者授权 Claude 决定，2026-10-21 17:40）：",
  "  1. 前列腺切除：名称含 PROSTATECTOMY，且不含 TRANSURETHRAL、SIMPLE；名称含 SUPRAPUBIC 而不含 RADICAL 的也排除（次全／单纯切除）。",
  "  2. 「任何恶性肿瘤」的排除词加 hypertens、increased cancer syndrome。",
  "  3. 术式固定为 8 组：结直肠、上消化道、肝胆胰、膀胱切除、肾或肾输尿管切除、前列腺切除、子宫切除、廓清/减灭/HIPEC。不再按台数合并。",
  "  4. 34 名重叠病人留在确认人群中；确认方案中事先写明排除 N4／N5 人群中出现过的病人、重做 CH1–CH3b 的敏感性分析。",
  "- 新增三列（只在 derived_local/C0b3_confirm_exposure.parquet）：g8、neo_any3、in_n4（另有 n4_half、in_n5）。N4 的对照表只在本机读取，不进任何 git。", "",
  "## 1. 核对：同一段代码在 R0 上重算", "",
  sprintf("R0 队列 730 台的累计 MAP<65 分钟逐台最大差 **%s**；R0 候选 %s 台的血压合格标记%s，数据源%s。发作列表：各发作之和与累计分钟逐台最大差 %.1e。",
          format(d730), fmt_n(nrow(cmp)), if (same_adeq) "逐台相同" else "**不相同**", if (same_src) "逐台相同" else "**不相同**", d_ep), "",
  "## 2. 人群流程（r3）", "", mdt(flow[, .(步骤, 手术数 = fn(手术数), 患者数 = fn(患者数))]), "",
  "## 3. 与 r2 对照", "", mdt(cmp_r2), "",
  "**r2 中有、r3 中没有的病人的手术名称**", "", if (nrow(gone_nm)) mdt(gone_nm[, .(手术名称, 台数 = fn(N))]) else "（没有）", "",
  "**r2 候选中、r3 候选中没有的手术名称（候选阶段，经排除前）**", "", if (nrow(cgone_nm)) mdt(cgone_nm[, .(手术名称, 台数 = fn(N))]) else "（没有）", "",
  "- 更正 r2 报告：`C0b_exposure_r2.md` 第 3 节「r1 病人在 r2 中不在」显示为 <11，实际为 0（r1 的 1,657 名病人全部在 r2 中）。r2 文件按规则不改，在此更正。", "",
  "## 4. 术式 8 组的台数", "", mdt(data.table(组 = G8, 台数 = fn(n8))), "",
  "## 5. 「任何恶性肿瘤」", "", mdt(neo_tab), "",
  "## 6. 在 N4／N5 人群中出现过的病人（结局只在时段汇总中用过，从未与低血压暴露连接）", "", mdt(ov), "",
  "## 7. 暴露分布：C0b r3、r2、C0 与 R0 并列", "", mdt(dist), "",
  sprintf("- R0 有动脉监测台数的说明：本表与 r2 报告的「有动脉监测」用 03 的数据源规则（时间窗内有创读数 ≥10 条才以有创为数据源），为 %s 台；`M_prep_coverage.md` 的「时间窗内有任何有创 MAP」只要 ≥1 条，为 %s 台；两者之差（时间窗内有创读数 1–9 条的手术）为 %s 台。",
          fn(art_10), fn(art_any), fn(art_1_9)), "",
  "## 8. 协变量缺失（r3）", "", mdt(miss), "", "合并症按 04 的写法「无记录 = 无」，因此不会缺失。", "",
  sprintf("## 9. 手术名称（供审核；共 %d 个名称）", uniqueN(d$PRIMARY_PROCEDURE_NM)), "", mdt(names_tab))
writeLines(out, file.path(OUT_DIR, "C0b_exposure_r3.md"), useBytes = TRUE)
say("完成：output_safe/C0b_exposure_r3.md")
