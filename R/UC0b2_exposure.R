# ============================================================
# C0b r2（2026-10-21 16:30 作者指令第 2 节）：扩大确认人群的暴露计算（不含结局）。写法与 R/UC0b_exposure.R 相同（复制，r1 文件与输出都不改），
#   人群改用 R/UC0b2_lib.R::uc0b2_candidates（前列腺切除新规则）；血压行 = r1 的 uc0b_bp_parts（r1 候选与 R0 候选）+ r2 新增候选的 uc0b2_bp_parts
# 规则同 C0／C0b：只算暴露，不读、不算、不连接任何结局；没有读取 DISCH_DISP、LOS、HOSP_DISCH_TIME
# 步骤：1 R0 逐台核对（730 台累计 MAP<65 分钟最大差须为 0）；2 人群与暴露（同 r1）；3 与 r1 对照（新增病人、每人首台是否改变）；
#       4 作者指令第 2 节第 1、3、4 项：新增前列腺切除的名称与台数、「任何恶性肿瘤」命中最多的 40 个诊断名称、9 组术式台数与 <30 台合并
# 输出：derived_local/C0b2_confirm_exposure.parquet、C0b2_confirm_ids.csv、C0b2_confirm_episodes.parquet；output_safe/C0b_exposure_r2.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/UC0_lib.R"); source("R/UC0b_lib.R"); source("R/UC0b2_lib.R")
suppressPackageStartupMessages(library(arrow))
say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
must <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) stop("步骤重试 3 次仍失败：", r$msg); r }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fn <- function(n) vapply(n, fmt_n, "")
np <- function(x, n) ifelse(x < MIN_CELL, "<11", ifelse(n - x < MIN_CELL, "隐藏", sprintf("%s (%.1f%%)", fn(x), 100 * x / n)))
qd <- function(x, d = 1) { x <- x[!is.na(x)]; if (length(x) < MIN_CELL) return("—"); q <- quantile(x, c(.5, .25, .75, .9), names = FALSE)
  sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f); P90 %.", d, "f"), q[1], q[2], q[3], q[4]) }
segs3 <- function(x) data.table(s1 = pmin(x, 15), s2 = pmin(pmax(x - 15, 0), 15), s3 = pmax(x - 30, 0))
PROC8 <- c("结直肠", "胰腺", "胃", "食管", "肝胆", "泌尿", "妇科", "其他")

# ---------- 数据 ----------
r0 <- pop_R0(FALSE)
cand_r0 <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
r0_mrns <- unique(cand_r0[LOG_ID %in% r0$LOG_ID]$MRN); stopifnot(length(r0_mrns) == 730)
cc <- must(uc0b2_candidates, r0_mrns)
stopifnot(setequal(fread(file.path(LOCAL_DIR, "uc0b2_candidate_ids.csv"), colClasses = "character")$LOG_ID, cc$d$LOG_ID), file.exists(file.path(LOCAL_DIR, "uc0b2_extract_done_1.flag")))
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
if (!(d730 == 0 && same_adeq)) stop("C0b r2 的暴露代码在 R0 上没有逐台重现：730 台累计分钟最大差 ", d730, "；合格标记一致 ", same_adeq)

# ---------- 2. 扩大确认人群（r2） ----------
say("扩大确认人群 r2")
d <- uc0_windows(copy(cc$d))
e <- must(bp_metrics, bp[LOG_ID %in% d$LOG_ID], d[, .(LOG_ID, win_start, win_end)], 15)
d <- merge(d, e, by = "LOG_ID", all.x = TRUE)
d[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]
flow <- cc$flow
st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
d <- st(d[adequate == TRUE], "术中血压数据合格（读数 ≥10 且覆盖 ≥50% 手术时长；03）")
d <- must(uc0_covariates, d); d <- must(uc0b_any_malignancy, d)
d <- st(d[dx_esrd == 0], "无透析／终末期肾病诊断（04）")
setorder(d, MRN, in_or); d <- st(d[, .SD[1], by = MRN], "每名患者保留首次符合条件的手术（扩大确认人群 r2）")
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
d[, `:=`(pnU = toupper(PRIMARY_PROCEDURE_NM))][, g9 := uc0b2_group9(pnU, proc_group, big)]
keep <- c("LOG_ID", "big", "proc_group", "proc", "g9", "case_min", "n_readings", "monitored_min", "coverage", "bp_source", "art", "H1", "seg_0_15", "seg_15_30", "seg_gt30",
          "H5", "auc65", "twa65", "map_median", "age", "female", "asa", "asa3", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_hf", "dx_anemia",
          "neo_visit", "neo_patient", "neo_r0", "neo_any_visit", "neo_any", "D1", "D3", "nonelective")
write_parquet(as.data.frame(d[, ..keep]), file.path(LOCAL_DIR, "C0b2_confirm_exposure.parquet"))
fwrite(d[, .(LOG_ID, MRN)], file.path(LOCAL_DIR, "C0b2_confirm_ids.csv"))
write_parquet(as.data.frame(epC[LOG_ID %in% d$LOG_ID]), file.path(LOCAL_DIR, "C0b2_confirm_episodes.parquet"))

# ---------- 3. 与 r1 对照 ----------
say("与 r1 对照")
r1 <- fread(file.path(LOCAL_DIR, "C0b_confirm_ids.csv"), colClasses = "character"); r1x <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0b_confirm_exposure.parquet")))
same_pat <- merge(r1, d[, .(MRN, LOG_ID2 = LOG_ID, H1_2 = H1)], by = "MRN")
r1keep <- merge(same_pat, r1x[, .(LOG_ID, H1_1 = H1)], by = "LOG_ID")
cmp_r1 <- data.table(项目 = c("r1 人群（台）", "r2 人群（台）", "r2 中的新病人（r1 没有的 MRN）", "r1 病人在 r2 中仍在", "其中首台不变（同一 LOG_ID）", "其中首台不变者累计 MAP<65 分钟逐台最大差", "r1 病人在 r2 中不在"),
                     结果 = c(fn(nrow(r1)), fn(nrow(d)), fn(sum(!d$MRN %in% r1$MRN)), fn(nrow(same_pat)), fn(sum(r1keep$LOG_ID == r1keep$LOG_ID2)),
                            sprintf("%.1e", if (any(r1keep$LOG_ID == r1keep$LOG_ID2)) max(abs(r1keep[LOG_ID == LOG_ID2]$H1_1 - r1keep[LOG_ID == LOG_ID2]$H1_2)) else 0), fn(sum(!r1$MRN %in% d$MRN))))

# ---------- 4. 作者指令第 2 节第 1、3、4 项 ----------
P_all <- toupper(cc$info$PRIMARY_PROCEDURE_NM)
newrule <- cc$info[uc0b2_prostatectomy(P_all) & !(grepl(UC0B_W("PROSTATECTOMY"), P_all, perl = TRUE) & grepl(UC0B_W("RADICAL"), P_all, perl = TRUE))]
new_nm <- rbindlist(list(
  newrule[, .(全库台数 = .N), by = .(手术名称 = PRIMARY_PROCEDURE_NM)],
  cc$d[!LOG_ID %in% ids_r1, .(候选台数 = .N), by = .(手术名称 = PRIMARY_PROCEDURE_NM)],
  d[!LOG_ID %in% r1$LOG_ID & big == "泌尿" & uc0b2_prostatectomy(pnU), .(最终人群台数 = .N), by = .(手术名称 = PRIMARY_PROCEDURE_NM)]), fill = TRUE)
new_nm <- new_nm[, lapply(.SD, function(v) sum(v, na.rm = TRUE)), by = 手术名称][order(-全库台数)]
excl_nm <- cc$info[grepl(UC0B_W("PROSTATECTOMY"), P_all, perl = TRUE) & !uc0b2_prostatectomy(P_all), .N, by = .(手术名称 = PRIMARY_PROCEDURE_NM)][order(-N)]
# 诊断名称：与 uc0b_any_malignancy 相同的命中规则与范围（本次就诊 LOG_ID、病人任何就诊或既往诊断 MRN）；病人层面的记录按 MRN 对应到该病人在 r2 人群中的手术
dx_v <- uc0_read_dx("patient_visit")[log_id %in% d$LOG_ID | mrn %in% d$MRN]; dx_h <- uc0_read_dx("patient_history")[mrn %in% d$MRN]
hit <- function(x) (grepl(UC0B_ANY_ICD, x$code) | grepl(UC0B_ANY_NAME, x$nm)) & !grepl(UC0B_ANY_EXCL, x$nm)
v <- dx_v[hit(dx_v)]; h <- dx_h[hit(dx_h)]
mm <- unique(rbind(merge(v[, .(LOG_ID = log_id, nm)], d[, .(LOG_ID)], by = "LOG_ID"),
                   merge(rbind(v[, .(MRN = mrn, nm)], h[, .(MRN = mrn, nm)]), d[, .(MRN, LOG_ID)], by = "MRN", allow.cartesian = TRUE)[, .(LOG_ID, nm)]))
stopifnot(setequal(unique(mm$LOG_ID), d[neo_any == 1]$LOG_ID))                  # 与 neo_any 的范围一致
top40 <- mm[, .(台数 = uniqueN(LOG_ID)), by = .(诊断名称 = nm)][order(-台数)][1:min(40, .N)]
susp <- mm[grepl("hypertens|hyperthermia|otitis|neuroleptic|syndrome", nm), .(台数 = uniqueN(LOG_ID)), by = .(诊断名称 = nm)][order(-台数)]
n9 <- vapply(G9, function(k) sum(d$g9 == k), 0); names(n9) <- G9
mg <- uc0b2_merge_small(n9)

# ---------- 报告 ----------
say("报告")
C0 <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0_confirm_exposure.parquet")))
ex_r0 <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "bp_source", "twa65", "monitored_min"), colClasses = list(character = "LOG_ID"))
R <- merge(r0, ex_r0, by = "LOG_ID"); R[, `:=`(art = as.integer(bp_source == "有创动脉"), auc65 = H4, case_min = exp(log_dur))]
R[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]; C0[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]
r1x[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]
P3 <- list(d, r1x, C0, R); N3 <- vapply(P3, nrow, 0L)
row3 <- function(lab, f) { v <- vapply(seq_along(P3), function(i) f(P3[[i]], N3[i]), ""); data.table(项目 = lab, a = v[1], b = v[2], c = v[3], e = v[4]) }
gtk <- function(k) function(x, n) np(sum(x$H1 > k), n)
dist <- rbind(row3("累计 MAP<65 分钟：中位数 (IQR); P90", function(x, n) qd(x$H1)), row3("MAP<65 > 0 分钟", function(x, n) np(sum(x$H1 > 0), n)),
  row3("> 15 分钟", gtk(15)), row3("> 30 分钟", gtk(30)), row3("> 60 分钟", gtk(60)),
  row3("MAP<55 分钟", function(x, n) qd(x$H5)), row3("TWA65（mmHg）", function(x, n) qd(x$twa65, 2)), row3("AUC65（mmHg·min）", function(x, n) qd(x$auc65, 0)),
  row3("监测分钟数", function(x, n) qd(x$monitored_min, 0)), row3("手术时长（分钟）", function(x, n) qd(x$case_min, 0)), row3("有动脉监测", function(x, n) np(sum(x$art), n)))
setnames(dist, c("a", "b", "c", "e"), c(sprintf("C0b r2（n = %s）", fmt_n(N3[1])), sprintf("C0b r1（n = %s）", fmt_n(N3[2])), sprintf("C0（n = %s）", fmt_n(N3[3])), "R0（n = 730）"))
nC <- nrow(d)
mcov <- c(age = "年龄", female = "性别", asa3 = "ASA 三类（ASA 6 设为缺失）", proc = "术式（8 类）", mis = "入路", log_dur = "log 手术时长", dx_htn = "高血压", dx_dm = "糖尿病",
          dx_ckd = "慢性肾病", dx_anemia = "贫血（诊断）", neo_any = "任何恶性肿瘤诊断", nonelective = "择期与否")
miss <- data.table(变量 = unname(mcov), 缺失数 = vapply(names(mcov), function(v) sum(is.na(d[[v]])), 0))
miss[, 缺失 := fifelse(缺失数 == 0, "0", np(缺失数, nC))][, 缺失数 := NULL]
names_tab <- d[, .N, by = .(大类 = big, 九组 = g9, 手术名称 = PRIMARY_PROCEDURE_NM)][order(大类, 九组, -N)][, .(大类, 九组, 手术名称, 台数 = fn(N))]
out <- c("# C0b r2：扩大确认人群（前列腺切除新规则）的暴露提取（不含结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/UC0b2_exposure.R`（人群：`R/UC0b2_lib.R`；血压行：`R/UC0b_extract.R` + `R/UC0b2_extract.R`）。r1 的脚本与 `output_safe/C0b_exposure.md` 不改，本文件为 r2。"), "",
  "- 规则同 C0／C0b r1：只算暴露，不读、不算、不连接任何结局；没有读取 DISCH_DISP、LOS、HOSP_DISCH_TIME。计数 <11 显示为 <11。",
  "- 与 r1 的唯一差别（作者指令 2026-10-21 16:30）：前列腺切除由「PROSTATECTOMY 且含 RADICAL」改为「名称含 PROSTATECTOMY，且不含 TRANSURETHRAL 或 SIMPLE」（整词、不分大小写）。其余名称规则与排除步骤相同（门诊手术仍排除）。", "",
  "## 1. 核对：同一段代码在 R0 上重算", "",
  sprintf("R0 队列 730 台的累计 MAP<65 分钟逐台最大差 **%s**；R0 候选 %s 台的血压合格标记%s，数据源%s。发作列表：各发作之和与累计分钟逐台最大差 %.1e。",
          format(d730), fmt_n(nrow(cmp)), if (same_adeq) "逐台相同" else "**不相同**", if (same_src) "逐台相同" else "**不相同**", d_ep), "",
  "## 2. 人群流程（r2）", "", mdt(flow[, .(步骤, 手术数 = fn(手术数), 患者数 = fn(患者数))]), "",
  "## 3. 与 r1 对照", "", mdt(cmp_r1), "",
  "## 4. 新增的前列腺切除（作者指令第 2 节第 1 项）", "",
  "「全库台数」= 全库中按新规则纳入、按旧规则（含 RADICAL）不纳入的手术；「候选台数」= 经过 R0 病人、减重、移植、供体、门诊、年龄排除后的 r2 新增候选；「最终人群台数」= 经过血压合格、透析、每人首台后进入 r2 人群的新增病例。", "",
  if (nrow(new_nm)) mdt(new_nm[, .(手术名称, 全库台数 = fn(全库台数), 候选台数 = fn(候选台数), 最终人群台数 = fn(最终人群台数))]) else "（没有）", "",
  "**名称含 PROSTATECTOMY、但因含 TRANSURETHRAL 或 SIMPLE 而不纳入的（全库）**", "", if (nrow(excl_nm)) mdt(excl_nm[, .(手术名称, 台数 = fn(N))]) else "（没有）", "",
  "## 5. 「任何恶性肿瘤」命中最多的 40 个诊断名称（作者指令第 2 节第 3 项；r2 人群，台数 = 本次就诊或病人任何诊断记录中有该名称的手术数）", "",
  "定义：ICD-9 140–208、ICD-10 C00–C96，或名称含 malignant、carcinoma、cancer、sarcoma、lymphoma、leukemia、myeloma、melanoma、neoplasm debulking；排除 history of、family history、benign、in situ、uncertain、screening（R/UC0b_lib.R）。名称为小写。", "",
  mdt(top40[, .(诊断名称, 台数 = fn(台数))]), "",
  "**可能的误判（命中名称中含 hypertens、hyperthermia、otitis、neuroleptic、syndrome 的）**", "", if (nrow(susp)) mdt(susp[, .(诊断名称, 台数 = fn(台数))]) else "（没有）", "",
  "## 6. 术式分组的台数（作者指令第 2 节第 4 项；r2 人群）", "",
  "归类：结直肠、胰腺、肝胆按 R0 的胃肠规则；上消化道 = 胃 + 食管；泌尿按膀胱切除 → 肾或肾输尿管切除 → 前列腺切除的顺序；妇科中廓清、减灭先于子宫切除；「其他」（腹膜后切除、HIPEC）归廓清/减灭/HIPEC。", "",
  mdt(data.table(组 = c(G9, if (any(d$g9 == "未归入")) "未归入"), 台数 = fn(c(n9, if (any(d$g9 == "未归入")) sum(d$g9 == "未归入"))))), "",
  "**少于 30 台的组按上面的顺序与相邻组合并后（每次把最小的不足组并入两侧相邻组中较小的一个）**", "", mdt(mg[, .(合并后的组, 台数 = fn(台数))]), "",
  "## 7. 暴露分布：C0b r2、r1、C0 与 R0 并列", "", mdt(dist), "",
  "## 8. 协变量缺失（r2）", "", mdt(miss), "", "合并症按 04 的写法「无记录 = 无」，因此不会缺失。", "",
  sprintf("## 9. 手术名称（供审核；共 %d 个名称）", uniqueN(d$PRIMARY_PROCEDURE_NM)), "", mdt(names_tab))
writeLines(out, file.path(OUT_DIR, "C0b_exposure_r2.md"), useBytes = TRUE)
say("完成：output_safe/C0b_exposure_r2.md")
