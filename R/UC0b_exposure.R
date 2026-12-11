# ============================================================
# C0b（2026-10-21）：扩大确认人群（腹盆腔大手术）的暴露计算（不含结局）。写法同 R/UC0_exposure.R；人群见 R/UC0b_lib.R
# 规则同 C0：只算暴露，不读、不算、不连接任何结局（登记前可以计算暴露的规则修订见 deviations.md，2026-10-20 23:10）
# 步骤：1 同一段代码在 R0 候选 823 台上重算，R0 730 台累计 MAP<65 分钟须逐台一致（最大差 0），不一致即停止；
#       2 人群：候选 → 术中血压合格 → 无透析／终末期肾病 → 每人首台（04 的顺序）；3 暴露、三段分钟、发作列表、动脉监测；
#       4 协变量（R0 的 COVS 写法；术式扩为 8 类）、肿瘤诊断（消化道恶性肿瘤：R0 定义；任何恶性肿瘤：R/UC0b_lib.R）、择期与否（N2 的 D1 ∪ D3）
# 严禁：读取 DISCH_DISP、LOS、HOSP_DISCH_TIME；不连接任何结局
# 输出：derived_local/C0b_confirm_exposure.parquet、C0b_confirm_ids.csv（只有 LOG_ID 与 MRN）、C0b_confirm_episodes.parquet；output_safe/C0b_exposure.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/UC0_lib.R"); source("R/UC0b_lib.R")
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
cc <- must(uc0b_candidates, r0_mrns)
stopifnot(setequal(fread(file.path(LOCAL_DIR, "uc0b_candidate_ids.csv"), colClasses = "character")$LOG_ID, cc$d$LOG_ID))
rd_parts <- function(dir) rbindlist(lapply(list.files(file.path(LOCAL_DIR, dir), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)
stopifnot(length(list.files(file.path(LOCAL_DIR, "uc0b_bp_parts"), "\\.parquet$")) == 19)
say("读取血压行"); raw <- must(rd_parts, "uc0b_bp_parts"); bp <- must(prep_bp_rows, raw); rm(raw); invisible(gc())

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
if (!(d730 == 0 && same_adeq)) stop("C0b 的暴露代码在 R0 上没有逐台重现：730 台累计分钟最大差 ", d730, "；合格标记一致 ", same_adeq)

# ---------- 2. 扩大确认人群 ----------
say("扩大确认人群")
d <- uc0_windows(copy(cc$d))
e <- must(bp_metrics, bp[LOG_ID %in% d$LOG_ID], d[, .(LOG_ID, win_start, win_end)], 15)
d <- merge(d, e, by = "LOG_ID", all.x = TRUE)
d[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]
flow <- cc$flow
st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
d <- st(d[adequate == TRUE], "术中血压数据合格（读数 ≥10 且覆盖 ≥50% 手术时长；03）")
d <- must(uc0_covariates, d); d <- must(uc0b_any_malignancy, d)
d <- st(d[dx_esrd == 0], "无透析／终末期肾病诊断（04）")
setorder(d, MRN, in_or); d <- st(d[, .SD[1], by = MRN], "每名患者保留首次符合条件的手术（扩大确认人群）")
d[, proc := factor(proc_group, levels = PROC8)]
d[, `:=`(H1 = min_below, H5 = min_below55, auc65 = auc, twa65 = twa, art = as.integer(bp_source == "有创动脉"), log_dur = log(case_min))]
d[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]
ivC <- must(bp_intervals, bp[LOG_ID %in% d$LOG_ID], d[, .(LOG_ID, win_start, win_end)]); epC <- episodes_of(ivC)
d_ep <- max(abs(capped_minutes(epC, d$LOG_ID) - d$H1)); stopifnot(d_ep < 1e-9)
ed <- rd_parts("uc0b_ed_parts")[LOG_ID %in% d$LOG_ID]; ed[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
ed <- merge(ed, d[, .(LOG_ID, in_or)], by = "LOG_ID")[!is.na(t) & !is.na(in_or) & t >= in_or - 86400 & t < in_or]
d[, `:=`(D1 = as.integer(LOG_ID %in% ed$LOG_ID), adm2or = as.numeric(difftime(in_or, adm, units = "hours")))]
d[, D3 := as.integer(PATIENT_CLASS_NM %in% "Inpatient Admission" & !is.na(adm2or) & adm2or >= 0 & adm2or <= 24)]
d[, nonelective := as.integer(D1 == 1 | D3 == 1)]
keep <- c("LOG_ID", "big", "proc_group", "proc", "case_min", "n_readings", "monitored_min", "coverage", "bp_source", "art", "H1", "seg_0_15", "seg_15_30", "seg_gt30",
          "H5", "auc65", "twa65", "map_median", "age", "female", "asa", "asa3", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_hf", "dx_anemia",
          "neo_visit", "neo_patient", "neo_r0", "neo_any_visit", "neo_any", "D1", "D3", "nonelective")
write_parquet(as.data.frame(d[, ..keep]), file.path(LOCAL_DIR, "C0b_confirm_exposure.parquet"))
fwrite(d[, .(LOG_ID, MRN)], file.path(LOCAL_DIR, "C0b_confirm_ids.csv"))
write_parquet(as.data.frame(epC[LOG_ID %in% d$LOG_ID]), file.path(LOCAL_DIR, "C0b_confirm_episodes.parquet"))

# ---------- 报告 ----------
say("报告")
C0 <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0_confirm_exposure.parquet")))
ex_r0 <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "bp_source", "twa65", "monitored_min"), colClasses = list(character = "LOG_ID"))
R <- merge(r0, ex_r0, by = "LOG_ID"); R[, `:=`(art = as.integer(bp_source == "有创动脉"), auc65 = H4, case_min = exp(log_dur))]
R[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]; C0[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]
P3 <- list(d, C0, R); N3 <- vapply(P3, nrow, 0L)
row3 <- function(lab, f) { v <- vapply(1:3, function(i) f(P3[[i]], N3[i]), ""); data.table(项目 = lab, a = v[1], b = v[2], c = v[3]) }
gtk <- function(k) function(x, n) np(sum(x$H1 > k), n)
dist <- rbind(row3("累计 MAP<65 分钟：中位数 (IQR); P90", function(x, n) qd(x$H1)), row3("MAP<65 > 0 分钟", function(x, n) np(sum(x$H1 > 0), n)),
  row3("> 15 分钟", gtk(15)), row3("> 30 分钟", gtk(30)), row3("> 60 分钟", gtk(60)),
  row3("三段：0–15 分钟内的部分", function(x, n) qd(x$seg_0_15)), row3("三段：15–30 分钟的部分（> 0 的台数）", function(x, n) paste(qd(x$seg_15_30), "；", np(sum(x$seg_15_30 > 0), n))),
  row3("三段：超过 30 分钟的部分（> 0 的台数）", function(x, n) paste(qd(x$seg_gt30), "；", np(sum(x$seg_gt30 > 0), n))),
  row3("MAP<55 分钟", function(x, n) qd(x$H5)), row3("TWA65（mmHg）", function(x, n) qd(x$twa65, 2)), row3("AUC65（mmHg·min）", function(x, n) qd(x$auc65, 0)),
  row3("监测分钟数", function(x, n) qd(x$monitored_min, 0)), row3("手术时长（分钟）", function(x, n) qd(x$case_min, 0)), row3("有动脉监测", function(x, n) np(sum(x$art), n)))
setnames(dist, c("a", "b", "c"), c(sprintf("扩大人群 C0b（n = %s）", fmt_n(N3[1])), sprintf("C0（n = %s）", fmt_n(N3[2])), "R0（n = 730）"))
grp_med <- function(x, g) x[, .(n = .N, med = if (.N >= MIN_CELL) sprintf("%.0f (%.0f–%.0f)", median(H1), quantile(H1, .25), quantile(H1, .75)) else "—"), keyby = .(类别 = get(g))]
d[, `:=`(ap = fifelse(mis == 1, "腔镜或机器人", "开放"), el = fifelse(nonelective == 1, "非择期（D1 ∪ D3）", "择期"))]
bg <- rbind(grp_med(d, "big")[, 分组 := "大类"], grp_med(d, "proc_group")[, 分组 := "术式"], grp_med(d, "ap")[, 分组 := "入路"], grp_med(d, "el")[, 分组 := "择期与否"])
names_tab <- d[, .N, by = .(大类 = big, 术式 = proc_group, 手术名称 = PRIMARY_PROCEDURE_NM)][order(大类, 术式, -N)][, .(大类, 术式, 手术名称, 台数 = fn(N))]
nC <- nrow(d)
mcov <- c(age = "年龄", female = "性别", asa3 = "ASA 三类（ASA 6 设为缺失）", proc = "术式（8 类）", mis = "入路", log_dur = "log 手术时长", dx_htn = "高血压", dx_dm = "糖尿病",
          dx_ckd = "慢性肾病", dx_anemia = "贫血（诊断）", neo_any = "任何恶性肿瘤诊断", nonelective = "择期与否")
miss <- data.table(变量 = unname(mcov), 缺失数 = vapply(names(mcov), function(v) sum(is.na(d[[v]])), 0))
miss[, 缺失 := fifelse(缺失数 == 0, "0", np(缺失数, nC))][, 缺失数 := NULL]
out <- c("# C0b：扩大确认人群（腹盆腔大手术）的暴露提取（不含结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/UC0b_exposure.R`（人群：`R/UC0b_lib.R`；血压行：`R/UC0b_extract.R`）"), "",
  "- 规则同 C0：只算暴露，不读、不算、不连接任何结局；没有读取 DISCH_DISP、LOS、HOSP_DISCH_TIME。计数 <11 显示为 <11。",
  "- 人群：C0 的胃肠大手术（R0 的名称规则）加泌尿（CYSTECTOMY、NEPHRECTOMY、NEPHROURETERECTOMY、PROSTATECTOMY 且含 RADICAL）、妇科（HYSTERECTOMY 且含 ABDOMINAL 或 RADICAL；EXENTERATION 且含 PELVIS／PELVIC；CYTOREDUCTIVE、DEBULKING）、其他（RETROPERITONEAL 且含 RESECTION 或 EXCISION；HIPEC）；名称整词、不分大小写。排除 R0 病人、减重、移植、活体供体、门诊手术、年龄 <18；其余 R0 合格条件照用。名称规则的保守处理见 output_safe/C0b_待决定.md。", "",
  "## 1. 核对：同一段代码在 R0 上重算", "",
  sprintf("R0 队列 730 台的累计 MAP<65 分钟逐台最大差 **%s**；R0 候选 %s 台的血压合格标记%s，数据源%s（血压行由 R/UC0b_extract.R 从原始流程表重新提取）。发作列表：各发作之和与累计分钟逐台最大差 %.1e。",
          format(d730), fmt_n(nrow(cmp)), if (same_adeq) "逐台相同" else "**不相同**", if (same_src) "逐台相同" else "**不相同**", d_ep), "",
  "## 2. 人群流程", "", mdt(flow[, .(步骤, 手术数 = fn(手术数), 患者数 = fn(患者数))]), "",
  "## 3. 构成", "",
  mdt(rbind(data.table(项目 = "合计", 台数 = fn(nC)),
            data.table(项目 = paste0("大类：", c("胃肠", "泌尿", "妇科", "其他")), 台数 = np(vapply(c("胃肠", "泌尿", "妇科", "其他"), function(k) sum(d$big == k), 0), nC)),
            data.table(项目 = paste0("术式：", PROC8), 台数 = np(vapply(PROC8, function(k) sum(d$proc_group == k), 0), nC)),
            data.table(项目 = c("任何恶性肿瘤诊断（本次就诊或病人任何诊断记录）", "非肿瘤", "消化道恶性肿瘤（R0 的定义）"), 台数 = np(c(sum(d$neo_any), sum(d$neo_any == 0), sum(d$neo_r0)), nC)),
            data.table(项目 = c("非择期（D1 ∪ D3）", "其中 D1", "其中 D3", "择期"), 台数 = np(c(sum(d$nonelective), sum(d$D1), sum(d$D3), sum(d$nonelective == 0)), nC)),
            data.table(项目 = "腔镜或机器人", 台数 = np(sum(d$mis), nC)))), "",
  "## 4. 暴露分布：C0b、C0 与 R0 并列", "", mdt(dist), "",
  "**C0b 中按大类、术式、入路、择期与否的累计 MAP<65 分钟中位数 (IQR)**", "", mdt(bg[, .(分组, 类别, n = fn(n), `中位数 (IQR)` = med)]), "",
  "## 5. 协变量缺失（C0b）", "", mdt(miss), "", "合并症按 04 的写法「无记录 = 无」，因此不会缺失。", "",
  sprintf("## 6. 手术名称（供审核；共 %d 个名称）", uniqueN(d$PRIMARY_PROCEDURE_NM)), "", mdt(names_tab))
writeLines(out, file.path(OUT_DIR, "C0b_exposure.md"), useBytes = TRUE)
say("完成：output_safe/C0b_exposure.md")
