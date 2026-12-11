# ============================================================
# C0（2026-10-20 夜）：确认人群的暴露计算（不含结局）。夜间任务 v1 第 C0 节，v2 的新人群定义（R/UC0_lib.R）
# 规则修订（写进 deviations.md）：U24b 1.5 原规则「登记前不得计算暴露」改为「登记前可以计算暴露，但不得读取、计算或连接任何结局，
#   也不得做任何暴露与结局的分析」（2026-10-20 23:10，Claude 决定，作者授权）
# 步骤：
#   1 核对：同一段代码（R_exposure_engine.R::bp_metrics，03 的时间窗、伪差范围、数据源选择与 15 分钟延续上限；血压行由 R/UC0_extract.R 从原始流程表重新提取）
#     在 R0 候选队列 823 台上重算，与 exposure_ioh.csv 逐台比较；R0 队列 730 台的累计 MAP<65 分钟须逐台一致（最大差 0）——不一致即停止
#   2 确认人群：候选（名称规则与排除）→ 术中血压数据合格（03：读数 ≥10 且覆盖 ≥50%）→ 无透析／终末期肾病诊断 → 每名患者保留首次符合条件的手术（04 的顺序）
#   3 暴露：累计 MAP<65 分钟、三段分钟数（0–15、15–30、>30）、MAP<55 分钟、TWA65、AUC65、监测分钟数、发作列表（R/U24_lib.R::bp_intervals / episodes_of）、是否有动脉监测
#   4 协变量（R0 的 COVS 写法）与肿瘤诊断、择期与非择期（N2 的 D1 ∪ D3）
# 严禁：读取 DISCH_DISP、LOS、HOSP_DISCH_TIME；不连接任何结局
# 输出：derived_local/C0_confirm_exposure.parquet、C0_confirm_ids.csv（只有 LOG_ID 与 MRN）、C0_confirm_episodes.parquet；output_safe/C0_confirm_exposure.md（只有汇总）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/UC0_lib.R")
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

# ---------- 数据 ----------
r0 <- pop_R0(FALSE)
cand_r0 <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
r0_mrns <- unique(cand_r0[LOG_ID %in% r0$LOG_ID]$MRN); stopifnot(length(r0_mrns) == 730)
cc <- must(uc0_candidates, r0_mrns)
saved_ids <- fread(file.path(LOCAL_DIR, "uc0_candidate_ids.csv"), colClasses = "character")
stopifnot(setequal(saved_ids$LOG_ID, cc$d$LOG_ID))
say("读取血压行")
rd_parts <- function(dir) rbindlist(lapply(list.files(file.path(LOCAL_DIR, dir), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)
raw <- must(rd_parts, "uc0_bp_parts"); stopifnot(length(list.files(file.path(LOCAL_DIR, "uc0_bp_parts"), "\\.parquet$")) == 19)
bp <- must(prep_bp_rows, raw); rm(raw); invisible(gc())

# ---------- 1. R0 核对 ----------
say("R0 核对")
infoR <- unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% cand_r0$LOG_ID]
infoR <- uc0_windows(infoR)
eR <- must(bp_metrics, bp[LOG_ID %in% cand_r0$LOG_ID], infoR[, .(LOG_ID, win_start, win_end)], 15)
eR <- merge(infoR[, .(LOG_ID, case_min)], eR, by = "LOG_ID", all.x = TRUE)
eR[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]
ex03 <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))[, adequate := as.logical(adequate) %in% TRUE]
cmp <- merge(ex03, eR, by = "LOG_ID", suffixes = c("_03", "_c0"))
dmax <- function(a, b) { both <- !is.na(a) & !is.na(b); if (any(xor(is.na(a), is.na(b)))) Inf else if (any(both)) max(abs(a[both] - b[both])) else 0 }
chkR <- data.table(指标 = c("case_min", "n_readings", "monitored_min", "min_below65", "min_below55", "auc65", "twa65", "map_median", "coverage"),
  最大绝对差 = c(dmax(cmp$case_min_03, cmp$case_min_c0), dmax(cmp$n_readings_03, cmp$n_readings_c0), dmax(cmp$monitored_min_03, cmp$monitored_min_c0),
               dmax(cmp$min_below65, cmp$min_below), dmax(cmp$min_below55_03, cmp$min_below55_c0), dmax(cmp$auc65, cmp$auc), dmax(cmp$twa65, cmp$twa),
               dmax(cmp$map_median_03, cmp$map_median_c0), dmax(cmp$coverage_03, cmp$coverage_c0)))
same_adeq <- identical(cmp$adequate_03, cmp$adequate_c0); same_src <- identical(cmp[!is.na(n_readings_03)]$bp_source_03, cmp[!is.na(n_readings_03)]$bp_source_c0)
h1R <- merge(r0[, .(LOG_ID, H1)], eR[, .(LOG_ID, mb = min_below)], by = "LOG_ID"); d730 <- max(abs(h1R$H1 - h1R$mb))
stopifnot(nrow(cmp) == nrow(cand_r0), nrow(h1R) == 730)
if (!(d730 == 0 && same_adeq)) stop("C0 的暴露代码在 R0 上没有逐台重现：730 台累计分钟最大差 ", d730, "；合格标记一致 ", same_adeq)

# ---------- 2. 确认人群 ----------
say("确认人群")
d <- uc0_windows(copy(cc$d))
e <- must(bp_metrics, bp[LOG_ID %in% d$LOG_ID], d[, .(LOG_ID, win_start, win_end)], 15)
d <- merge(d, e, by = "LOG_ID", all.x = TRUE)
d[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]
flow <- cc$flow
st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
d <- st(d[adequate == TRUE], "术中血压数据合格（读数 ≥10 且覆盖 ≥50% 手术时长；03）")
d <- must(uc0_covariates, d)
d <- st(d[dx_esrd == 0], "无透析／终末期肾病诊断（04）")
setorder(d, MRN, in_or); d <- st(d[, .SD[1], by = MRN], "每名患者保留首次符合条件的手术（确认人群）")
# 暴露
d[, `:=`(H1 = min_below, H5 = min_below55, auc65 = auc, twa65 = twa, art = as.integer(bp_source == "有创动脉"), log_dur = log(case_min))]
d[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]
ivC <- must(bp_intervals, bp[LOG_ID %in% d$LOG_ID], d[, .(LOG_ID, win_start, win_end)]); epC <- episodes_of(ivC)
d_ep <- max(abs(capped_minutes(epC, d$LOG_ID) - d$H1)); stopifnot(d_ep < 1e-9)
# 择期与非择期（N2：D1 = 进手术室前 24 小时内有急诊科生命体征；D3 = Inpatient Admission 且入院到进手术室 0–24 小时）
ed <- rd_parts("uc0_ed_parts")[LOG_ID %in% d$LOG_ID]; ed[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
ed <- merge(ed, d[, .(LOG_ID, in_or)], by = "LOG_ID")[!is.na(t) & !is.na(in_or) & t >= in_or - 86400 & t < in_or]
d[, `:=`(D1 = as.integer(LOG_ID %in% ed$LOG_ID), adm2or = as.numeric(difftime(in_or, adm, units = "hours")))]
d[, D3 := as.integer(PATIENT_CLASS_NM %in% "Inpatient Admission" & !is.na(adm2or) & adm2or >= 0 & adm2or <= 24)]
d[, nonelective := as.integer(D1 == 1 | D3 == 1)]
# 保存（行级，只留本机）
keep <- c("LOG_ID", "proc_group", "proc", "case_min", "n_readings", "monitored_min", "coverage", "bp_source", "art", "H1", "seg_0_15", "seg_15_30", "seg_gt30",
          "H5", "auc65", "twa65", "map_median", "age", "female", "asa", "asa3", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_hf", "dx_anemia",
          "neo_visit", "neo_patient", "neo_r0", "D1", "D3", "nonelective")
write_parquet(as.data.frame(d[, ..keep]), file.path(LOCAL_DIR, "C0_confirm_exposure.parquet"))
fwrite(d[, .(LOG_ID, MRN)], file.path(LOCAL_DIR, "C0_confirm_ids.csv"))
write_parquet(as.data.frame(epC[LOG_ID %in% d$LOG_ID]), file.path(LOCAL_DIR, "C0_confirm_episodes.parquet"))

# ---------- 报告 ----------
say("报告")
ex_r0 <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "bp_source", "twa65", "monitored_min"), colClasses = list(character = "LOG_ID"))
R <- merge(r0, ex_r0, by = "LOG_ID"); R[, art := as.integer(bp_source == "有创动脉")]
R[, c("seg_0_15", "seg_15_30", "seg_gt30") := segs3(H1)]
nC <- nrow(d); nR <- nrow(R)
side <- function(lab, fC, fR) data.table(项目 = lab, `确认人群（n = %s）` = fC(d, nC), `R0（n = 730）` = fR(R, nR))
pct_gt <- function(k) function(x, n) np(sum(x$H1 > k), n)
dist <- rbind(
  side("累计 MAP<65 分钟：中位数 (IQR); P90", function(x, n) qd(x$H1), function(x, n) qd(x$H1)),
  side("MAP<65 > 0 分钟", function(x, n) np(sum(x$H1 > 0), n), function(x, n) np(sum(x$H1 > 0), n)),
  side("> 15 分钟", pct_gt(15), pct_gt(15)), side("> 30 分钟", pct_gt(30), pct_gt(30)), side("> 60 分钟", pct_gt(60), pct_gt(60)),
  side("三段：0–15 分钟内的部分", function(x, n) qd(x$seg_0_15), function(x, n) qd(x$seg_0_15)),
  side("三段：15–30 分钟的部分（> 0 的台数）", function(x, n) paste(qd(x$seg_15_30), "；", np(sum(x$seg_15_30 > 0), n)), function(x, n) paste(qd(x$seg_15_30), "；", np(sum(x$seg_15_30 > 0), n))),
  side("三段：超过 30 分钟的部分（> 0 的台数）", function(x, n) paste(qd(x$seg_gt30), "；", np(sum(x$seg_gt30 > 0), n)), function(x, n) paste(qd(x$seg_gt30), "；", np(sum(x$seg_gt30 > 0), n))),
  side("MAP<55 分钟", function(x, n) qd(x$H5), function(x, n) qd(x$H5)),
  side("TWA65（mmHg）", function(x, n) qd(x$twa65, 2), function(x, n) qd(x$twa65, 2)),
  side("AUC65（mmHg·min）", function(x, n) qd(x$auc65, 0), function(x, n) qd(x$H4, 0)),
  side("监测分钟数", function(x, n) qd(x$monitored_min, 0), function(x, n) qd(x$monitored_min, 0)),
  side("手术时长（分钟）", function(x, n) qd(x$case_min, 0), function(x, n) qd(exp(x$log_dur), 0)),
  side("有动脉监测（整台用有创血压）", function(x, n) np(sum(x$art), n), function(x, n) np(sum(x$art), n)))
setnames(dist, 2, sprintf("确认人群（n = %s）", fmt_n(nC)))
grp_med <- function(x, g, lab) x[, .(n = .N, med = if (.N >= MIN_CELL) sprintf("%.0f (%.0f–%.0f)", median(H1), quantile(H1, .25), quantile(H1, .75)) else "—"), keyby = .(类别 = get(g))][, 分组 := lab]
PL <- c(结直肠 = "结直肠", 胰腺 = "胰腺", 胃 = "胃", 食管 = "食管", 肝胆 = "肝胆")
bygrp <- rbind(grp_med(d, "proc_group", "术式"), grp_med(d[, ap := fifelse(mis == 1, "腔镜或机器人", "开放")], "ap", "入路"),
               grp_med(d[, el := fifelse(nonelective == 1, "非择期（D1 ∪ D3）", "择期")], "el", "择期与否"))
bygrpR <- rbind(grp_med(R[, pg := as.character(proc)], "pg", "术式"), grp_med(R[, ap := fifelse(mis == 1, "腔镜或机器人", "开放")], "ap", "入路"))
bg <- merge(bygrp[, .(分组, 类别, `确认人群 n` = fn(n), `确认人群 MAP<65 分钟中位数 (IQR)` = med)], bygrpR[, .(分组, 类别, `R0 n` = fn(n), `R0 中位数 (IQR)` = med)], by = c("分组", "类别"), all.x = TRUE)
bg[is.na(`R0 n`), `:=`(`R0 n` = "—", `R0 中位数 (IQR)` = "—")]
names_tab <- d[, .N, by = .(手术名称 = PRIMARY_PROCEDURE_NM, 术式 = proc_group)][order(术式, -N)][, .(术式, 手术名称, 台数 = fn(N))]
mcov <- c(age = "年龄", female = "性别", asa3 = "ASA 三类（ASA 6 设为缺失）", proc = "术式", mis = "入路", log_dur = "log 手术时长", dx_htn = "高血压", dx_dm = "糖尿病",
          dx_ckd = "慢性肾病", dx_anemia = "贫血（诊断）", neo_r0 = "肿瘤诊断", nonelective = "择期与否")
miss <- data.table(变量 = unname(mcov), 缺失 = vapply(names(mcov), function(v) np(sum(is.na(d[[v]])), nC), ""))
miss[缺失 == "<11" & vapply(names(mcov), function(v) sum(is.na(d[[v]])), 0) == 0, 缺失 := "0"]
fl <- flow[, .(步骤, 手术数 = fn(手术数), 患者数 = fn(患者数))]
out <- c("# C0：确认人群的暴露提取（不含结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/UC0_exposure.R`（人群与诊断：`R/UC0_lib.R`；血压行：`R/UC0_extract.R`）"), "",
  "- **规则修订**（deviations.md）：U24b 1.5 原规则「登记前不得计算暴露」改为「登记前可以计算暴露，但不得读取、计算或连接任何结局，也不得做任何暴露与结局的分析」（2026-10-20 23:10，Claude 决定，作者授权）。本脚本没有读取 DISCH_DISP、LOS、HOSP_DISCH_TIME 或任何结局字段。",
  "- **人群**（作者夜间任务 v2）：R0 识别胃肠大手术的名称规则与五个术式类别（02），去掉肿瘤诊断条件；排除 R0 队列 730 名病人（按 MRN）、减重手术、移植与活体供体手术、年龄 <18；其余 R0 排除条件（术中血压合格、无透析／终末期肾病、每人首台）照用。",
  "- 计数 <11 显示为 <11；暴露只报分布。", "",
  "## 1. 核对：同一段代码在 R0 上重算", "",
  sprintf("R0 队列 730 台的累计 MAP<65 分钟逐台最大差 **%s**；R0 候选 %s 台的血压合格标记%s，数据源（有创／袖带）%s。血压行由 R/UC0_extract.R 从原始流程表重新提取（不是 R0 保存的 flow_bp_parts）。",
          format(d730), fmt_n(nrow(cmp)), if (same_adeq) "逐台相同" else "**不相同**", if (same_src) "逐台相同" else "**不相同**"), "",
  mdt(chkR[, .(指标, 最大绝对差 = sprintf("%.1e", 最大绝对差))]), "",
  sprintf("发作列表（bp_intervals / episodes_of）：各发作之和与累计分钟逐台最大差 %.1e。", d_ep), "",
  "## 2. 人群流程", "", mdt(fl), "",
  "## 3. 构成", "",
  mdt(rbind(data.table(项目 = "合计", 台数 = fn(nC)),
            data.table(项目 = paste0("术式：", names(PL)), 台数 = np(vapply(names(PL), function(k) sum(d$proc_group == k), 0), nC)),
            data.table(项目 = c("肿瘤诊断（02 的定义：本次就诊或病人任何诊断记录）", "非肿瘤", "肿瘤诊断（04 的定义：本次就诊）"),
                       台数 = np(c(sum(d$neo_r0), sum(d$neo_r0 == 0), sum(d$neo_visit)), nC)),
            data.table(项目 = c("非择期（D1 ∪ D3）", "其中 D1（进手术室前 24 小时内有急诊科生命体征）", "其中 D3（Inpatient Admission 且入院后 0–24 小时手术）", "择期"),
                       台数 = np(c(sum(d$nonelective), sum(d$D1), sum(d$D3), sum(d$nonelective == 0)), nC)),
            data.table(项目 = "腔镜或机器人", 台数 = np(sum(d$mis), nC)))), "",
  "## 4. 暴露分布：确认人群与 R0 并列", "", mdt(dist), "",
  "三段：0–15 分钟内的部分、15–30 分钟的部分、超过 30 分钟的部分（例：40 分钟 = 15 + 15 + 10）。", "",
  "**按术式、入路、择期与否的累计 MAP<65 分钟中位数**", "", mdt(bg), "",
  "## 5. 协变量缺失（确认人群）", "", mdt(miss), "",
  "合并症按 04 的写法「无记录 = 无」，因此不会缺失。", "",
  sprintf("## 6. 手术名称（供审核；共 %d 个名称）", uniqueN(d$PRIMARY_PROCEDURE_NM)), "", mdt(names_tab))
writeLines(out, file.path(OUT_DIR, "C0_confirm_exposure.md"), useBytes = TRUE)
say("完成：output_safe/C0_confirm_exposure.md")
