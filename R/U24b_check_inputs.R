# ============================================================
# U24b 第 1 节（2026-10-20；探索性分析）：只读核对与数据构建的汇总。不读取 analysis_data.csv 的任何结局列；
#   确认人群只报台数与结局总数（不计算任何暴露）。MOVER 计数按 <11 规则（CLAUDE.md §一.4）。不打印任何行级数据
# 1.1 给药时间精度；1.2 发作与给药的对接（A/B/C/D 分解）；1.3 术后病房无创血压覆盖；1.4 出血与液体覆盖；1.5 确认人群规模；1.6 H2c
# 输出：output_safe/U24b_input_check.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
out <- c("# U24b 开工前只读核对与数据构建", "", paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U24b_check_inputs.R`（不读取结局列；确认人群不计算暴露；计数 <11 显示为 <11）"), "")
add <- function(...) out <<- c(out, ...)
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fn <- function(n) vapply(n, fmt_n, "")
np <- function(n, d) ifelse(n < MIN_CELL, "<11", ifelse(d - n < MIN_CELL, "隐藏", sprintf("%s（%.1f%%）", fn(n), 100 * n / d)))
q3 <- function(x, d = 1) { q <- quantile(x, c(.5, .25, .75, .9), names = FALSE); sprintf(paste0("中位 %.", d, "f（IQR %.", d, "f–%.", d, "f），P90 %.", d, "f"), q[1], q[2], q[3], q[4]) }

dR0 <- pop_R0(FALSE)
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")[LOG_ID %in% dR0$LOG_ID]
inf <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% dR0$LOG_ID]
inf[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), an_s = parse_dt(AN_START_DATETIME, "AN_START_DATETIME"))]
win <- merge(cand, inf[, .(LOG_ID, in_or, out_or, an_s)], by = "LOG_ID"); stopifnot(nrow(win) == 730)

# ---------- 1.1 ----------
v <- vaso_records(win)
prec <- v[, .(记录数 = fn(.N), 秒为0 = sprintf("%.1f%%", 100 * mean(as.integer(format(t, "%S")) == 0)),
              分钟为00_15_30_45 = sprintf("%.1f%%", 100 * mean(format(t, "%M") %in% c("00", "15", "30", "45")))), keyby = .(类型 = fifelse(infusion, "输注", "推注"))]
act <- v[, .N, keyby = .(类型 = fifelse(infusion, "输注", "推注"), MAR_ACTION_NM, 计为处理 = fifelse(tx, "是", "否"))][, N := fn(N)]
add("## 1.1 给药时间的精度（R0 队列，出入手术室时间窗内的升压药记录；药物与局麻药排除同 R0 敏感性分析 7）", "",
    "- 输注 = 剂量单位含 /min 或 /hr，或药名、显示名含 infusion（同 U23）；其余为推注。若完全随机，分钟落在 00、15、30、45 的比例约 6.7%。", "",
    mdt(prec), "", "**给药动作 × 类型（1.2 中「计为处理」：推注的 Given；输注的 New Bag、Rate Change、Restarted）**", "", mdt(act), "")

# ---------- 1.2 ----------
inM <- mover_bp_inputs(dR0$LOG_ID); b <- bp_intervals(inM$bp, inM$win); rm(inM)
ep <- episodes_full(b)
chk_len <- max(abs(ep$len - (ep$e - ep$s) / 60))
s_ep <- capped_minutes(ep[, .(LOG_ID, len)], dR0$LOG_ID); chk_sum <- max(abs(s_ep - dR0$H1))
et <- episode_treatment(ep, v)
an <- merge(win[, .(LOG_ID, an_s)], inf[, .(LOG_ID)], by = "LOG_ID"); n_an_na <- sum(is.na(an$an_s))
an[is.na(an_s), an_s := win$in_or[match(LOG_ID, win$LOG_ID)]]
Dm <- induction_minutes(b, an)
pc <- et[, .(A = sum(A), B = sum(B), C = sum(C)), by = LOG_ID]
pc <- merge(data.table(LOG_ID = dR0$LOG_ID, H1 = dR0$H1), pc, by = "LOG_ID", all.x = TRUE); pc[is.na(A), `:=`(A = 0, B = 0, C = 0)]
pc <- merge(pc, Dm, by = "LOG_ID", all.x = TRUE); pc[is.na(D), D := 0]
chk_abc <- max(abs(pc$A + pc$B + pc$C - pc$H1))
nep <- data.table(LOG_ID = dR0$LOG_ID)[ep[, .N, by = LOG_ID], k := i.N, on = "LOG_ID"][is.na(k), k := 0L]$k
et[, cat := factor(fifelse(!treated, "未处理", fifelse(ttt < 2, "<2 分钟（含提前 ≤2 分钟）", fifelse(ttt < 5, "2–5 分钟", fifelse(ttt < 10, "5–10 分钟", "≥10 分钟")))),
                  levels = c("<2 分钟（含提前 ≤2 分钟）", "2–5 分钟", "5–10 分钟", "≥10 分钟", "未处理"))]
ttab <- et[, .(发作数 = .N, 分钟 = sum(len)), keyby = cat]
ttab <- ttab[, .(首次处理时间 = cat, 发作数 = np(发作数, sum(发作数)), `MAP<65 分钟` = sprintf("%.0f（%.1f%%）", 分钟, 100 * 分钟 / sum(分钟)))]
tot <- sum(pc$H1); pos <- pc[H1 > 0]
e3 <- et[len >= 3]; e3t <- e3[treated == TRUE & !is.na(rec_after)]
add("## 1.2 发作与给药的对接（R0 队列 730 台）", "",
    "- 发作：与暴露引擎相同的区间（R/U24_lib.R::bp_intervals，即 bp_metrics 的步骤），相邻区间首尾相接（中间没有超过 15 分钟延续上限的缺口）且都 MAP < 65 时属于同一发作；长度为 0 的不计。",
    sprintf("- 核对：各发作长度 = 结束 − 开始（最大差 %.1e 分钟）；各发作之和 = R0 累计 MAP<65 分钟（逐台最大差 %.1e）；A + B + C = 累计分钟（逐台最大差 %.1e）→ %s。",
            chk_len, chk_sum, chk_abc, if (max(chk_len, chk_sum, chk_abc) < 1e-9) "**一致**" else "**不一致**"),
    "- 首次处理：处理记录时间在 [发作开始 − 2 分钟, 发作结束 + 5 分钟] 内的第一条；没有则为「未处理」。A = 未处理发作的分钟；B = 有处理的发作中开始到首次处理之前；C = 首次处理之后到恢复（首次处理在发作结束之后时 B = 发作时长、C = 0；提前处理时 B = 0）。",
    sprintf("- D（诱导期）= 麻醉开始（AN_START_DATETIME；缺失 %s 台，改用进手术室时间）后 30 分钟内的 MAP<65 分钟，与 A–C 重叠，单独报告。", fn(n_an_na)), "",
    paste0("- 每台发作数：", q3(nep, 0), "；发作总数 ", fn(nrow(ep)), "；没有发作的手术 ", np(sum(nep == 0), 730)),
    paste0("- 发作时长（分钟）：", q3(ep$len)), "",
    "**首次处理时间（按发作计数与按分钟计）**", "", mdt(ttab), "",
    "**A、B、C 的构成**", "",
    mdt(data.table(分量 = c("A 未处理、自行恢复", "B 处理前", "C 处理后仍持续", "D 诱导期（与 A–C 重叠）"),
                   `占队列合计 MAP<65 分钟` = sprintf("%.1f%%", 100 * c(sum(pc$A), sum(pc$B), sum(pc$C), sum(pc$D)) / tot),
                   `每台占比中位数（IQR）` = c(vapply(c("A", "B", "C", "D"), function(k) { r <- pos[[k]] / pos$H1; q <- quantile(r, c(.5, .25, .75)); sprintf("%.0f%%（%.0f%%–%.0f%%）", 100 * q[1], 100 * q[2], 100 * q[3]) }, "")),
                   `有该分量的手术` = np(c(sum(pc$A > 0), sum(pc$B > 0), sum(pc$C > 0), sum(pc$D > 0)), 730))), "",
    sprintf("（「每台占比」只在累计 MAP<65 > 0 的 %s 台中计算。）", fn(nrow(pos))), "",
    paste0("- 发作 ≥3 分钟：", fn(nrow(e3)), " 次，其中被处理 ", np(sum(e3$treated), nrow(e3)), "；在发作结束之前处理的 ", fn(nrow(e3t)), " 次中，处理后 5 分钟内恢复（「有反应」）",
           np(sum(e3t$rec_after <= 5), nrow(e3t)), "，处理后 10 分钟仍未恢复（「持续」）", np(sum(e3t$rec_after > 10), nrow(e3t))),
    paste0("- 至少有一次 ≥3 分钟发作的手术：", np(uniqueN(e3$LOG_ID), 730), "；其中至少有一次被处理（X2 第一个指标可计算）：", np(uniqueN(e3[treated == TRUE]$LOG_ID), uniqueN(e3$LOG_ID))), "")

# ---------- 1.3 ----------
pb <- postop_nibp(dR0$LOG_ID, win[, .(LOG_ID, out_or)])
cov_pb <- function(lo, hi) { x <- pb[h > lo & h <= hi]; k <- x[, .N, by = LOG_ID]
  iv <- x[order(LOG_ID, t)][, d := as.numeric(difftime(t, shift(t), units = "mins")), by = LOG_ID][!is.na(d)]$d
  data.table(时段 = sprintf("出手术室后 (%g, %g] 小时", lo, hi), 有记录的台数 = np(nrow(k), 730), 每台读数中位数 = if (nrow(k)) median(k$N) else NA, 相邻间隔中位数_分钟 = if (length(iv)) sprintf("%.0f", median(iv)) else "—") }
p13 <- rbind(cov_pb(0, 48), cov_pb(2, 48), cov_pb(2, 24))
cov24 <- uniqueN(pb[h > 2 & h <= 24]$LOG_ID) / 730
add("## 1.3 术后无创血压（R0 队列；只报覆盖率）", "",
    "- 读数：flow_bp_parts 中 RECORD_TYPE = POST-OP、名称不含 ART／A-line 的 BP、MAP、NIBP 记录（同 03 的读数预处理，同一时刻取中位数）。",
    "- 数据里没有出 PACU 的时间（手术事件只有「Transported to PACU/ICU」）。出手术室后第 1 小时记录密集（PACU 监护），2 小时后明显变稀，因此「PACU 之后的病房期」取出手术室 2 小时之后（实施说明）。", "",
    mdt(p13), "", sprintf("X3 的条件（出手术室后 2–24 小时病房期覆盖率 ≥70%%）：%.1f%% → %s。", 100 * cov24, if (cov24 >= 0.7) "**满足，做 X3**" else "**不满足，不做 X3**"), "")

# ---------- 1.4 ----------
io <- as.data.table(arrow::read_parquet(file.path(LOCAL_DIR, "u24b_flow_io_r0.parquet")))
io[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]; io <- merge(io, win[, .(LOG_ID, in_or, out_or)], by = "LOG_ID")[!is.na(t) & t >= in_or & t <= out_or]
io[, item := fcase(grepl("^QBL", toupper(FLO_DISPLAY_NAME)), "QBL", grepl("URINE OUTPUT", toupper(FLO_DISPLAY_NAME)), "尿量", toupper(FLO_DISPLAY_NAME) == "VOLUME", "补液量（Volume）",
                   grepl("BLOOD ADMINISTRATION", toupper(paste(FLO_NAME, FLO_DISPLAY_NAME))), "输血（流程表）", default = NA_character_)]
io[, val := suppressWarnings(as.numeric(MEAS_VALUE))]
mb <- as.data.table(arrow::read_parquet(file.path(LOCAL_DIR, "u24b_meds_blood_r0.parquet")))
mb[, t := parse_dt(MED_ACTION_TIME, "MED_ACTION_TIME")]; mb <- merge(mb, win[, .(LOG_ID, MRN, in_or, out_or)], by = "MRN", allow.cartesian = TRUE)[!is.na(t) & t >= in_or & t <= out_or]
mono <- function(x) { x <- x[order(t)][!is.na(val)]; if (nrow(x) < 2) return(NA); all(diff(x$val) >= 0) }
p14 <- rbindlist(lapply(c("QBL", "尿量", "补液量（Volume）"), function(k) { x <- io[item == k]; m <- x[, .(mono = mono(.SD), n = .N), by = LOG_ID]
  data.table(项目 = k, 有记录的台数 = np(uniqueN(x$LOG_ID), 730), 记录数 = fn(nrow(x)), 数值可解析 = sprintf("%.1f%%", 100 * mean(!is.na(x$val))),
             单位 = paste(head(names(sort(table(x$UNITS), decreasing = TRUE)), 3), collapse = "、"),
             `≥2 条记录的手术中数值随时间不减（提示为累计值）` = if (sum(!is.na(m$mono))) sprintf("%.1f%%", 100 * mean(m$mono, na.rm = TRUE)) else "—") }))
blood_ids <- union(io[item == "输血（流程表）"]$LOG_ID, mb$LOG_ID)
vd <- v[drug %in% c("Phenylephrine", "Ephedrine") & MAR_ACTION_NM != "Canceled Entry"]
vd[, dose := suppressWarnings(as.numeric(ADMIN_SIG))]
p14b <- vd[, .(记录数 = fn(.N), 剂量可解析 = sprintf("%.1f%%", 100 * mean(!is.na(dose))), 单位 = paste(unique(DOSE_UNIT_NM[!is.na(DOSE_UNIT_NM) & DOSE_UNIT_NM != ""]), collapse = "、"),
               用药手术数 = fn(uniqueN(LOG_ID))), keyby = .(药物 = drug, 类型 = fifelse(infusion, "输注", "推注"))]
cov14 <- vapply(c("QBL", "尿量", "补液量（Volume）"), function(k) uniqueN(io[item == k]$LOG_ID) / 730, numeric(1))
add("## 1.4 出血、液体与升压药剂量（R0 队列，出入手术室时间窗内；只报覆盖率与数据形状）", "", mdt(p14), "",
    paste0("- 输血（流程表 Blood Administration 或用药表血制品）：", np(length(blood_ids), 730), "（流程表 ", np(uniqueN(io[item == "输血（流程表）"]$LOG_ID), 730), "；用药表 ", np(uniqueN(mb$LOG_ID), 730), "）"),
    paste0("- X4 的条件（覆盖率 ≥50%）：", paste(sprintf("%s %.1f%% → %s", names(cov14), 100 * cov14, ifelse(cov14 >= 0.5, "做", "不做")), collapse = "；"),
           "。升压药剂量由用药记录算出，未用药者剂量为 0（R0 用药记录覆盖 ≥96%）。"), "",
    "**去氧肾上腺素与麻黄碱的剂量记录**", "", mdt(p14b), "")

# ---------- 1.5 确认人群 ----------
cf <- confirm_cohort(unique(cand$MRN)); stopifnot(!any(cf$MRN %in% cand$MRN))
fl <- as.data.table(arrow::read_parquet(file.path(LOCAL_DIR, "u24b_confirm_flags.parquet")))
stopifnot(setequal(as.data.table(arrow::read_parquet(file.path(LOCAL_DIR, "u24b_confirm_ids.parquet")))$LOG_ID, cf$LOG_ID))
cf[, `:=`(adm2or = as.numeric(difftime(in_or, adm, units = "hours")), ed24 = LOG_ID %in% fl[flag == "ed24"]$LOG_ID,
          map_any = LOG_ID %in% fl[flag %in% c("map_cuff", "map_art")]$LOG_ID, map_art = LOG_ID %in% fl[flag == "map_art"]$LOG_ID)]
cf[, D3 := PATIENT_CLASS_NM %in% "Inpatient Admission" & !is.na(adm2or) & adm2or >= 0 & adm2or <= 24]
cf[, nonelect := ed24 | D3]
vis <- fread(find_file("patient_visit"), select = c("LOG_ID", "dx_name"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)[LOG_ID %in% cf$LOG_ID]
cf[, neo := LOG_ID %in% vis[grepl("NEOPLASM|CANCER|CARCINOMA|MALIGNANT|TUMOR", toupper(dx_name))]$LOG_ID]
cf[, `:=`(death = DISCH_DISP %in% "Expired", post_los = as.numeric(difftime(disch, out_or, units = "days")))]
cf[, nh_r0 := !death & !is.na(DISCH_DISP) & !grepl("^Home", DISCH_DISP)]
rpc <- reop_pairs(cf$LOG_ID); rpc[, keep2 := h2c_keep(rpc)]
cf[, `:=`(reop = LOG_ID %in% rpc$LOG_ID, reop_c = LOG_ID %in% rpc[keep2 == TRUE]$LOG_ID)]
gn <- cf[, .N, by = cat]; cf[, los_grp := fifelse(cat %in% gn[N >= 30]$cat, cat, "其他（<30 合并）")]
n_cf <- nrow(cf)
CATS5 <- c("结直肠", "上消化道", "肝胆胰", "泌尿", "妇科", "其他")
byc <- rbindlist(lapply(CATS5, function(k) { x <- cf[cat == k]
  data.table(大类 = k, 台数 = fn(nrow(x)), 非择期 = fn(sum(x$nonelect)), 肿瘤诊断 = fn(sum(x$neo)), 有术中MAP = fn(sum(x$map_any)), 有动脉MAP = fn(sum(x$map_art)),
             院内死亡 = fn(sum(x$death)), `非回家出院（R0 归类）` = fn(sum(x$nh_r0)), 再次手术 = fn(sum(x$reop)), 回手术室_H2c = fn(sum(x$reop_c))) }))
names_tab <- cf[, .N, by = .(手术名称 = PRIMARY_PROCEDURE_NM, 大类 = cat)][order(-N)]
near <- {
  info_all <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "MRN", "BIRTH_DATE", "PATIENT_CLASS_NM", "PRIMARY_PROCEDURE_NM"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  info_all[, P := toupper(trimws(PRIMARY_PROCEDURE_NM))]
  stem <- "COLECTOMY|PROCTECTOMY|GASTRECTOMY|PANCREATECTOMY|HEPATECTOMY|ESOPHAGECTOMY|CYSTECTOMY|NEPHRECTOMY|HYSTERECTOMY|RESECTION"
  x <- info_all[suppressWarnings(as.numeric(BIRTH_DATE)) >= 18 & PATIENT_CLASS_NM %in% INPT & !MRN %in% cand$MRN & grepl(stem, P) & !conf_match(P)]
  x[, .N, by = .(手术名称 = PRIMARY_PROCEDURE_NM)][order(-N)] }
add("## 1.5 确认人群的规模（只报台数与结局总数；不计算任何暴露，不做任何暴露与结局的分析）", "",
    "- 定义：MOVER 全库成人（≥18 岁）住院手术（PATIENT_CLASS_NM 为 Hospital Inpatient Surgery 或 Inpatient Admission），手术名称整词含 COLECTOMY、PROCTECTOMY、PROCTOCOLECTOMY、GASTRECTOMY、PANCREATECTOMY、PANCREATICODUODENECTOMY、WHIPPLE、HEPATECTOMY、LIVER RESECTION、ESOPHAGECTOMY、SMALL BOWEL RESECTION、BOWEL RESECTION、LOW ANTERIOR RESECTION、ABDOMINOPERINEAL、CYSTECTOMY、NEPHRECTOMY、CYTOREDUCTIVE，或 HYSTERECTOMY 且含 RADICAL 或 ABDOMINAL；排除 R0 队列 730 台的 MRN（与 R0 没有重叠病人）；每人取第一台（按进手术室时间）。",
    "- 非择期 = N2 的 D1 ∪ D3（D1：进手术室前 24 小时内有急诊科生命体征；D3：Inpatient Admission 且入院到进手术室 0–24 小时）。肿瘤诊断 = 该 LOG_ID 的 patient_visit 诊断名称含 NEOPLASM、CANCER、CARCINOMA、MALIGNANT、TUMOR。",
    "- 有术中 MAP / 动脉 MAP：出入手术室时间窗内有该类流程表记录（只判断有无，没有保存或计算任何血压数值）。", "",
    sprintf("**合计 %s 台（%s 名病人）**；非择期 %s，择期 %s；肿瘤诊断 %s，非肿瘤 %s；有术中 MAP %s，有动脉 MAP %s。",
            fn(n_cf), fn(uniqueN(cf$MRN)), np(sum(cf$nonelect), n_cf), np(sum(!cf$nonelect), n_cf), np(sum(cf$neo), n_cf), np(sum(!cf$neo), n_cf), np(sum(cf$map_any), n_cf), np(sum(cf$map_art), n_cf)), "",
    sprintf("结局总数：院内死亡 %s；非回家出院（R0 归类，存活者）%s；同次住院再次手术（主定义）%s；回手术室（H2c 定义）%s；术后住院天数可算（出院不早于出手术室）%s，其所在术式大类 ≥30 台（可按术式算 P75）%s。",
            fn(sum(cf$death)), fn(sum(cf$nh_r0)), fn(sum(cf$reop)), fn(sum(cf$reop_c)), np(sum(!is.na(cf$post_los) & cf$post_los >= 0), n_cf),
            np(sum(!is.na(cf$post_los) & cf$post_los >= 0 & cf$los_grp != "其他（<30 合并）"), n_cf)), "",
    "**按大类**", "", mdt(byc), "",
    sprintf("**按手术名称（共 %d 个名称；前 40 个）**", nrow(names_tab)), "", mdt(head(names_tab, 40)[, .(手术名称, 大类, 台数 = fn(N))]), "",
    sprintf("**供审核：成人住院、非 R0 病人中名称含相关词根但不满足整词规则的手术（前 25 个，共 %d 个名称）**——例如 HEMICOLECTOMY 不含整词 COLECTOMY", nrow(near)), "",
    if (nrow(near)) mdt(head(near, 25)[, .(手术名称, 台数 = fn(N))]) else "（没有）", "")

# ---------- 1.6 H2c ----------
rp <- as.data.table(arrow::read_parquet(file.path(LOCAL_DIR, "u24_reop_mover.parquet"))); rp[, keep2 := h2c_keep(rp)]
kept <- rp[keep2 == TRUE, .(再次手术记录数 = .N, R0手术数 = uniqueN(LOG_ID)), by = .(手术名称 = name2)][order(-再次手术记录数)]
add("## 1.6 回手术室的手术（H2c；R0 队列）", "",
    "- 在 U24 的再次手术配对中，除 U24 敏感性定义已排除的各项外，再排除：名称以 IR 或 GI 开头；或含 INSERTION, DRAIN、THORACENTESIS、PERICARDIOCENTESIS、ECHOCARDIOGRAM、ERCP、SIGMOIDOSCOPY、POUCHOSCOPY、FILTER, INFERIOR VENA CAVA、ASPIRATION BONE MARROW、TUBE CHECK、CYSTOSCOPY。",
    paste0("- 事件（有 ≥1 条保留记录的 R0 手术）：", fn(uniqueN(rp[keep2 == TRUE]$LOG_ID)), " 台（主定义 ", fn(uniqueN(rp$LOG_ID)), "，U24 敏感性 ", fn(uniqueN(rp[minor == FALSE]$LOG_ID)), "）。"), "",
    "**保留的手术名称（供人工审核）**", "", mdt(kept[, .(手术名称, 再次手术记录数 = fn(再次手术记录数), R0手术数 = fn(R0手术数))]), "",
    paste0("- logistf：", if (requireNamespace("logistf", quietly = TRUE)) paste0("已安装 ", as.character(packageVersion("logistf"))) else "**未安装**"))
writeLines(out, file.path(OUT_DIR, "U24b_input_check.md"), useBytes = TRUE)
message("完成：output_safe/U24b_input_check.md")
