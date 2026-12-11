# ============================================================
# U24b 共用函数（2026-10-20；探索性分析）：带起止时间的发作、升压药处理记录、累计分钟的 A/B/C/D 分解、术后无创血压、
#   确认人群（与 R0 无重叠病人；只用于计数，不计算任何暴露）、回手术室的手术（H2c）
# 需先 source：U24 的依赖链与 R/U24_lib.R。不改任何已有函数
# ============================================================
suppressPackageStartupMessages(library(arrow))
W24 <- function(...) paste0("\\b(", paste(c(...), collapse = "|"), ")\\b")

# ---------- 发作（带起止时间）：规则同 R/U24_lib.R::episodes_of（相邻区间首尾相接且都 MAP < thr；长度为 0 的不计） ----------
episodes_full <- function(b, thr = 65) {
  x <- b[, .(LOG_ID, t = as.numeric(t), t_stop = as.numeric(t_stop), low = map < thr, cont = !is.na(t_next) & t_stop == t_next, dur)]
  x[, joined := shift(low, fill = FALSE) & shift(cont, fill = FALSE), by = LOG_ID]
  x[, ep := cumsum(low & !joined), by = LOG_ID]
  x[low == TRUE, .(s = t[1], e = t_stop[.N], len = sum(dur)), by = .(LOG_ID, ep)][len > 0]
}
# 诱导期分钟（D）：MAP < thr 的区间与 [麻醉开始, 麻醉开始 + 30 分钟] 的重叠
induction_minutes <- function(b, an_start, thr = 65, span = 30) {
  x <- merge(b[map < thr, .(LOG_ID, t = as.numeric(t), t_stop = as.numeric(t_stop))], an_start[, .(LOG_ID, a0 = as.numeric(an_s))], by = "LOG_ID")
  x[, ov := pmax(0, pmin(t_stop, a0 + span * 60) - pmax(t, a0)) / 60]
  x[, .(D = sum(ov)), by = LOG_ID]
}

# ---------- 升压药 ----------
# 药物、局麻药排除与时间窗同 R0 敏感性分析 7 / U23；输注 = 剂量单位含 /min 或 /hr，或药名、显示名含 infusion（U23 P1）
# 处理记录（U24b 1.2）：推注的 Given，或输注的 New Bag、Rate Change、Restarted
VASO_RE24 <- "PHENYLEPHRINE|NOREPINEPHRINE|EPHEDRINE|VASOPRESSIN|EPINEPHRINE"
vaso_records <- function(win) {                                                    # win：LOG_ID、MRN、in_or、out_or（POSIXct）
  md <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u23_meds_vaso.parquet")))
  md[, t := parse_dt(MED_ACTION_TIME, "MED_ACTION_TIME")]
  v <- merge(md, win[, .(LOG_ID, MRN, in_or, out_or)], by = "MRN", allow.cartesian = TRUE)[t >= in_or & t <= out_or]
  v <- v[grepl(VASO_RE24, MEDICATION_NM) & !grepl("LIDOCAINE|BUPIVACAINE|ROPIVACAINE", MEDICATION_NM)]
  v[, drug := fcase(grepl("NOREPINEPHRINE", MEDICATION_NM), "Norepinephrine", grepl("PHENYLEPHRINE", MEDICATION_NM), "Phenylephrine",
                    grepl("VASOPRESSIN", MEDICATION_NM), "Vasopressin", grepl("EPHEDRINE", MEDICATION_NM), "Ephedrine", grepl("EPINEPHRINE", MEDICATION_NM), "Epinephrine")]
  v[, infusion := (!is.na(DOSE_UNIT_NM) & grepl("/min|/hr", DOSE_UNIT_NM, ignore.case = TRUE)) | grepl("infusion", MEDICATION_NM, ignore.case = TRUE) |
                  (!is.na(DISPLAY_NAME) & grepl("infusion", DISPLAY_NAME, ignore.case = TRUE))]
  v[, tx := (!infusion & MAR_ACTION_NM == "Given") | (infusion & MAR_ACTION_NM %in% c("New Bag", "Rate Change", "Restarted"))]
  v[, tt := as.numeric(t)]
  v[]
}
# 每次发作的首次处理：处理记录时间在 [发作开始 − 2 分钟, 发作结束 + 5 分钟] 内的第一条；没有则为「未处理」
# ttt = 首次处理 − 发作开始（分钟，可为 −2 至 0 的提前处理，也可大于发作时长）；B = 发作开始到首次处理（截在 [0, 发作时长]），C = 发作时长 − B；未处理时 A = 发作时长
episode_treatment <- function(ep, v) {
  tx <- v[tx == TRUE, .(LOG_ID, tt)]
  e <- copy(ep)[, `:=`(lo = s - 120, hi = e + 300)]
  f <- tx[e, on = .(LOG_ID, tt >= lo, tt <= hi), .(first = if (all(is.na(x.tt))) NA_real_ else min(x.tt, na.rm = TRUE)), by = .EACHI]
  e[, first := f$first]
  e[, treated := !is.na(first)]
  e[, ttt := (first - s) / 60]
  e[, `:=`(A = fifelse(treated, 0, len), B = fifelse(treated, pmin(pmax(ttt, 0), len), 0))]
  e[, C := fifelse(treated, len - B, 0)]
  e[, rec_after := fifelse(treated & first <= e, (e - first) / 60, NA_real_)]     # 处理（在发作结束之前）到恢复的分钟
  e[]
}

# ---------- 术后无创血压（U24b 1.3 / X3） ----------
# 读数：flow_bp_parts 中 RECORD_TYPE = POST-OP、名称不含 ART／A-line 的记录；病房期 = 出手术室 2 小时之后（数据中没有出 PACU 的时间，见实施说明）
postop_nibp <- function(ids, win) {                                               # win：LOG_ID、out_or
  raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)
  raw <- raw[LOG_ID %in% ids & RECORD_TYPE == "POST-OP" & !grepl("ART|A-line", FLO_DISPLAY_NAME, ignore.case = TRUE)]
  bp <- prep_bp_rows(raw)
  sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", bp$MEAS_VALUE)))
  bp[, sbp := fifelse(!is_map & grepl("/", MEAS_VALUE), sys, NA_real_)]
  bp <- merge(bp, win[, .(LOG_ID, out_or)], by = "LOG_ID")
  bp[, h := as.numeric(difftime(t, out_or, units = "hours"))]
  bp[, .(map = if (any(is_map)) median(map[is_map]) else median(map), sbp = if (any(!is.na(sbp))) median(sbp, na.rm = TRUE) else NA_real_), by = .(LOG_ID, t, h)]
}

# ---------- 回手术室的手术（H2c）：在 U24 敏感性定义之外再排除介入、置管、诊断性操作 ----------
REOP_EXCL2 <- "^(IR|GI)\\b|\\b(INSERTION, DRAIN|THORACENTESIS|PERICARDIOCENTESIS|ECHOCARDIOGRAM|ERCP|SIGMOIDOSCOPY|POUCHOSCOPY|FILTER, INFERIOR VENA CAVA|ASPIRATION BONE MARROW|TUBE CHECK|CYSTOSCOPY)\\b"
h2c_keep <- function(rp) !rp$minor & !grepl(REOP_EXCL2, toupper(rp$name2), perl = TRUE)

# ---------- 确认人群（U24b 1.5）：只用于台数与结局总数；不计算任何暴露 ----------
CONF_TERMS <- c("COLECTOMY", "PROCTECTOMY", "PROCTOCOLECTOMY", "GASTRECTOMY", "PANCREATECTOMY", "PANCREATICODUODENECTOMY", "WHIPPLE", "HEPATECTOMY", "LIVER RESECTION",
                "ESOPHAGECTOMY", "SMALL BOWEL RESECTION", "BOWEL RESECTION", "LOW ANTERIOR RESECTION", "ABDOMINOPERINEAL", "CYSTECTOMY", "NEPHRECTOMY", "CYTOREDUCTIVE")
conf_match <- function(P) grepl(W24(CONF_TERMS), P, perl = TRUE) | (grepl(W24("HYSTERECTOMY"), P, perl = TRUE) & grepl(W24("RADICAL", "ABDOMINAL"), P, perl = TRUE))
conf_category <- function(P) fcase(grepl(W24("CYTOREDUCTIVE"), P, perl = TRUE), "其他",
  grepl(W24("PANCREATECTOMY", "PANCREATICODUODENECTOMY", "WHIPPLE", "HEPATECTOMY", "LIVER RESECTION"), P, perl = TRUE), "肝胆胰",
  grepl(W24("GASTRECTOMY", "ESOPHAGECTOMY"), P, perl = TRUE), "上消化道",
  grepl(W24("COLECTOMY", "PROCTECTOMY", "PROCTOCOLECTOMY", "LOW ANTERIOR RESECTION", "ABDOMINOPERINEAL", "BOWEL RESECTION", "SMALL BOWEL RESECTION"), P, perl = TRUE), "结直肠",
  grepl(W24("CYSTECTOMY", "NEPHRECTOMY"), P, perl = TRUE), "泌尿", grepl(W24("HYSTERECTOMY"), P, perl = TRUE), "妇科", default = "其他")
INPT <- c("Hospital Inpatient Surgery", "Inpatient Admission")
confirm_cohort <- function(r0_mrns) {
  info <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "MRN", "BIRTH_DATE", "PATIENT_CLASS_NM", "PRIMARY_PROCEDURE_NM", "IN_OR_DTTM", "OUT_OR_DTTM",
                                                                   "HOSP_ADMSN_TIME", "HOSP_DISCH_TIME", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  info[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), P = toupper(trimws(PRIMARY_PROCEDURE_NM)))]
  x <- info[!is.na(age) & age >= 18 & PATIENT_CLASS_NM %in% INPT & !MRN %in% r0_mrns & conf_match(P)]
  x[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), adm = parse_dt(HOSP_ADMSN_TIME, "HOSP_ADMSN_TIME"),
           disch = parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME"))]
  x <- x[!is.na(in_or)]
  setorder(x, MRN, in_or, LOG_ID); x <- x[!duplicated(MRN)]
  x[, cat := conf_category(P)][]
}
