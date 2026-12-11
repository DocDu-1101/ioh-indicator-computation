# ============================================================
# C0b 共用函数（2026-10-21；扩大确认人群的暴露提取，不含结局）。需先 source R/UC0_lib.R（沿用其诊断定义、协变量与时间窗）
# 人群（作者 C0b-1）：C0 的胃肠大手术（02 的名称规则与排除词）加上：
#   泌尿：CYSTECTOMY、NEPHRECTOMY、NEPHROURETERECTOMY、PROSTATECTOMY 且含 RADICAL；
#   妇科：HYSTERECTOMY 且含 ABDOMINAL 或 RADICAL；盆腔廓清（EXENTERATION 且含 PELVIS／PELVIC；保守处理：不含眼眶廓清）；CYTOREDUCTIVE、DEBULKING；
#   其他：RETROPERITONEAL 且含 RESECTION 或 EXCISION；HIPEC
#   名称规则一律整词、不分大小写；归类顺序：胃肠（02）→ 泌尿 → 妇科 → 其他
# 排除：R0 队列病人（MRN）、减重手术、移植（TRANSPLANT…）、活体供体（DONOR）、门诊手术（PATIENT_CLASS_NM = Hospital Outpatient Surgery）、年龄 <18；
#   其余 R0 合格条件（术中血压合格、无透析／终末期肾病、每人首台）在算出暴露后按 04 的顺序做
# 肿瘤诊断：R0 的消化道恶性肿瘤定义（02）之外，另设「任何恶性肿瘤」（本次就诊 LOG_ID 或病人任何诊断记录 MRN），因为扩大人群含泌尿与妇科手术
# 严禁：读取 DISCH_DISP、LOS、HOSP_DISCH_TIME（只选 UC0_INFO_COLS）
# ============================================================
UC0B_W <- function(...) paste0("\\b(", paste(c(...), collapse = "|"), ")\\b")
uc0b_category <- function(P, pn) {
  gi <- rep(NA_character_, length(P))
  for (g in names(UC0_PROC_GROUPS)) gi[is.na(gi) & grepl(UC0_PROC_GROUPS[[g]], pn) & !grepl(UC0_PROC_EXCL, pn)] <- g
  uro <- grepl(UC0B_W("CYSTECTOMY", "NEPHRECTOMY", "NEPHROURETERECTOMY"), P, perl = TRUE) | (grepl(UC0B_W("PROSTATECTOMY"), P, perl = TRUE) & grepl(UC0B_W("RADICAL"), P, perl = TRUE))
  gyn <- (grepl(UC0B_W("HYSTERECTOMY"), P, perl = TRUE) & grepl(UC0B_W("ABDOMINAL", "RADICAL"), P, perl = TRUE)) |
         (grepl(UC0B_W("EXENTERATION"), P, perl = TRUE) & grepl(UC0B_W("PELVIS", "PELVIC"), P, perl = TRUE)) | grepl(UC0B_W("CYTOREDUCTIVE", "DEBULKING"), P, perl = TRUE)
  oth <- (grepl(UC0B_W("RETROPERITONEAL"), P, perl = TRUE) & grepl(UC0B_W("RESECTION", "EXCISION"), P, perl = TRUE)) | grepl(UC0B_W("HIPEC"), P, perl = TRUE)
  big <- fifelse(!is.na(gi), "胃肠", fifelse(uro, "泌尿", fifelse(gyn, "妇科", fifelse(oth, "其他", NA_character_))))
  list(big = big, sub = fifelse(!is.na(gi), gi, big))
}
uc0b_candidates <- function(r0_mrns) {
  info <- unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  P <- toupper(info$PRIMARY_PROCEDURE_NM); pn <- tolower(info$PRIMARY_PROCEDURE_NM)
  cg <- uc0b_category(P, pn); info[, `:=`(big = cg$big, proc_group = cg$sub)]
  info[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), bariatric = grepl(UC0_BARIATRIC, P, perl = TRUE),
              transplant = grepl("\\bTRANSPLANT[A-Z]*\\b|\\bPROCUREMENT\\b", P, perl = TRUE), donor = grepl("\\bDONOR\\b", P, perl = TRUE))]
  g <- info[!is.na(big)]
  flow <- data.table(步骤 = "腹盆腔大手术（胃肠：R0 的名称规则；泌尿、妇科、其他：C0b 的名称规则）", 手术数 = nrow(g), 患者数 = uniqueN(g$MRN))
  st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
  g <- st(g[!MRN %in% r0_mrns], "排除 R0 队列的病人（按 MRN）")
  g <- st(g[bariatric == FALSE], "排除减重手术")
  g <- st(g[transplant == FALSE], "排除移植手术（TRANSPLANT…、PROCUREMENT）")
  g <- st(g[donor == FALSE], "排除活体供体手术（DONOR）")
  g <- st(g[!PATIENT_CLASS_NM %in% "Hospital Outpatient Surgery"], "排除门诊手术（Hospital Outpatient Surgery）")
  g <- st(g[(age >= 18) %in% TRUE], "年龄 ≥18 岁")
  list(d = g, flow = flow)
}
# 任何恶性肿瘤（ICD-9 140–208、ICD-10 C00–C96，或诊断名称；排除既往史、家族史、良性、原位、性质未定、筛查）
UC0B_ANY_ICD <- "^1[4-9][0-9]|^20[0-8]|^C[0-8][0-9]|^C9[0-6]"
UC0B_ANY_NAME <- "malignant|carcinoma|cancer|sarcoma|lymphoma|leukemia|leukaemia|myeloma|melanoma|neoplasm debulking"
UC0B_ANY_EXCL <- "history of|family history|benign|in situ|uncertain|screening|carcinoma in situ"
uc0b_any_malignancy <- function(d) {
  dx_v <- uc0_read_dx("patient_visit")[log_id %in% d$LOG_ID | mrn %in% d$MRN]; dx_h <- uc0_read_dx("patient_history")[mrn %in% d$MRN]
  hit <- function(x) (grepl(UC0B_ANY_ICD, x$code) | grepl(UC0B_ANY_NAME, x$nm)) & !grepl(UC0B_ANY_EXCL, x$nm)
  v <- dx_v[hit(dx_v)]; h <- dx_h[hit(dx_h)]
  d[, `:=`(neo_any_visit = as.integer(LOG_ID %in% v$log_id), neo_any = as.integer(LOG_ID %in% v$log_id | MRN %in% c(v$mrn, h$mrn)))]
  d[]
}
