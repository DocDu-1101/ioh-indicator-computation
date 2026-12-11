# ============================================================
# C0b r3（2026-10-21 17:40 作者指令「C0b r3：登记前的人群与协变量定稿」；不含结局）。需先 source R/UC0_lib.R、R/UC0b_lib.R、R/UC0b2_lib.R
# 相对 r2 的改动（作者授权 Claude 决定）：
#   1 前列腺切除：名称含 PROSTATECTOMY，且不含 TRANSURETHRAL、SIMPLE；名称含 SUPRAPUBIC 而不含 RADICAL 的也排除（次全／单纯前列腺切除）
#   2 「任何恶性肿瘤」的排除词加 hypertens 与 increased cancer syndrome
#   3 术式固定为 8 组：结直肠、上消化道、肝胆胰（肝胆并入胰腺）、膀胱切除、肾或肾输尿管切除、前列腺切除、子宫切除、廓清/减灭/HIPEC
# 其余名称规则、归类顺序与排除步骤与 r2 完全相同（复制；r1、r2 文件不改）
# 严禁：读取 DISCH_DISP、LOS、HOSP_DISCH_TIME（只选 UC0_INFO_COLS）
# ============================================================
uc0b3_prostatectomy <- function(P) uc0b2_prostatectomy(P) & !(grepl(UC0B_W("SUPRAPUBIC"), P, perl = TRUE) & !grepl(UC0B_W("RADICAL"), P, perl = TRUE))
uc0b3_category <- function(P, pn) {
  gi <- rep(NA_character_, length(P))
  for (g in names(UC0_PROC_GROUPS)) gi[is.na(gi) & grepl(UC0_PROC_GROUPS[[g]], pn) & !grepl(UC0_PROC_EXCL, pn)] <- g
  uro <- grepl(UC0B_W("CYSTECTOMY", "NEPHRECTOMY", "NEPHROURETERECTOMY"), P, perl = TRUE) | uc0b3_prostatectomy(P)          # r3：前列腺切除的规则
  gyn <- (grepl(UC0B_W("HYSTERECTOMY"), P, perl = TRUE) & grepl(UC0B_W("ABDOMINAL", "RADICAL"), P, perl = TRUE)) |
         (grepl(UC0B_W("EXENTERATION"), P, perl = TRUE) & grepl(UC0B_W("PELVIS", "PELVIC"), P, perl = TRUE)) | grepl(UC0B_W("CYTOREDUCTIVE", "DEBULKING"), P, perl = TRUE)
  oth <- (grepl(UC0B_W("RETROPERITONEAL"), P, perl = TRUE) & grepl(UC0B_W("RESECTION", "EXCISION"), P, perl = TRUE)) | grepl(UC0B_W("HIPEC"), P, perl = TRUE)
  big <- fifelse(!is.na(gi), "胃肠", fifelse(uro, "泌尿", fifelse(gyn, "妇科", fifelse(oth, "其他", NA_character_))))
  list(big = big, sub = fifelse(!is.na(gi), gi, big))
}
uc0b3_candidates <- function(r0_mrns) {                                           # 与 uc0b2_candidates 相同，只换归类函数
  info <- unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  P <- toupper(info$PRIMARY_PROCEDURE_NM); pn <- tolower(info$PRIMARY_PROCEDURE_NM)
  cg <- uc0b3_category(P, pn); info[, `:=`(big = cg$big, proc_group = cg$sub)]
  info[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), bariatric = grepl(UC0_BARIATRIC, P, perl = TRUE),
              transplant = grepl("\\bTRANSPLANT[A-Z]*\\b|\\bPROCUREMENT\\b", P, perl = TRUE), donor = grepl("\\bDONOR\\b", P, perl = TRUE))]
  g <- info[!is.na(big)]
  flow <- data.table(步骤 = "腹盆腔大手术（胃肠：R0 的名称规则；泌尿、妇科、其他：C0b 的名称规则；前列腺切除用 r3 规则）", 手术数 = nrow(g), 患者数 = uniqueN(g$MRN))
  st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
  g <- st(g[!MRN %in% r0_mrns], "排除 R0 队列的病人（按 MRN）")
  g <- st(g[bariatric == FALSE], "排除减重手术")
  g <- st(g[transplant == FALSE], "排除移植手术（TRANSPLANT…、PROCUREMENT）")
  g <- st(g[donor == FALSE], "排除活体供体手术（DONOR）")
  g <- st(g[!PATIENT_CLASS_NM %in% "Hospital Outpatient Surgery"], "排除门诊手术（Hospital Outpatient Surgery）")
  g <- st(g[(age >= 18) %in% TRUE], "年龄 ≥18 岁")
  list(d = g, flow = flow)
}
# 术式 8 组（固定；不再按台数合并）。泌尿按膀胱 → 肾 → 前列腺；妇科中廓清、减灭先于子宫切除；「其他」（腹膜后切除、HIPEC）归廓清/减灭/HIPEC
G8 <- c("结直肠", "上消化道", "肝胆胰", "膀胱切除", "肾或肾输尿管切除", "前列腺切除", "子宫切除", "廓清/减灭/HIPEC")
uc0b3_group8 <- function(P, proc_group, big) {
  fcase(proc_group == "结直肠", G8[1], proc_group %in% c("胃", "食管"), G8[2], proc_group %in% c("胰腺", "肝胆"), G8[3],
        big == "泌尿" & grepl(UC0B_W("CYSTECTOMY"), P, perl = TRUE), G8[4], big == "泌尿" & grepl(UC0B_W("NEPHRECTOMY", "NEPHROURETERECTOMY"), P, perl = TRUE), G8[5],
        big == "泌尿" & uc0b3_prostatectomy(P), G8[6], big == "妇科" & grepl(UC0B_W("EXENTERATION", "CYTOREDUCTIVE", "DEBULKING"), P, perl = TRUE), G8[8],
        big == "妇科" & grepl(UC0B_W("HYSTERECTOMY"), P, perl = TRUE), G8[7], big == "其他", G8[8], default = "未归入")
}
# 「任何恶性肿瘤」r3：命中规则同 R/UC0b_lib.R，排除词加 hypertens、increased cancer syndrome
UC0B3_ANY_EXCL <- paste0(UC0B_ANY_EXCL, "|hypertens|increased cancer syndrome")
uc0b3_any_malignancy <- function(d) {
  dx_v <- uc0_read_dx("patient_visit")[log_id %in% d$LOG_ID | mrn %in% d$MRN]; dx_h <- uc0_read_dx("patient_history")[mrn %in% d$MRN]
  hit <- function(x) (grepl(UC0B_ANY_ICD, x$code) | grepl(UC0B_ANY_NAME, x$nm)) & !grepl(UC0B3_ANY_EXCL, x$nm)
  v <- dx_v[hit(dx_v)]; h <- dx_h[hit(dx_h)]
  d[, `:=`(neo_any3_visit = as.integer(LOG_ID %in% v$log_id), neo_any3 = as.integer(LOG_ID %in% v$log_id | MRN %in% c(v$mrn, h$mrn)))]
  d[]
}
