# ============================================================
# C0 共用函数（2026-10-20 夜；确认人群的暴露提取，不含结局）
# 确认人群定义（作者夜间任务 v2，Claude 决定、作者授权）：沿用 R0 建队列时识别胃肠大手术的规则（02_feasibility.R 第 40–51 行：
#   同一组手术名称规则与五个术式类别，含 02 的排除词），去掉「消化道恶性肿瘤诊断」条件；排除 R0 队列 730 名病人（按 MRN）、
#   减重手术（名称整词含 SLEEVE、BYPASS、BARIATRIC 或 ROUX-EN-Y GASTRIC）、移植与活体供体手术（整词 TRANSPLANT…、DONOR、PROCUREMENT）、年龄 <18；
#   其余 R0 排除条件照用（04：术中血压数据合格、无透析／终末期肾病诊断、每名患者保留首次符合条件的手术），与肿瘤有关的条件不用
# 诊断定义（合并症、透析／终末期肾病、消化道恶性肿瘤）逐字复制自 02_feasibility.R 与 04_outcomes_covariates.R
# 严禁：读取 DISCH_DISP、LOS、HOSP_DISCH_TIME（本文件读 patient_information 时只选所需列，不含这三列）
# ============================================================
UC0_INFO_COLS <- c("LOG_ID", "MRN", "BIRTH_DATE", "SEX", "ASA_RATING_C", "PATIENT_CLASS_NM", "PRIMARY_PROCEDURE_NM", "SURGERY_DATE",
                   "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "AN_STOP_DATETIME", "HOSP_ADMSN_TIME")
stopifnot(!any(c("DISCH_DISP", "LOS", "HOSP_DISCH_TIME") %in% UC0_INFO_COLS))
# 02_feasibility.R 第 40–48 行（原样）
UC0_PROC_GROUPS <- list(
  "食管" = "esophagectomy|esophagogastrectomy|ivor lewis|mckeown",
  "胃"   = "gastrectomy",
  "胰腺" = "pancreaticoduodenectomy|whipple|pancreatectomy",
  "肝胆" = "hepatectomy|hepatic lobectomy|liver resection|radical cholecystectomy|bile duct excision",
  "结直肠" = "colectomy|sigmoidectomy|low anterior|abdominoperineal|proctectomy|proctocolectomy|rectal resection|resection, (colon|rectum|rectosigmoid)"
)
UC0_PROC_EXCL <- "sleeve|bariatric|gastric bypass|roux-en-y gastric|closure, (ileostomy|colostomy)|takedown"
UC0_BARIATRIC <- "\\b(SLEEVE|BYPASS|BARIATRIC|ROUX-EN-Y GASTRIC)\\b"
UC0_TRANSPLANT <- "\\b(TRANSPLANT[A-Z]*|DONOR|PROCUREMENT)\\b"
# 02_feasibility.R 第 61–66 行（原样）
UC0_GI_ICD10 <- "^C(1[5-9]|2[0-6])"; UC0_GI_ICD9 <- "^15[0-79]"
UC0_GI_NAME <- paste0("malignant neoplasm.*(esoph|stomach|gastr|small intestine|duoden|colon|cecum|rect|sigmoid|anus|anal|liver|hepat|bile|biliary|gallbladder|pancrea|ampulla|appendix)",
                      "|hepatocellular carcinoma|cholangiocarcinoma",
                      "|(adenocarcinoma|carcinoma|cancer) of (the )?(esoph|stomach|colon|rect|anus|liver|pancrea)")
UC0_GI_EXCL <- "secondary|history of|family history|metasta.* to|benign|carcinoma in situ|neoplasm of uncertain"
# 04_outcomes_covariates.R 第 76–106 行（原样）
UC0_DX_DEF <- list(
  esrd = list(code = "^5856|^V4511|^V56|^N186|^Z992|^Z49",
    name = "end stage renal|end-stage renal|\\besrd\\b|dialysis status|dependence on (renal )?dialysis|hemodialysis|peritoneal dialysis|encounter for dialysis|renal dialysis",
    excl = "injur|accident|collision|occupant|rider|pedestrian|cyclist|without"),
  htn = list(code = "^40[1-5]|^I1[0-35]", name = "hypertension|hypertensive",
    excl = "pulmonary hypert|portal hypert|intracranial hypert|ocular hypert|gestational|pregnan|preeclampsia|white coat|without hypertension"),
  dm = list(code = "^250|^E0[89]|^E1[013]", name = "diabet", excl = "insipidus|prediabet|pre-diabet|gestational|without diabet|borderline|screening"),
  ckd = list(code = "^585|^403[019]1|^404[019][23]|^N18|^I1[23]", name = "chronic kidney disease|chronic renal (failure|insufficiency|disease)|\\bckd\\b|end stage renal|end-stage renal|\\besrd\\b",
    excl = "without chronic kidney"),
  hf = list(code = "^428|^402[019]1|^404[019][13]|^I50|^I110|^I13[02]", name = "heart failure|cardiac failure", excl = "without heart failure"),
  anemia = list(code = "^28[0-5]|^D5[0-9]|^D6[0-4]", name = "anemia|anaemia", excl = "trait|without anemia|screening"))
uc0_dx_hit <- function(x, def) (grepl(def$code, x$code) | grepl(def$name, x$nm)) & !grepl(def$excl, x$nm) & !grepl("family history|\\bfh\\b", x$nm)
uc0_read_dx <- function(pattern) {
  f <- find_file(pattern); hdr <- names(fread(f, nrows = 0)); keep <- hdr[tolower(hdr) %in% c("log_id", "mrn", "diagnosis_code", "dx_name")]
  x <- fread(f, select = keep, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE); setnames(x, tolower(names(x)))
  x[, code := toupper(gsub("[^A-Za-z0-9]", "", diagnosis_code))]; x[is.na(code), code := ""]
  x[, nm := tolower(dx_name)]; x[is.na(nm), nm := ""]; x }

# 候选：名称规则 + 排除（不含血压合格、透析与每人首台，这三步在算出暴露之后按 R0 的顺序做）
uc0_candidates <- function(r0_mrns) {
  info <- unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  pn <- tolower(info$PRIMARY_PROCEDURE_NM); P <- toupper(info$PRIMARY_PROCEDURE_NM)
  info[, proc_group := NA_character_]
  for (g in names(UC0_PROC_GROUPS)) info[is.na(proc_group) & grepl(UC0_PROC_GROUPS[[g]], pn) & !grepl(UC0_PROC_EXCL, pn), proc_group := g]
  info[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), bariatric = grepl(UC0_BARIATRIC, P, perl = TRUE), transplant = grepl(UC0_TRANSPLANT, P, perl = TRUE))]
  g <- info[!is.na(proc_group)]
  flow <- data.table(步骤 = "胃肠大手术（R0 的名称规则与 02 的排除词；不论良恶性）", 手术数 = nrow(g), 患者数 = uniqueN(g$MRN))
  st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
  g <- st(g[!MRN %in% r0_mrns], "排除 R0 队列的病人（按 MRN）")
  g <- st(g[bariatric == FALSE], "排除减重手术（SLEEVE、BYPASS、BARIATRIC、ROUX-EN-Y GASTRIC）")
  g <- st(g[transplant == FALSE], "排除移植与活体供体手术（TRANSPLANT…、DONOR、PROCUREMENT）")
  g <- st(g[(age >= 18) %in% TRUE], "年龄 ≥18 岁")
  list(d = g, flow = flow)
}
# 协变量与诊断（04 的写法）；肿瘤：02 的候选定义（本次就诊 LOG_ID 或病人任何诊断记录 MRN）与 04 的 dx_visit_cancer（本次就诊）
uc0_covariates <- function(d) {
  dx_v <- uc0_read_dx("patient_visit")[log_id %in% d$LOG_ID | mrn %in% d$MRN]; dx_h <- uc0_read_dx("patient_history")[mrn %in% d$MRN]
  for (k in names(UC0_DX_DEF)) { ids_log <- unique(dx_v[log_id %in% d$LOG_ID][uc0_dx_hit(dx_v[log_id %in% d$LOG_ID], UC0_DX_DEF[[k]])]$log_id)
    ids_mrn <- unique(dx_h[uc0_dx_hit(dx_h, UC0_DX_DEF[[k]])]$mrn)
    d[, (paste0("dx_", k)) := as.integer(LOG_ID %in% ids_log | MRN %in% ids_mrn)] }
  gi_hit <- function(x) (grepl(UC0_GI_ICD10, x$code) | grepl(UC0_GI_ICD9, x$code) | grepl(UC0_GI_NAME, x$nm)) & !grepl(UC0_GI_EXCL, x$nm)
  v_hit <- dx_v[gi_hit(dx_v)]; h_hit <- dx_h[gi_hit(dx_h)]
  d[, `:=`(neo_visit = as.integer(LOG_ID %in% v_hit$log_id), neo_patient = as.integer(MRN %in% c(h_hit$mrn, v_hit$mrn)))]
  d[, neo_r0 := as.integer(neo_visit == 1 | neo_patient == 1)]
  d[, female := fifelse(SEX == "Female", 1L, fifelse(SEX == "Male", 0L, NA_integer_))]
  d[, asa := suppressWarnings(as.integer(as.numeric(ASA_RATING_C)))][asa == 6, asa := NA]
  d[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
  d[, pnU := toupper(PRIMARY_PROCEDURE_NM)][, mis := as.integer(grepl("LAPAROSCOP|ROBOT", pnU) & !grepl("LAPAROTOMY", pnU))]
  d[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
  d[]
}
# 时间窗（03 第 117–129 行）：入手术室到出手术室；缺失时用麻醉起止
uc0_windows <- function(d) {
  d[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), an_s = parse_dt(AN_START_DATETIME, "AN_START_DATETIME"),
           an_e = parse_dt(AN_STOP_DATETIME, "AN_STOP_DATETIME"), adm = parse_dt(HOSP_ADMSN_TIME, "HOSP_ADMSN_TIME"))]
  d[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
  d[, win_end := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
  d[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]
  d[, case_min := as.numeric(difftime(win_end, win_start, units = "mins"))]
  d[]
}
