# ============================================================
# U27c 第一部分（作者指令 2026-10-22 11:10）：人群 C（r3，1,690 人）与 N1、N2、N3、N4／N5 人群的重叠——只看成员身份
#   N1、N2、N3 当时没有保存 ID 列表：按原脚本（C:/mover/N1_timing_feasibility/N1_timing_feasibility.R、N2_offhours_feasibility.R）的人群定义逐字重建，
#   并用当时报告中的台数核对（N1 B1–B3；N2 第 1 节基础人群、第 2 节 D1、D3、D1 ∪ D3）；N3 的人群 = N2 的基础人群（N3 脚本第 6 行）
#   N4／N5：读本机的 N4_split.csv（MRN → 半数）与 N4_base.rds（同 R/UC0b3_exposure.R）
# 规则：不读、不算、不连接任何结局（patient_information 只读下列 10 列，没有 DISCH_DISP、LOS、HOSP_DISCH_TIME、ICU_ADMIN_FLAG；不读 N4_outcomes.rds）；
#   不计算任何低血压分钟数、BP-03 状态或标记比例（流程表只找急诊科生命体征记录的有无）。计数 1–10 写 <11，0 写 0
# 输出：output_safe/U27c_overlap.md（只有计数），供 R/U27c_facts.R 并入 output_safe/U27c_code_facts.md
# ============================================================
source("config.R")
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fn <- function(n) vapply(n, function(x) if (is.na(x)) "NA" else if (x == 0) "0" else fmt_n(x), "")
retry <- function(f, what, n = 3) { for (a in 1:n) { r <- tryCatch(f(), error = function(e) { say(what, " 出错（第 ", a, " 次）：", conditionMessage(e)); NULL })
  if (!is.null(r)) return(r); invisible(gc()); Sys.sleep(5) }; stop(what, "：", n, " 次都失败") }
EMR <- dirname(find_file("patient_information")); FLOW <- file.path(DATA_DIR, "MOVER", "extracted", "Epic_flowsheets_cleaned")
N4_LOCAL <- "C:/mover/N1_timing_feasibility/local"
# 与 N2 的 parse_dt 相同的行为：一批里没有任何非空时间时返回 NA（config.R 的 parse_dt 在这种情况下报错）
pdt <- function(x) if (!any(!is.na(x) & x != "")) as.POSIXct(rep(NA_real_, length(x)), origin = "1970-01-01", tz = "UTC") else parse_dt(x, "RECORDED_TIME")

# ---------- 人群 C ----------
cid <- fread(file.path(LOCAL_DIR, "C0b3_confirm_ids.csv"), colClasses = "character"); stopifnot(nrow(cid) == 1690, !anyDuplicated(cid$MRN))
cx <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"), col_select = c("LOG_ID", "g8", "D1", "D3", "in_n4", "n4_half", "in_n5")))
cid <- merge(cid, cx, by = "LOG_ID"); stopifnot(nrow(cid) == 1690)

# ---------- patient_information（只读 10 列；按 LOG_ID 去重保留第一行，与 N1、N2 的 unique(info0, by = "LOG_ID") 相同） ----------
say("patient_information")
info <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "MRN", "BIRTH_DATE", "PRIMARY_PROCEDURE_NM", "IN_OR_DTTM", "HOSP_ADMSN_TIME", "PATIENT_CLASS_NM",
                                                                  "PRIMARY_ANES_TYPE_NM", "ASA_RATING_C", "ASA_RATING"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
stopifnot(nrow(info) == 64354)                                                     # N1、N2 报告：64,354 个 LOG_ID
info[, `:=`(inor = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), adm = parse_dt(HOSP_ADMSN_TIME, "HOSP_ADMSN_TIME"), age = suppressWarnings(as.numeric(BIRTH_DATE)))]

# ---------- N1（N1_timing_feasibility.R 第 104–146 行，逐字照搬人群部分） ----------
say("N1")
ad <- info[!is.na(age) & age >= 18 & !is.na(inor)]
ad[, PN := toupper(PRIMARY_PROCEDURE_NM)]
ad[, `:=`(n_appx = grepl("APPENDECTOMY", PN), n_chole = grepl("CHOLECYSTECTOMY", PN),
          n_sbo = grepl("LYSIS OF ADHESIONS|ENTEROLYSIS|BOWEL RESECTION|LAPAROTOMY, EXPLORATORY", PN) & !grepl("TRAUMA", PN))]
first_of <- function(flag) { x <- ad[get(flag) == TRUE]; setorder(x, MRN, inor, LOG_ID); x[!duplicated(MRN)] }
C1 <- lapply(c(appx = "n_appx", chole = "n_chole", sbo = "n_sbo"), first_of)
visit <- fread(file.path(EMR, "patient_visit.csv"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
visit[, `:=`(code = toupper(trimws(diagnosis_code)), nm = toupper(dx_name))]
icd9_3 <- function(code) suppressWarnings(fifelse(grepl("^[0-9]{3}", code), as.integer(substr(code, 1, 3)), NA_integer_))
visit[, c3 := icd9_3(code)]
DX <- list(
  appx = function(v) (!is.na(v$c3) & v$c3 %in% 540:542) | grepl("APPENDICITIS", v$nm),
  chole = function(v) (!is.na(v$c3) & v$c3 %in% 574:575) | grepl("CHOLECYSTITIS|CHOLELITHIASIS|CHOLEDOCHOLITHIASIS", v$nm),
  sbo = function(v) (!is.na(v$c3) & v$c3 == 560 & v$code != "560.1") | (grepl("OBSTRUCTION", v$nm) & grepl("BOWEL|INTESTIN|ADHESION", v$nm)))
COH <- c(appx = "阑尾", chole = "胆囊", sbo = "肠梗阻相关")
COH2 <- lapply(names(COH), function(k) { x <- C1[[k]]; vx <- visit[LOG_ID %in% x$LOG_ID]; x[LOG_ID %in% unique(vx[DX[[k]](vx)]$LOG_ID)] }); names(COH2) <- names(COH)
n1_chk <- c(vapply(C1, nrow, 0L), vapply(COH2, nrow, 0L)); n1_ok <- identical(unname(n1_chk), c(543L, 1364L, 876L, 499L, 1036L, 63L))
if (!n1_ok) stop("N1 队列没有重现：", paste(n1_chk, collapse = " "))
rm(visit); invisible(gc())

# ---------- N2 基础人群与 D3（N2_offhours_feasibility.R 第 66–112 行，逐字照搬人群部分） ----------
say("N2 基础人群")
ev <- fread(file.path(EMR, "patient_procedure events.csv"), select = c("LOG_ID", "EVENT_DISPLAY_NAME", "EVENT_TIME"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
ev[, nmU := toupper(EVENT_DISPLAY_NAME)]
ELEC <- c("Hospital Outpatient Surgery", "Hospital Inpatient Surgery")
a2 <- info[!is.na(age) & age >= 18 & !is.na(inor)]; a2[, PN := toupper(trimws(PRIMARY_PROCEDURE_NM))]
W <- function(...) paste0("\\b(", paste(c(...), collapse = "|"), ")\\b")
RX <- list(card = W("CORONARY", "VALVE", "CARDIOPULMONARY BYPASS", "AORTIC VALVE", "MITRAL"),
           ob = W("CESAREAN", "DELIVERY", "CERCLAGE", "LABOR"),
           nor = W("ENDOSCOPY", "COLONOSCOPY", "BRONCHOSCOPY", "ELECTROCONVULSIVE", "INTERVENTIONAL RADIOLOGY", "EGD", "MRI", "CT"))
DC_EXACT <- "DILATION AND CURETTAGE"
cpb_ids <- unique(ev[nmU == "CV BYPASS INITIATED"]$LOG_ID)
ect_ids <- unique(ev[grepl("\\bECT\\b", nmU, perl = TRUE)]$LOG_ID); rm(ev)
anes_grp <- function(a) { u <- toupper(a)
  fcase(grepl("^GENERAL", u), "全麻", grepl("REGIONAL|EPIDURAL|SPINAL", u), "区域麻醉（含椎管内）", grepl("MONITORED ANESTHESIA|SEDATION", u), "MAC 或镇静", default = "其他或缺失") }
a2[, `:=`(ag = anes_grp(PRIMARY_ANES_TYPE_NM),
          x_card = grepl(RX$card, PN, perl = TRUE) | LOG_ID %in% cpb_ids,
          x_ob = grepl(RX$ob, PN, perl = TRUE) | PN %in% DC_EXACT,
          x_nor = grepl(RX$nor, PN, perl = TRUE) | LOG_ID %in% ect_ids,
          x_asa6 = suppressWarnings(as.numeric(ASA_RATING_C)) %in% 6 | toupper(ASA_RATING) %in% "BRAIN DEAD")]
a2[, `:=`(x_mac = ag == "MAC 或镇静", x_oth = ag == "其他或缺失")]
base <- a2[!(x_card | x_ob | x_nor | x_asa6 | x_mac | x_oth)]
base[, adm2or := as.numeric(difftime(inor, adm, units = "hours"))]
base[, D3 := !PATIENT_CLASS_NM %in% ELEC & !is.na(adm2or) & adm2or >= 0 & adm2or <= 24]
n2_base_ok <- nrow(base) == 48290 && uniqueN(base$MRN) == 34080 && sum(base$D3) == 6679
if (!n2_base_ok) stop("N2 基础人群或 D3 没有重现：", nrow(base), " / ", uniqueN(base$MRN), " / ", sum(base$D3))

# ---------- N2 的 D1：19 个流程表文件逐个流式扫描急诊科生命体征（同 N2 第 114–153 行的 D1 部分；只判断有无） ----------
say("N2 的 D1：扫描流程表")
KED <- "\\bED (TECH )?VITALS\\b"; RE_ED_A <- "(?i)\\bED (TECH )?VITALS\\b"
winA <- base[, .(LOG_ID, inor)]; setkey(winA, LOG_ID); ids_b <- base$LOG_ID
fsl <- list.files(FLOW, "\\.csv$", full.names = TRUE); fsl <- fsl[order(file.size(fsl))]; stopifnot(length(fsl) == 19)
types <- arrow::schema(LOG_ID = utf8(), MRN = utf8(), FLO_NAME = utf8(), FLO_DISPLAY_NAME = utf8(), RECORD_TYPE = utf8(), RECORDED_TIME = utf8(), MEAS_VALUE = utf8(), UNITS = utf8())
scan_file <- function(f) {
  ds <- open_dataset(f, format = "csv", read_options = csv_read_options(block_size = 4L * 1024L * 1024L, skip_rows = 1L,
                    column_names = c("V1", "LOG_ID", "MRN", "FLO_NAME", "FLO_DISPLAY_NAME", "RECORD_TYPE", "RECORDED_TIME", "MEAS_VALUE", "UNITS")),
                    convert_options = csv_convert_options(col_types = types))
  q <- ds |> filter(LOG_ID %in% ids_b, grepl(RE_ED_A, FLO_NAME) | grepl(RE_ED_A, FLO_DISPLAY_NAME)) |> select(LOG_ID, FLO_NAME, FLO_DISPLAY_NAME, RECORDED_TIME)
  rdr <- as_record_batch_reader(q); out <- character()
  repeat { b <- rdr$read_next_batch(); if (is.null(b)) break; d <- as.data.table(as.data.frame(b))
    if (!nrow(d)) next
    d[, t := pdt(RECORDED_TIME)]; d <- winA[d[!is.na(t)], on = "LOG_ID", nomatch = NULL]
    d[, is_ed := grepl(KED, toupper(FLO_NAME), perl = TRUE) | grepl(KED, toupper(FLO_DISPLAY_NAME), perl = TRUE)]
    out <- unique(c(out, d[is_ed == TRUE & t >= inor - 86400 & t < inor]$LOG_ID)) }
  out }
ED_IDS <- character()
for (i in seq_along(fsl)) { say(sprintf("流程表 %d/%d（%.1f GB）", i, length(fsl), file.size(fsl[i]) / 1024^3)); ED_IDS <- unique(c(ED_IDS, retry(function() scan_file(fsl[i]), sprintf("流程表 %d", i)))); invisible(gc()) }
base[, D1 := LOG_ID %in% ED_IDS]; base[, U := D1 | D3]
n2_d1_ok <- sum(base$D1) == 6956 && sum(base$U) == 8750 && uniqueN(base[U == TRUE]$MRN) == 8020
if (!n2_d1_ok) stop("N2 的 D1 或 D1 ∪ D3 没有重现：", sum(base$D1), " / ", sum(base$U), " / ", uniqueN(base[U == TRUE]$MRN))

# ---------- N4／N5（本机对照表；同 R/UC0b3_exposure.R 第 73–76 行） ----------
spl <- fread(file.path(N4_LOCAL, "N4_split.csv"), colClasses = "character", encoding = "UTF-8"); stopifnot(identical(names(spl), c("MRN", "half")))
n4b <- as.data.table(readRDS(file.path(N4_LOCAL, "N4_base.rds")))
n5_mrn <- unique(n4b[half == "封存" & cls == "D 择期" & !is.na(sd)]$MRN); rm(n4b)

# ---------- 计数 ----------
say("计数")
G8 <- c("结直肠", "上消化道", "肝胆胰", "膀胱切除", "肾或肾输尿管切除", "前列腺切除", "子宫切除", "廓清/减灭/HIPEC")
row_of <- function(lab, mrn_set, log_set = NULL) data.table(人群 = lab, `人群 C 中的病人（在该人群中有任何一台手术）` = fn(sum(cid$MRN %in% mrn_set)),
  `其中人群 C 的这台手术本身在该人群中` = if (is.null(log_set)) "—" else fn(sum(cid$LOG_ID %in% log_set)))
T1 <- rbind(
  row_of("N1 阑尾（只按手术名称；每人第一台）", C1$appx$MRN, C1$appx$LOG_ID), row_of("N1 阑尾（名称与诊断都符合；C 节结局汇总所用）", COH2$appx$MRN, COH2$appx$LOG_ID),
  row_of("N1 胆囊（只按手术名称；每人第一台）", C1$chole$MRN, C1$chole$LOG_ID), row_of("N1 胆囊（名称与诊断都符合；C 节结局汇总所用）", COH2$chole$MRN, COH2$chole$LOG_ID),
  row_of("N1 肠梗阻相关（只按手术名称；每人第一台）", C1$sbo$MRN, C1$sbo$LOG_ID), row_of("N1 肠梗阻相关（名称与诊断都符合；C 节结局汇总所用）", COH2$sbo$MRN, COH2$sbo$LOG_ID),
  row_of("N2 非择期人群 D1 ∪ D3（第 4 节结局汇总所用）", base[U == TRUE]$MRN, base[U == TRUE]$LOG_ID),
  row_of("N2 基础人群 = N3 人群（成人、N2 的排除规则；择期与非择期）", base$MRN, base$LOG_ID),
  row_of("N4 人群（N4_split.csv，探索与封存两半）", spl$MRN), row_of("其中 N4 探索半数", spl[half == "探索"]$MRN), row_of("其中 N4 封存半数", spl[half == "封存"]$MRN),
  row_of("N5 人群（N4 封存半数中 D 级择期、有时段）", n5_mrn))
# 按术式组：N2 D1 ∪ D3 与 N4
T2 <- data.table(术式组 = G8)[, .(`人群 C` = fn(sum(cid$g8 == 术式组)), `在 N2 的 D1 ∪ D3 中（病人）` = fn(sum(cid$g8 == 术式组 & cid$MRN %in% base[U == TRUE]$MRN)),
                                  `其中这台手术本身在 D1 ∪ D3 中` = fn(sum(cid$g8 == 术式组 & cid$LOG_ID %in% base[U == TRUE]$LOG_ID)), `在 N4 人群中（病人）` = fn(sum(cid$g8 == 术式组 & cid$MRN %in% spl$MRN))), by = 术式组]
# 与 r3 已保存的标记核对：人群 C 这台手术的 D1（r3 自己的提取）、N4／N5
chk_d1 <- identical(as.logical(cid$D1 == 1), cid$LOG_ID %in% ED_IDS)
chk_n4 <- identical(as.logical(cid$in_n4 == 1), cid$MRN %in% spl$MRN) && identical(as.logical(cid$in_n5 == 1), cid$MRN %in% n5_mrn)
L <- c("## 一、重叠人数（只看成员身份）", "",
  "N1、N2、N3 当时没有保存 ID 列表，这里按原脚本的人群定义逐字重建（`R/U27c_overlap.R`；人群部分的代码照搬，见下方引用的行号），并用当时报告中的台数核对：",
  sprintf("- N1：三个队列「只按手术名称」543 / 1,364 / 876 台、「名称与诊断都符合」499 / 1,036 / 63 台（N1 报告 B1–B3）——重现：%s。", if (n1_ok) "是" else "**否**"),
  sprintf("- N2：基础人群 48,290 台、34,080 名病人，D3 6,679 台（N2 报告第 1、2 节）——重现：%s；D1 6,956 台、D1 ∪ D3 8,750 台、8,020 名病人（流程表 19 个文件重新扫描）——重现：%s。",
          if (n2_base_ok) "是" else "**否**", if (n2_d1_ok) "是" else "**否**"),
  sprintf("- 人群 C 这台手术的 D1 与 r3 自己提取的 D1 逐台相同：%s；N4、N5 成员身份与 r3 的 in_n4、in_n5 逐人相同：%s。", if (chk_d1) "是" else "**否**", if (chk_n4) "是" else "**否**"),
  "- N3 的人群就是 N2 的基础人群（N3 脚本第 6 行「人群：N2 的基础人群（成人、同样的排除规则），择期与非择期都包括」）。",
  "- 「在该人群中有任何一台手术」按 MRN：同一病人在 N1／N2 中可能是另一台手术（N1 每个队列每人取第一台；N2、N3 以手术为单位）。人群 C 共 1,690 人。", "",
  mdt(T1), "", "**按人群 C 的术式组**", "", mdt(T2), "")
writeLines(L, file.path(OUT_DIR, "U27c_overlap.md"), useBytes = TRUE)
say("完成")
