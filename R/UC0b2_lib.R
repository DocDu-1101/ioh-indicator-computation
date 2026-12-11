# ============================================================
# C0b 修订 r2（2026-10-21 16:30 作者指令「仓库备份 + C0b 准备 + N4 补报」第 2 节；不含结局）。需先 source R/UC0_lib.R、R/UC0b_lib.R
# 唯一的人群改动：前列腺切除由「PROSTATECTOMY 且含 RADICAL」改为「名称含 PROSTATECTOMY，且不含 TRANSURETHRAL 或 SIMPLE」（整词、不分大小写），
#   因此纳入「PROSTATECTOMY, ROBOT-ASSISTED」等写法；其余名称规则、归类顺序与排除步骤与 R/UC0b_lib.R 完全相同（复制，r1 文件不改）
# 严禁：读取 DISCH_DISP、LOS、HOSP_DISCH_TIME（只选 UC0_INFO_COLS）
# ============================================================
uc0b2_prostatectomy <- function(P) grepl(UC0B_W("PROSTATECTOMY"), P, perl = TRUE) & !grepl(UC0B_W("TRANSURETHRAL", "SIMPLE"), P, perl = TRUE)
uc0b2_category <- function(P, pn) {
  gi <- rep(NA_character_, length(P))
  for (g in names(UC0_PROC_GROUPS)) gi[is.na(gi) & grepl(UC0_PROC_GROUPS[[g]], pn) & !grepl(UC0_PROC_EXCL, pn)] <- g
  uro <- grepl(UC0B_W("CYSTECTOMY", "NEPHRECTOMY", "NEPHROURETERECTOMY"), P, perl = TRUE) | uc0b2_prostatectomy(P)          # r2：前列腺切除的新规则
  gyn <- (grepl(UC0B_W("HYSTERECTOMY"), P, perl = TRUE) & grepl(UC0B_W("ABDOMINAL", "RADICAL"), P, perl = TRUE)) |
         (grepl(UC0B_W("EXENTERATION"), P, perl = TRUE) & grepl(UC0B_W("PELVIS", "PELVIC"), P, perl = TRUE)) | grepl(UC0B_W("CYTOREDUCTIVE", "DEBULKING"), P, perl = TRUE)
  oth <- (grepl(UC0B_W("RETROPERITONEAL"), P, perl = TRUE) & grepl(UC0B_W("RESECTION", "EXCISION"), P, perl = TRUE)) | grepl(UC0B_W("HIPEC"), P, perl = TRUE)
  big <- fifelse(!is.na(gi), "胃肠", fifelse(uro, "泌尿", fifelse(gyn, "妇科", fifelse(oth, "其他", NA_character_))))
  list(big = big, sub = fifelse(!is.na(gi), gi, big))
}
uc0b2_candidates <- function(r0_mrns) {                                           # 与 uc0b_candidates 相同，只换归类函数
  info <- unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  P <- toupper(info$PRIMARY_PROCEDURE_NM); pn <- tolower(info$PRIMARY_PROCEDURE_NM)
  cg <- uc0b2_category(P, pn); info[, `:=`(big = cg$big, proc_group = cg$sub)]
  info[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), bariatric = grepl(UC0_BARIATRIC, P, perl = TRUE),
              transplant = grepl("\\bTRANSPLANT[A-Z]*\\b|\\bPROCUREMENT\\b", P, perl = TRUE), donor = grepl("\\bDONOR\\b", P, perl = TRUE))]
  g <- info[!is.na(big)]
  flow <- data.table(步骤 = "腹盆腔大手术（胃肠：R0 的名称规则；泌尿、妇科、其他：C0b 的名称规则；前列腺切除用 r2 规则）", 手术数 = nrow(g), 患者数 = uniqueN(g$MRN))
  st <- function(x, lab) { flow <<- rbind(flow, data.table(步骤 = lab, 手术数 = nrow(x), 患者数 = uniqueN(x$MRN))); x }
  g <- st(g[!MRN %in% r0_mrns], "排除 R0 队列的病人（按 MRN）")
  g <- st(g[bariatric == FALSE], "排除减重手术")
  g <- st(g[transplant == FALSE], "排除移植手术（TRANSPLANT…、PROCUREMENT）")
  g <- st(g[donor == FALSE], "排除活体供体手术（DONOR）")
  g <- st(g[!PATIENT_CLASS_NM %in% "Hospital Outpatient Surgery"], "排除门诊手术（Hospital Outpatient Surgery）")
  g <- st(g[(age >= 18) %in% TRUE], "年龄 ≥18 岁")
  list(d = g, flow = flow, info = info)                                            # info：全库（只有 UC0_INFO_COLS 与归类），供报告新增名称用
}
# 术式分组（作者指令第 2 节第 4 项的 9 组；只报台数）。妇科中廓清、减灭、HIPEC 先于子宫切除归类（范围更大的手术优先）；泌尿按膀胱 → 肾 → 前列腺的顺序
G9 <- c("结直肠", "上消化道", "胰腺", "肝胆", "膀胱切除", "肾或肾输尿管切除", "前列腺切除", "子宫切除", "廓清/减灭/HIPEC")
uc0b2_group9 <- function(P, proc_group, big) {
  fcase(proc_group == "结直肠", G9[1], proc_group %in% c("胃", "食管"), G9[2], proc_group == "胰腺", G9[3], proc_group == "肝胆", G9[4],
        big == "泌尿" & grepl(UC0B_W("CYSTECTOMY"), P, perl = TRUE), G9[5], big == "泌尿" & grepl(UC0B_W("NEPHRECTOMY", "NEPHROURETERECTOMY"), P, perl = TRUE), G9[6],
        big == "泌尿" & uc0b2_prostatectomy(P), G9[7], big == "妇科" & grepl(UC0B_W("EXENTERATION", "CYTOREDUCTIVE", "DEBULKING"), P, perl = TRUE), G9[9],
        big == "妇科" & grepl(UC0B_W("HYSTERECTOMY"), P, perl = TRUE), G9[8], big == "其他", G9[9], default = "未归入")
}
# 少于 min_n 台的组按 G9 的顺序与相邻组合并：每次取最小的不足组，并入两侧相邻组中较小的一个，直到都 ≥ min_n
uc0b2_merge_small <- function(n, min_n = 30) {
  grp <- as.list(names(n)); cnt <- as.numeric(n)
  repeat { small <- which(cnt < min_n); if (!length(small) || length(cnt) == 1) break
    i <- small[which.min(cnt[small])]; nb <- c(i - 1, i + 1); nb <- nb[nb >= 1 & nb <= length(cnt)]; j <- nb[which.min(cnt[nb])]
    lo <- min(i, j); hi <- max(i, j); grp[[lo]] <- c(grp[[lo]], grp[[hi]]); cnt[lo] <- cnt[lo] + cnt[hi]; grp[[hi]] <- NULL; cnt <- cnt[-hi] }
  data.table(合并后的组 = vapply(grp, paste, "", collapse = " + "), 台数 = cnt)
}
