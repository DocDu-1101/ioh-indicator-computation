# ============================================================
# 第 2 步：可行性评估 —— 消化道肿瘤手术队列有多少人？结局变量够不够？
# 只看描述性信息（人数、缺失、结局是否可得），不做任何暴露-结局的关联分析，
# 避免"先看结果再定问题"。
# 输出：output_safe/02_feasibility.txt（可发给 Claude）
#       derived_local/cohort_candidates.csv（只留本机，不要外发）
# ============================================================
source("config.R")

rep_ <- open_report(file.path(OUT_DIR, "02_feasibility.txt"))
w <- rep_$w
w("消化道肿瘤手术队列：可行性报告    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("说明：所有计数 <", MIN_CELL, " 的格子显示为 <", MIN_CELL, "；本报告不含任何个人记录。")

# ---------- 1. 手术信息表 ----------
f_info <- find_file("patient_information|patient_info")
info <- fread(f_info, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
c_log  <- pick_col(info, c("^LOG_ID$", "LOG_ID"), "LOG_ID")
c_mrn  <- pick_col(info, c("^MRN$", "MRN"), "MRN")
c_proc <- pick_col(info, c("PRIMARY_PROCEDURE_NM", "PROCEDURE"), "手术名称")
c_date <- pick_col(info, c("SURGERY_DATE", "IN_OR_DTTM"), "手术日期")
c_age  <- pick_col(info, c("^AGE$", "BIRTH_DATE", "AGE"), "年龄", required = FALSE)
c_asa  <- pick_col(info, c("^ASA_RATING_C$", "ASA"), "ASA", required = FALSE)
c_los  <- pick_col(info, c("^LOS$"), "住院天数", required = FALSE)
c_icu  <- pick_col(info, c("ICU_ADMIN"), "ICU", required = FALSE)
c_disp <- pick_col(info, c("^DISCH_DISP$", "DISCH_DISP"), "出院去向", required = FALSE)
c_cls  <- pick_col(info, c("PATIENT_CLASS_GROUP", "PATIENT_CLASS"), "住院/门诊", required = FALSE)
c_anes <- pick_col(info, c("ANES_TYPE"), "麻醉方式", required = FALSE)

n_dup <- nrow(info) - uniqueN(info[[c_log]])
info <- unique(info, by = c_log)   # 少数 LOG_ID 重复出现，保留第一条

w("\n## 1. 整体规模")
w("重复的 LOG_ID 行数（已去重）：", fmt_n(n_dup))
w("手术记录（LOG_ID）总数：", fmt_n(uniqueN(info[[c_log]])),
  "    不同患者（MRN）数：", fmt_n(uniqueN(info[[c_mrn]])))

# ---------- 2. 按手术名称识别消化道大手术 ----------
# 顺序有讲究：食管放在胃前面，因为 esophagogastrectomy 也包含 gastrectomy
proc_groups <- list(
  "食管" = "esophagectomy|esophagogastrectomy|ivor lewis|mckeown",
  "胃"   = "gastrectomy",
  "胰腺" = "pancreaticoduodenectomy|whipple|pancreatectomy",
  "肝胆" = "hepatectomy|hepatic lobectomy|liver resection|radical cholecystectomy|bile duct excision",
  "结直肠" = "colectomy|sigmoidectomy|low anterior|abdominoperineal|proctectomy|proctocolectomy|rectal resection|resection, (colon|rectum|rectosigmoid)"
)
# 排除减重手术、造口还纳等非肿瘤根治性手术
proc_excl <- "sleeve|bariatric|gastric bypass|roux-en-y gastric|closure, (ileostomy|colostomy)|takedown"
pn <- tolower(info[[c_proc]])
info[, proc_group := NA_character_]
for (g in names(proc_groups)) info[is.na(proc_group) & grepl(proc_groups[[g]], pn) & !grepl(proc_excl, pn), proc_group := g]

w("\n## 2. 消化道大手术（仅按手术名称，不论良恶性）")
w(table_text(safe_freq(info$proc_group)))

# 把匹配到的手术名称列出来，供学长核对有没有漏掉/误纳
w("\n  -- 被匹配进来的手术名称（核对用）")
w(table_text(safe_freq(info[!is.na(proc_group)][[c_proc]], top = 200)))

# ---------- 3. 诊断：消化道恶性肿瘤 ----------
gi_icd10 <- "^C(1[5-9]|2[0-6])"            # C15-C26 消化器官恶性肿瘤
gi_icd9  <- "^15[0-79]"                     # ICD-9 150-157, 159（不含 158 腹膜后）
gi_name  <- paste0("malignant neoplasm.*(esoph|stomach|gastr|small intestine|duoden|colon|cecum|rect|sigmoid|anus|anal|liver|hepat|bile|biliary|gallbladder|pancrea|ampulla|appendix)",
                   "|hepatocellular carcinoma|cholangiocarcinoma",
                   "|(adenocarcinoma|carcinoma|cancer) of (the )?(esoph|stomach|colon|rect|anus|liver|pancrea)")
gi_excl  <- "secondary|history of|family history|metasta.* to|benign|carcinoma in situ|neoplasm of uncertain"

site_of <- function(code, nm) {
  s <- rep(NA_character_, length(code))
  s[grepl("^C15|^150", code) | grepl("esoph", nm)] <- "食管"
  s[is.na(s) & (grepl("^C16|^151", code) | grepl("stomach|gastric", nm))] <- "胃"
  s[is.na(s) & (grepl("^C1[89]|^C2[01]|^15[34]", code) | grepl("colon|cecum|rect|sigmoid|anus|anal|appendix", nm))] <- "结直肠肛"
  s[is.na(s) & (grepl("^C2[234]|^15[56]", code) | grepl("liver|hepat|bile|biliary|gallbladder|cholangio", nm))] <- "肝胆"
  s[is.na(s) & (grepl("^C25|^157", code) | grepl("pancrea", nm))] <- "胰腺"
  s[is.na(s)] <- "其他消化道"
  s
}

read_dx <- function(pattern) {
  f <- find_file(pattern, required = FALSE)
  if (is.null(f)) { w("（未找到诊断表：", pattern, "）"); return(NULL) }
  hdr <- names(fread(f, nrows = 0))
  keep <- hdr[grepl("^LOG_ID$|^MRN$|CODE|DX|DIAG|ICD|NAME", hdr, ignore.case = TRUE)]
  d <- fread(f, select = keep, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
  setnames(d, names(d), ifelse(toupper(names(d)) %in% c("MRN", "LOG_ID"), toupper(names(d)), names(d)))
  c_code <- pick_col(d, c("diagnosis_code", "DX_CODE", "ICD", "CODE"), "诊断编码")
  c_name <- pick_col(d, c("dx_name", "DX_NAME", "DIAGNOSIS_NAME", "DIAG.*NAME", "NAME"), "诊断名称", required = FALSE)
  code <- toupper(gsub("[^A-Za-z0-9]", "", d[[c_code]]))
  nm   <- if (is.na(c_name)) rep("", nrow(d)) else tolower(d[[c_name]])
  nm[is.na(nm)] <- ""
  hit <- (grepl(gi_icd10, code) | grepl(gi_icd9, code) | grepl(gi_name, nm)) & !grepl(gi_excl, nm)
  out <- d[hit]
  out[, site := site_of(code[hit], nm[hit])]
  # 编码体系检查：看 ICD-10（字母开头）还是 ICD-9（数字开头）
  w("  ", rel_path(f), "：诊断行数 ", fmt_n(nrow(d)),
    "；字母开头编码占比 ", round(100 * mean(grepl("^[A-Z]", code), na.rm = TRUE), 1), "%",
    "；命中消化道恶性肿瘤的行数 ", fmt_n(nrow(out)))
  out
}

w("\n## 3. 诊断表中的消化道恶性肿瘤")
dx_visit <- read_dx("patient_visit")
dx_hist  <- read_dx("patient_history")

if (!is.null(dx_visit) && nrow(dx_visit)) {
  w("\n  -- 本次就诊诊断（visit）中的肿瘤部位（按诊断行计）")
  w(table_text(safe_freq(dx_visit$site)))
}

# 每个手术记录 / 患者对应的主要部位（取出现次数最多的部位）
top_site <- function(d, key) {
  if (is.null(d) || !nrow(d) || !(key %in% names(d))) return(data.table(id = character(), site = character()))
  d[, .N, by = c(key, "site")][order(-N)][, .SD[1], by = key][, .(id = get(key), site)]
}
site_visit_log <- top_site(dx_visit, "LOG_ID")
site_hist_mrn  <- top_site(dx_hist,  "MRN")
site_visit_mrn <- top_site(dx_visit, "MRN")

# ---------- 4. 组合成候选队列 ----------
info[, dx_visit := get(c_log) %in% site_visit_log$id]
info[, dx_patient := get(c_mrn) %in% c(site_hist_mrn$id, site_visit_mrn$id)]
info[, site := site_visit_log$site[match(get(c_log), site_visit_log$id)]]
info[is.na(site), site := site_hist_mrn$site[match(get(c_mrn), site_hist_mrn$id)]]
info[is.na(site), site := site_visit_mrn$site[match(get(c_mrn), site_visit_mrn$id)]]

cohort <- info[!is.na(proc_group) & (dx_visit | dx_patient)]
if (!nrow(cohort)) {
  w("候选队列为 0 例。可能是诊断编码或手术名称格式和预想不同。请把本文件和 01_schema_summary.txt 发给 Claude。")
  rep_$close(); stop("候选队列为 0，请把输出发给 Claude")
}

w("\n## 4. 候选队列：消化道大手术 且 有消化道恶性肿瘤诊断")
w("消化道大手术记录数：", fmt_n(sum(!is.na(info$proc_group))))
w("  其中本次就诊有肿瘤诊断：", fmt_n(sum(!is.na(info$proc_group) & info$dx_visit)))
w("  其中患者任意记录有肿瘤诊断：", fmt_n(sum(!is.na(info$proc_group) & info$dx_patient)))
w("候选队列手术记录数：", fmt_n(nrow(cohort)), "    不同患者数：", fmt_n(uniqueN(cohort[[c_mrn]])))
# 流程图上游步骤（阶段 15 审查后增加；只含计数，供 07_manuscript_tables.R 作 Figure 1 与 flow_counts.md）
gi <- info[!is.na(proc_group)]
fwrite(data.table(step = c("all", "major_gi", "candidates"),
                  surgeries = c(uniqueN(info[[c_log]]), nrow(gi), nrow(cohort)),
                  patients = c(uniqueN(info[[c_mrn]]), uniqueN(gi[[c_mrn]]), uniqueN(cohort[[c_mrn]]))),
       file.path(OUT_DIR, "tables", "02_flow_upstream.csv"))
w("流程图上游计数：tables/02_flow_upstream.csv")

w("\n  -- 手术类型 × 肿瘤部位（行=手术，列=部位）")
xt <- dcast(cohort[, .N, by = .(proc_group, site)], proc_group ~ site, value.var = "N", fill = 0)
for (j in setdiff(names(xt), "proc_group")) set(xt, j = j, value = fmt_n(xt[[j]]))
w(table_text(xt))

yr <- format(parse_dt(cohort[[c_date]], c_date), "%Y")
w("\n  -- 按年份")
w(table_text(safe_freq(yr)))

# ---------- 5. 队列基本特征 ----------
w("\n## 5. 候选队列基本特征")
num_sum <- function(x, lab) {
  v <- suppressWarnings(as.numeric(x))
  q <- quantile(v, c(.25, .5, .75), na.rm = TRUE, names = FALSE)
  w(sprintf("%s：中位数 %.1f（IQR %.1f-%.1f），缺失 %.1f%%", lab, q[2], q[1], q[3], 100 * mean(is.na(v))))
}
if (!is.na(c_age)) num_sum(cohort[[c_age]], "年龄（岁）")
if (!is.na(c_los)) num_sum(cohort[[c_los]], "住院天数 LOS")
for (cc in c(c_asa, c_icu, c_disp, c_cls, c_anes)) {
  if (is.na(cc)) next
  w("\n  -- ", cc)
  w(table_text(safe_freq(cohort[[cc]], top = 40)))
}

# ---------- 6. 结局变量是否可得 ----------
w("\n## 6. 结局与关键变量的可得性（只数「有没有」，不看与暴露的关系）")
ids <- unique(cohort[[c_log]])

# 6a 术后并发症表
f_comp <- find_file("complication", required = FALSE)
if (!is.null(f_comp)) {
  hdr <- names(fread(f_comp, nrows = 0))
  keep <- hdr[grepl("^LOG_ID$|ELEMENT|SMRTDTA", hdr, ignore.case = TRUE)]
  comp <- fread(f_comp, select = keep, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
  c_el <- pick_col(comp, c("SMRTDTA_ELEM_VALUE", "element_name"), "并发症名称", required = FALSE)
  comp_c <- comp[LOG_ID %in% ids]
  w("队列中有 ≥1 条术后并发症记录的手术：", fmt_n(uniqueN(comp_c$LOG_ID)),
    "（占 ", round(100 * uniqueN(comp_c$LOG_ID) / length(ids), 1), "%）")
  if (!is.na(c_el)) {
    w("\n  -- 队列中的并发症类型（按手术去重）")
    w(table_text(safe_freq(unique(comp_c[, c("LOG_ID", c_el), with = FALSE])[[c_el]], top = 80)))
  }
}

# 6b 化验：肌酐（定义术后急性肾损伤 AKI 用）及其他常用指标
f_lab <- find_file("lab", required = FALSE)
if (!is.null(f_lab)) {
  hdr <- names(fread(f_lab, nrows = 0))
  w("\n化验表列名：", paste(hdr, collapse = ", "))
  c_lname <- pick_col(hdr, c("^Lab Name$", "LAB_NAME", "COMPONENT", "NAME"), "化验名称", required = FALSE)
  key <- if ("LOG_ID" %in% hdr) "LOG_ID" else "MRN"
  if (!is.na(c_lname)) {
    lab <- fread(f_lab, select = c(key, c_lname), colClasses = "character",
                 na.strings = NA_STRINGS, showProgress = FALSE)
    lab_ids <- if (key == "LOG_ID") ids else unique(cohort[[c_mrn]])
    lab <- lab[get(key) %in% lab_ids]
    lname <- tolower(lab[[c_lname]])
    for (lt in c("^creatinine$", "^hemoglobin$", "^lactate$", "^albumin$", "^potassium$")) {
      n_has <- uniqueN(lab[grepl(lt, lname)][[key]])
      w(sprintf("队列中有 %s 检测的%s：%s（%.1f%%）", lt, ifelse(key == "LOG_ID", "手术", "患者"),
                fmt_n(n_has), 100 * n_has / length(lab_ids)))
    }
    w("\n  -- 队列中名称含 creat 的化验项目")
    w(table_text(safe_freq(lab[grepl("creat", lname)][[c_lname]], top = 30)))
  }
}

# ---------- 7. 保存本地候选名单（不外发） ----------
fwrite(cohort[, c(c_log, c_mrn, "proc_group", "site"), with = FALSE],
       file.path(LOCAL_DIR, "cohort_candidates.csv"))

w("\n完成。请把本文件发给 Claude。derived_local/ 里的文件只留本机。")
rep_$close()
message("\n完成！请把 ", file.path(OUT_DIR, "02_feasibility.txt"), " 发给 Claude。")
