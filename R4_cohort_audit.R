# ============================================================
# 投稿前审查 阶段 4：研究人群与诊断审计
# A. merge 前后行数与键唯一性；流程图逐步重算（与 04/07 相同的定义）
# B. 手术名称：全部被匹配名称及计数（<11 显示为 <11），按排除关键词标记
# C. 癌症诊断来源（本次就诊 vs 仅无日期既往史）；诊断部位与手术部位是否对应
# D. 无日期协变量来源（本次就诊 vs 仅既往史）
# E. 【post hoc，投稿前审查时新增，结果已知后制定；定义见 deviations.md 2026-10-10】
#    用术前化验替代诊断：贫血 = 术前 30 天内最近血红蛋白 <13 g/dL（男）/ <12 g/dL（女）（WHO）；
#    慢性肾病 = 基线 eGFR <60（CKD-EPI 2021）。只在两项化验都有的子集中做，
#    与同一子集中用诊断定义的模型比较（线性每 10 分钟 OR，协变量同主模型）
# 只输出汇总：output_safe/R4_cohort_audit.txt、tables/R4_*.csv
# ============================================================
source("config.R")
suppressPackageStartupMessages(library(rms))
rep_ <- open_report(file.path(OUT_DIR, "R4_cohort_audit.txt"))
w <- rep_$w
w("研究人群与诊断审计（投稿前审查阶段 4）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
uq <- function(dt, key, lab) {
  n <- nrow(dt); u <- uniqueN(dt, by = key)
  w(sprintf("  [%s] 行数 %s；按 %s 去重后 %s；键唯一：%s", lab, fmt_n(n), paste(key, collapse = "+"), fmt_n(u), if (n == u) "是" else "否"))
  n == u
}

# ============================================================
# A. merge 与流程
# ============================================================
w("\n## A. 数据合并与键唯一性")
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))
ana  <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
uq(cand, "LOG_ID", "cohort_candidates.csv"); uq(expo, "LOG_ID", "exposure_ioh.csv"); uq(ana, "LOG_ID", "analysis_data.csv")
info_raw <- fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
w("  patient_information 原始行数 ", fmt_n(nrow(info_raw)), "；不同 LOG_ID ", fmt_n(uniqueN(info_raw$LOG_ID)))
dup_ids <- info_raw[, .N, by = LOG_ID][N > 1]$LOG_ID
w("  有重复行的 LOG_ID：全表 ", fmt_n(length(dup_ids)), "；其中属于候选队列 ", fmt_n(sum(cand$LOG_ID %in% dup_ids)),
  "；属于分析队列 ", fmt_n(sum(ana$LOG_ID %in% dup_ids)))
keyf <- c("MRN", "IN_OR_DTTM", "OUT_OR_DTTM", "HOSP_DISCH_TIME", "DISCH_DISP", "PRIMARY_PROCEDURE_NM", "ASA_RATING_C",
          "BIRTH_DATE", "SEX", "HEIGHT", "WEIGHT", "AN_START_DATETIME", "AN_STOP_DATETIME", "SURGERY_DATE", "PRIMARY_ANES_TYPE_NM")
dd <- info_raw[LOG_ID %in% intersect(dup_ids, cand$LOG_ID)]
if (nrow(dd)) {
  diffs <- sapply(keyf, function(v) dd[, uniqueN(get(v)), by = LOG_ID][V1 > 1, .N])
  w("  候选队列中重复 LOG_ID 的各字段「同一 LOG_ID 内取值不同」的 LOG_ID 数：")
  w(table_text(data.table(字段 = keyf, 取值不一致的LOG_ID数 = fmt_n(diffs))))
  difcols <- setdiff(names(dd), "LOG_ID")
  alld <- sapply(difcols, function(v) dd[, uniqueN(get(v)), by = LOG_ID][V1 > 1, .N])
  w("  所有字段中存在取值不一致的字段：", if (any(alld > 0)) paste(names(alld)[alld > 0], collapse = ", ") else "无（重复行完全相同）")
}
info <- unique(info_raw, by = "LOG_ID")

# 流程重算（与 07 相同）
w("\n## A2. 流程图逐步重算")
d <- merge(cand, info[, .(LOG_ID, BIRTH_DATE, IN_OR_DTTM)], by = "LOG_ID")
w("  merge(候选, info)：", fmt_n(nrow(cand)), " → ", fmt_n(nrow(d)))
d <- merge(d, expo[, .(LOG_ID, adequate = as.logical(adequate) %in% TRUE)], by = "LOG_ID", all.x = TRUE)
w("  merge(…, 暴露, all.x)：→ ", fmt_n(nrow(d)), "；无暴露记录（未进入 03 的手术）", fmt_n(sum(is.na(d$adequate))))
d[is.na(adequate), adequate := FALSE]
d[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"))]
rd <- function(pattern) { f <- find_file(pattern); h <- names(fread(f, nrows = 0))
  x <- fread(f, select = h[tolower(h) %in% c("log_id", "mrn", "diagnosis_code", "dx_name")], colClasses = "character",
             na.strings = NA_STRINGS, showProgress = FALSE); setnames(x, tolower(names(x)))
  x[, code := toupper(gsub("[^A-Za-z0-9]", "", diagnosis_code))][is.na(code), code := ""]
  x[, nm := tolower(dx_name)][is.na(nm), nm := ""]; x }
dv <- rd("patient_visit"); dh <- rd("patient_history")
esrd_hit <- function(x) (grepl("^5856|^V4511|^V56|^N186|^Z992|^Z49", x$code) |
  grepl("end stage renal|end-stage renal|\\besrd\\b|dialysis status|dependence on (renal )?dialysis|hemodialysis|peritoneal dialysis|encounter for dialysis|renal dialysis", x$nm)) &
  !grepl("injur|accident|collision|occupant|rider|pedestrian|cyclist|without", x$nm) & !grepl("family history|\\bfh\\b", x$nm)
d[, dx_esrd := LOG_ID %in% dv[esrd_hit(dv)]$log_id | MRN %in% dh[esrd_hit(dh)]$mrn]
FL <- list(); add <- function(lab, x) FL[[length(FL) + 1]] <<- data.table(step = lab, surgeries = nrow(x), patients = uniqueN(x$MRN))
s0 <- d; add("candidates", s0)
s1 <- s0[(age >= 18) %in% TRUE]; add("age >= 18", s1)
s2 <- s1[adequate == TRUE]; add("adequate BP", s2)
s3 <- s2[dx_esrd == FALSE]; add("no dialysis/ESRD", s3)
setorder(s3, MRN, in_or); s4 <- s3[, .SD[1], by = MRN]; add("first surgery per patient", s4)
fl <- rbindlist(FL)
fl[, `:=`(excl_surg = c(NA, -diff(surgeries)), excl_pat = c(NA, -diff(patients)))]
w(table_text(fl))
w("  分析队列与 analysis_data.csv 的 LOG_ID 集合一致：", if (setequal(s4$LOG_ID, ana$LOG_ID)) "是" else "否",
  "（", fmt_n(nrow(s4)), " vs ", fmt_n(nrow(ana)), "）")
w("  同一 MRN 内入室时间缺失（排序依赖 NA 位置）的候选手术：", fmt_n(sum(is.na(s3$in_or))))
ties <- s3[, .(n_first = sum(in_or == min(in_or, na.rm = TRUE), na.rm = TRUE)), by = MRN][n_first > 1, .N]
w("  同一患者有两台手术入室时间完全相同（「首次」不唯一）的患者数：", fmt_n(ties))
fwrite(fl, file.path(OUT_DIR, "tables", "R4_flow_recount.csv"))
# 前一步 1,499 台「消化道大手术」
w("\n  上游：02 中按名称识别的消化道大手术 1,499 台（02_feasibility.txt 第 4 节）；本脚本只核对其后的流程")

# ============================================================
# B. 手术名称
# ============================================================
w("\n## B. 被匹配的手术名称（候选队列 823 台；分析队列计数另列）")
pn <- merge(cand[, .(LOG_ID, proc_group)], info[, .(LOG_ID, PRIMARY_PROCEDURE_NM)], by = "LOG_ID")
pn[, in_cohort := LOG_ID %in% ana$LOG_ID]
FLAG <- "bypass|closure|takedown|reversal|biopsy|explorat|diagnostic|drainage|debridement|lysis|hernia|stoma|ostomy(?!.*(colectomy|resection))|revision|stent|bypass|cholecystectomy(?!.*radical)|appendectomy|polypectomy|excision, (lesion|mass|tumor)|transanal|endoscop|enucleation|ablation|wedge"
nm_tab <- pn[, .(n_cand = .N, n_cohort = sum(in_cohort)), by = .(proc_group, name = PRIMARY_PROCEDURE_NM)][order(proc_group, -n_cand)]
nm_tab[, flag := grepl(FLAG, tolower(name), perl = TRUE)]
nm_safe <- nm_tab[, .(proc_group, name, n_cand = fmt_n(n_cand), n_cohort = fmt_n(n_cohort), flag)]
w("不同名称数：", nrow(nm_tab), "；含可疑关键词（旁路、还纳、活检、探查、诊断性等）的名称数：", sum(nm_tab$flag))
w(table_text(nm_safe))
fwrite(nm_safe, file.path(OUT_DIR, "tables", "R4_procedure_names.csv"))

# ============================================================
# C. 癌症诊断来源与部位对应
# ============================================================
w("\n## C. 消化道恶性肿瘤诊断来源与部位（分析队列）")
gi_icd10 <- "^C(1[5-9]|2[0-6])"; gi_icd9 <- "^15[0-79]"
gi_name  <- paste0("malignant neoplasm.*(esoph|stomach|gastr|small intestine|duoden|colon|cecum|rect|sigmoid|anus|anal|liver|hepat|bile|biliary|gallbladder|pancrea|ampulla|appendix)",
                   "|hepatocellular carcinoma|cholangiocarcinoma",
                   "|(adenocarcinoma|carcinoma|cancer) of (the )?(esoph|stomach|colon|rect|anus|liver|pancrea)")
gi_excl  <- "secondary|history of|family history|metasta.* to|benign|carcinoma in situ|neoplasm of uncertain"
is_gi <- function(x) (grepl(gi_icd10, x$code) | grepl(gi_icd9, x$code) | grepl(gi_name, x$nm)) & !grepl(gi_excl, x$nm)
site_of <- function(code, nm) {
  s <- rep(NA_character_, length(code))
  s[grepl("^C15|^150", code) | grepl("esoph", nm)] <- "食管"
  s[is.na(s) & (grepl("^C16|^151", code) | grepl("stomach|gastric", nm))] <- "胃"
  s[is.na(s) & (grepl("^C1[89]|^C2[01]|^15[34]", code) | grepl("colon|cecum|rect|sigmoid|anus|anal|appendix", nm))] <- "结直肠"
  s[is.na(s) & (grepl("^C2[234]|^15[56]", code) | grepl("liver|hepat|bile|biliary|gallbladder|cholangio", nm))] <- "肝胆"
  s[is.na(s) & (grepl("^C25|^157", code) | grepl("pancrea", nm))] <- "胰腺"
  s[is.na(s)] <- "其他消化道"; s }
gv <- dv[is_gi(dv)][, site := site_of(code, nm)]
gh <- dh[is_gi(dh)][, site := site_of(code, nm)]
A <- merge(ana[, .(LOG_ID, proc_group)], cand[, .(LOG_ID, MRN)], by = "LOG_ID")
A[, src := fifelse(LOG_ID %in% gv$log_id, "本次就诊（可能另有既往史）", fifelse(MRN %in% gh$mrn, "仅无日期既往史", "其他（本次就诊表按 MRN 的其他就诊）"))]
w(table_text(A[, .(手术数 = fmt_n(.N)), by = .(诊断来源 = src)]))
# 任一记录中，是否存在与手术部位一致的肿瘤诊断
sites_any <- rbind(gv[, .(MRN = mrn, LOG_ID = log_id, site, s = "v")], gh[, .(MRN = mrn, LOG_ID = NA_character_, site, s = "h")], fill = TRUE)
A[, site_match := mapply(function(l, mr, pg) {
  ss <- sites_any[(LOG_ID %in% l) | (MRN %in% mr)]$site
  pg %in% ss || (pg == "胰腺" && any(ss %in% c("肝胆"))) }, LOG_ID, MRN, proc_group)]
w("\n  手术部位 × 是否有同部位（胰腺手术允许壶腹/胆管癌，编码归在肝胆）消化道恶性肿瘤诊断：")
w(table_text(A[, .(手术数 = fmt_n(.N), 有同部位诊断 = fmt_n(sum(site_match)), 无同部位诊断 = fmt_n(sum(!site_match))), by = proc_group]))
w("  （无同部位诊断 = 该手术只能由其他部位的消化道肿瘤诊断纳入，例如胰腺手术 + 胃癌诊断，可能是误纳入或多原发）")
fwrite(A[, .(n = .N, site_match = sum(site_match)), by = .(proc_group, src)], file.path(OUT_DIR, "tables", "R4_dx_source.csv"))

# ============================================================
# D. 无日期协变量来源
# ============================================================
w("\n## D. 合并症诊断来源（分析队列）：本次就诊 vs 仅无日期既往史")
dx_def <- list(
  htn = list(code = "^40[1-5]|^I1[0-35]", name = "hypertension|hypertensive",
             excl = "pulmonary hypert|portal hypert|intracranial hypert|ocular hypert|gestational|pregnan|preeclampsia|white coat|without hypertension"),
  dm = list(code = "^250|^E0[89]|^E1[013]", name = "diabet", excl = "insipidus|prediabet|pre-diabet|gestational|without diabet|borderline|screening"),
  ckd = list(code = "^585|^403[019]1|^404[019][23]|^N18|^I1[23]", name = "chronic kidney disease|chronic renal (failure|insufficiency|disease)|\\bckd\\b|end stage renal|end-stage renal|\\besrd\\b", excl = "without chronic kidney"),
  anemia = list(code = "^28[0-5]|^D5[0-9]|^D6[0-4]", name = "anemia|anaemia", excl = "trait|without anemia|screening"))
hit <- function(x, def) (grepl(def$code, x$code) | grepl(def$name, x$nm)) & !grepl(def$excl, x$nm) & !grepl("family history|\\bfh\\b", x$nm)
DS <- rbindlist(lapply(names(dx_def), function(k) {
  v <- A$LOG_ID %in% dv[hit(dv, dx_def[[k]])]$log_id; h <- A$MRN %in% dh[hit(dh, dx_def[[k]])]$mrn
  data.table(合并症 = k, 合计 = fmt_n(sum(v | h)), 本次就诊 = fmt_n(sum(v)), 仅既往史 = fmt_n(sum(h & !v)))
}))
w(table_text(DS))
w("  既往史表没有日期：「仅既往史」的诊断可能是很久以前已治愈的疾病，也可能是手术之后才记录的诊断。")
w("  无记录 = 无该病：合并症变量因此没有缺失值。")

# ============================================================
# E. post hoc：化验替代诊断
# ============================================================
w("\n## E. 【post hoc，投稿前审查时新增，结果已知后制定】用术前化验替代诊断定义的贫血与慢性肾病")
a <- copy(ana)
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, `:=`(log_dur = log(case_min), x10 = min_below65 / 10)]
a[, anemia_lab := fifelse(is.na(base_hb), NA_integer_, as.integer(base_hb < fifelse(female == 1, 12, 13)))]
a[, ckd_lab := fifelse(is.na(egfr), NA_integer_, as.integer(egfr < 60))]
sub <- droplevels(a[!is.na(anemia_lab) & !is.na(ckd_lab)])
w("两项化验都有的子集：", fmt_n(nrow(sub)), " 台；事件 ", fmt_n(sum(sub$primary)))
agree <- function(x, y, lab) { t <- table(factor(x, 0:1), factor(y, 0:1))
  w(sprintf("  %s：诊断=1 且化验=1 %s；诊断=1 化验=0 %s；诊断=0 化验=1 %s；两者=0 %s", lab,
            fmt_n(t[2, 2]), fmt_n(t[2, 1]), fmt_n(t[1, 2]), fmt_n(t[1, 1]))) }
agree(sub$dx_anemia, sub$anemia_lab, "贫血")
agree(sub$dx_ckd, sub$ckd_lab, "慢性肾病")
COV0 <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm")
fit <- function(d, extra) { g <- glm(as.formula(paste("primary ~ x10 +", paste(c(COV0, extra), collapse = " + "))), data = d, family = binomial)
  b <- coef(g)["x10"]; se <- sqrt(vcov(g)["x10", "x10"]); c(or = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se))) }
EST <- list()
for (spec in list(list("全队列，诊断定义（主模型）", a, c("dx_ckd", "dx_anemia")),
                  list("化验子集，诊断定义", sub, c("dx_ckd", "dx_anemia")),
                  list("化验子集，化验定义（post hoc）", sub, c("ckd_lab", "anemia_lab")))) {
  ev <- sum(spec[[2]]$primary); r <- tryCatch(fit(spec[[2]], spec[[3]]), error = function(e) rep(NA, 4))
  w(sprintf("  %s：n = %s，事件 %s，每 10 分钟 OR %.2f（%.2f–%.2f），P = %.3f",
            spec[[1]], fmt_n(nrow(spec[[2]])), fmt_n(ev), r[1], r[2], r[3], r[4]))
  EST[[length(EST) + 1]] <- data.table(section = "R4_posthoc", label = spec[[1]], unit = "per 10 min", or = r[1], lo = r[2], hi = r[3], p = r[4],
                                      n = nrow(spec[[2]]), events = ev, note = "post hoc (pre-submission review)")
}
w("  注意：化验子集只占全队列约 17%，且是有术前住院化验的特殊人群，模型每自由度事件数很少，估计不稳定；本分析只用于说明诊断定义的误分类方向，不作为主要证据。")
fwrite(rbindlist(EST), file.path(OUT_DIR, "tables", "R4_estimates.csv"))
rep_$close()
