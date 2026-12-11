# ============================================================
# 升级第 2 批（U2）：VitalDB 队列定义与血压数据可行性
# 不计算任何暴露与结局的关联，也不计算按暴露分组的结局。
# 1. 候选病例的 dx / opname 文本清单（供逐条审查）；肿瘤识别新旧规则对比
# 2. 同一患者多次手术
# 3. dis < opend（数据错误）与术后住院 <1 天，按 optype
# 4. 信号通道（https://api.vitaldb.net/trks，只下载通道列表）
# 5. 只下载 ART_MBP / NIBP_MBP 数值通道所需的磁盘空间（只取 HTTP 头，不下载数据本身）
# 6. 与 MOVER 协变量对应的字段及缺失率
# 数据在 config.R 的 VITALDB_DIR（PhysioNet 1.0.0 + trks 通道列表），按 derived_local 规则：不打印逐行数据
# 输出：output_safe/U2_vitaldb.txt、output_safe/U2_vitaldb_names.md、output_safe/tables/U2_*.csv
# ============================================================
source("config.R")
options(width = 200, timeout = 3600)
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)
rep_ <- open_report(file.path(OUT_DIR, "U2_vitaldb.txt"))
w <- rep_$w
w("U2 VitalDB 队列定义与血压数据可行性（不涉及关联）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

# ---------- 候选病例：沿用 U1 的规则（1,549 例） ----------
GI_TYPES <- c("Colorectal", "Stomach", "Biliary/Pancreas", "Hepatic")
ca_old <- function(x) grepl("cancer|\\bca\\b", x, ignore.case = TRUE)
# 新规则：带单词边界；*carcinoma 覆盖 adenocarcinoma、cholangiocarcinoma 等
CA_NEW <- paste0("\\b(cancer|ca|\\w*carcinoma|malignan\\w*|gist|neuroendocrine|net|carcinoid|",
                 "sarcoma|lymphoma|hcc|metasta\\w*|klatskin)\\b")
ca_new <- function(x) grepl(CA_NEW, x, ignore.case = TRUE, perl = TRUE)
# 含义不确定、不计入任何规则、单独列出供审查的词
AMBIG <- "\\b(tumou?r|mass|neoplasm|lesion|polyp|ipmn|cyst\\w*|adenoma)\\b"
pool <- cs[department == "General surgery" & optype %in% GI_TYPES]
pool[, `:=`(old = ca_old(dx), new = ca_new(dx), ambig = grepl(AMBIG, dx, ignore.case = TRUE, perl = TRUE))]
cand <- pool[old == TRUE]
w("\n候选病例（U1 规则：General surgery、dx 含 cancer 或独立单词 ca、optype 为 4 类之一）：", fmt_n(nrow(cand)))

# ---------- 1. dx / opname 文本清单 ----------
cnt_tab <- function(x) { d <- data.table(text = trimws(x))[, .N, by = text][order(-N, text)]
  d[is.na(text) | text == "", text := "(空白)"]; d }
md_rows <- function(d) paste0("| ", seq_len(nrow(d)), " | ", gsub("\\|", "/", d$text), " | ", fmt_n(d$N), " |")
dx_t <- cnt_tab(cand$dx); op_t <- cnt_tab(cand$opname)
diff_old <- cnt_tab(pool[old & !new]$dx); diff_new <- cnt_tab(pool[new & !old]$dx)
amb_t <- cnt_tab(pool[ambig & !old & !new]$dx)
md <- c("# U2：VitalDB 候选病例的诊断与手术名称清单（供逐条审查）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U2_vitaldb.R`　　数据：PhysioNet VitalDB 1.0.0 `clinical_data.csv`"), "",
  "范围：U1 的 1,549 例候选病例（department = General surgery；dx 含 cancer 或独立单词 ca；optype 为 Colorectal / Stomach / Biliary/Pancreas / Hepatic）。",
  "文本按原样列出（去除首尾空格），按例数从多到少排序；计数 <11 显示为 <11。本文件只有文本和计数，不含任何个人层面的数据。", "",
  sprintf("## A. dx（诊断）：%d 种不同文本", nrow(dx_t)), "", "| # | dx | 例数 |", "| --- | --- | --- |", md_rows(dx_t), "",
  sprintf("## B. opname（手术名称）：%d 种不同文本", nrow(op_t)), "", "| # | opname | 例数 |", "| --- | --- | --- |", md_rows(op_t), "",
  "## C. 肿瘤识别：新旧规则对比", "",
  paste0("比较范围：General surgery 且 optype 为 4 类之一的全部病例（不论 dx），共 ", fmt_n(nrow(pool)), " 例。"), "",
  "旧规则：`cancer|\\bca\\b`（cancer 不带单词边界）。",
  paste0("新规则：`", CA_NEW, "`（不区分大小写，全部带单词边界）。"), "",
  "### C1. 只被旧规则识别的 dx", "", "| # | dx | 例数 |", "| --- | --- | --- |", if (nrow(diff_old)) md_rows(diff_old) else "| — | （无） | — |", "",
  "### C2. 只被新规则识别的 dx", "", "| # | dx | 例数 |", "| --- | --- | --- |", if (nrow(diff_new)) md_rows(diff_new) else "| — | （无） | — |", "",
  "### C3. 两种规则都未识别、但含含义不确定的词（tumor、mass、neoplasm、lesion、polyp、IPMN、cyst、adenoma）的 dx", "",
  "这些可能是良性病变，也可能是未写明的恶性肿瘤，需要人工判断；目前不计入候选。", "",
  "| # | dx | 例数 |", "| --- | --- | --- |", if (nrow(amb_t)) md_rows(amb_t) else "| — | （无） | — |")
writeLines(md, file.path(OUT_DIR, "U2_vitaldb_names.md"), useBytes = FALSE)

w("\n## 1. 文本清单与肿瘤识别规则")
w("dx 不同文本 ", nrow(dx_t), " 种；opname 不同文本 ", nrow(op_t), " 种（清单见 output_safe/U2_vitaldb_names.md）")
RULE <- data.table(类别 = c("比较范围（General surgery × 4 类 optype）", "旧规则识别", "新规则识别", "两者都识别",
                          "只有旧规则识别", "只有新规则识别", "两者都未识别但含不确定词"),
                   例数 = fmt_n(c(nrow(pool), sum(pool$old), sum(pool$new), sum(pool$old & pool$new),
                                sum(pool$old & !pool$new), sum(!pool$old & pool$new), sum(pool$ambig & !pool$old & !pool$new))))
w(table_text(RULE))
RULE_OT <- pool[, .(旧规则 = fmt_n(sum(old)), 新规则 = fmt_n(sum(new)), 只旧 = fmt_n(sum(old & !new)), 只新 = fmt_n(sum(!old & new))), by = optype][order(optype)]
w(table_text(RULE_OT))

# ---------- 2. 同一患者多次手术 ----------
w("\n## 2. 同一患者多次手术（按 subjectid，候选 ", fmt_n(nrow(cand)), " 例）")
ps <- cand[, .N, by = subjectid]
w("不同患者：", fmt_n(nrow(ps)), "；每人 1 次 ", fmt_n(sum(ps$N == 1)), "；2 次 ", fmt_n(sum(ps$N == 2)), "；≥3 次 ", fmt_n(sum(ps$N >= 3)),
  "；涉及多次手术的病例 ", fmt_n(sum(ps$N[ps$N > 1])))
w("每名患者只保留一次手术后：", fmt_n(nrow(ps)), " 例")
# 能否判断先后：VitalDB 没有日历日期，caseid 为随机编号；各病例的 adm/dis 只相对本病例 casestart
all_ps <- cs[subjectid %in% ps[N > 1]$subjectid, .N, by = subjectid]
w("这些多次手术患者在全部 VitalDB 中的手术次数：中位 ", median(all_ps$N), "（其中有候选以外的手术的患者 ",
  fmt_n(merge(all_ps, ps, by = "subjectid")[N.x > N.y, .N]), "）")
w("注意：VitalDB 没有日历日期，caseid 是随机编号，各病例的时间都只相对本病例的 casestart，无法确定哪次手术在先。")

# ---------- 3. dis < opend 与术后住院 <1 天 ----------
w("\n## 3. 出院早于手术结束（数据错误）与术后住院 <1 天（候选病例，按 optype）")
cand[, los_d := (as.numeric(dis) - as.numeric(opend)) / 86400]
LOS <- cand[, .(候选 = fmt_n(.N), dis早于opend = fmt_n(sum(los_d < 0, na.rm = TRUE)),
                术后住院0至1天 = fmt_n(sum(los_d >= 0 & los_d < 1, na.rm = TRUE)),
                术后住院不足1天合计 = fmt_n(sum(los_d < 1, na.rm = TRUE)), 缺失 = fmt_n(sum(is.na(los_d)))), by = optype][order(optype)]
LOS <- rbind(LOS, cand[, .(optype = "合计", 候选 = fmt_n(.N), dis早于opend = fmt_n(sum(los_d < 0, na.rm = TRUE)),
                           术后住院0至1天 = fmt_n(sum(los_d >= 0 & los_d < 1, na.rm = TRUE)),
                           术后住院不足1天合计 = fmt_n(sum(los_d < 1, na.rm = TRUE)), 缺失 = fmt_n(sum(is.na(los_d))))])
w(table_text(LOS))
w("术后住院（天）= (dis − opend) / 86400。")

# ---------- 4. 信号通道 ----------
w("\n## 4. 信号通道（api.vitaldb.net/trks，只下载通道列表）")
tf <- file.path(VITALDB_DIR, "trks_raw")
if (!file.exists(tf)) {
  tmp <- paste0(tf, ".tmp"); unlink(tmp)
  withCallingHandlers(download.file("https://api.vitaldb.net/trks", tmp, mode = "wb", quiet = TRUE),
                      warning = function(e) stop("trks 下载不完整（", conditionMessage(e), "），请重新运行。"))
  file.rename(tmp, tf)
}
gz <- identical(readBin(tf, "raw", 2), as.raw(c(0x1f, 0x8b)))
trk <- fread(text = readLines(if (gz) gzfile(tf) else tf, warn = FALSE, encoding = "UTF-8"))
w("通道列表：", fmt_n(nrow(trk)), " 行；列：", paste(names(trk), collapse = ", "), "；涉及病例 ", fmt_n(uniqueN(trk$caseid)))
TR <- c(ART_MBP = "Solar8000/ART_MBP", NIBP_MBP = "Solar8000/NIBP_MBP", ART_SBP = "Solar8000/ART_SBP",
        ART_DBP = "Solar8000/ART_DBP", SNUADC_ART = "SNUADC/ART")
ct <- trk[caseid %in% cand$caseid & tname %in% TR]
has <- dcast(unique(ct[, .(caseid, tname)])[, v := TRUE], caseid ~ tname, value.var = "v", fill = FALSE)
for (k in TR) if (!k %in% names(has)) has[, (k) := FALSE]
h <- merge(cand[, .(caseid, optype, aline = !is.na(aline1) & trimws(aline1) != "")], has, by = "caseid", all.x = TRUE)
for (k in TR) h[is.na(get(k)), (k) := FALSE]
h[, ART_SBP_DBP := get(TR["ART_SBP"]) & get(TR["ART_DBP"])]
pc <- function(x) sprintf("%s (%s%%)", fmt_n(sum(x)), fmt_pct(sum(x), length(x)))
trk_tab <- function(d) d[, .(例数 = fmt_n(.N), ART_MBP = pc(get(TR["ART_MBP"])), NIBP_MBP = pc(get(TR["NIBP_MBP"])),
                            ART_SBP与DBP = pc(ART_SBP_DBP), SNUADC_ART = pc(get(TR["SNUADC_ART"])),
                            ART_MBP或SNUADC_ART = pc(get(TR["ART_MBP"]) | get(TR["SNUADC_ART"])),
                            aline1非空 = pc(aline))]
TRK <- rbind(h[, trk_tab(.SD), by = optype][order(optype)], cbind(optype = "（合计）", trk_tab(h)))
w(table_text(TRK))
w("一致性：aline1 非空但没有 ART_MBP ", fmt_n(sum(h$aline & !h[[TR["ART_MBP"]]])), "；aline1 为空但有 ART_MBP ", fmt_n(sum(!h$aline & h[[TR["ART_MBP"]]])))

# ---------- 5. 磁盘空间估计（只取 HTTP 头） ----------
w("\n## 5. 只下载 ART_MBP 与 NIBP_MBP 数值通道所需的磁盘空间")
tids <- ct[tname %in% TR[c("ART_MBP", "NIBP_MBP")], .(caseid, tname, tid)]
w("需要下载的通道：ART_MBP ", fmt_n(sum(tids$tname == TR["ART_MBP"])), " 个；NIBP_MBP ", fmt_n(sum(tids$tname == TR["NIBP_MBP"])), " 个")
set.seed(20261010)
smp <- tids[, .SD[sample(.N, min(.N, 40))], by = tname]
head_len <- function(id) tryCatch({
  hd <- curlGetHeaders(paste0("https://api.vitaldb.net/", id))
  cl <- grep("^content-length:", hd, ignore.case = TRUE, value = TRUE)
  if (length(cl)) as.numeric(trimws(sub("^[^:]*:", "", tail(cl, 1)))) else NA_real_
}, error = function(e) NA_real_)
smp[, bytes := vapply(tid, head_len, numeric(1))]
smp <- merge(smp, cand[, .(caseid, caseend = as.numeric(caseend))], by = "caseid")
if (all(is.na(smp$bytes))) {
  w("服务器的 HTTP 头没有返回大小（content-length），无法用抽样估计；见报告中的保守估算。")
  DSK <- NULL
} else {
  DSK <- smp[!is.na(bytes), .(抽样通道数 = .N, 每通道中位KB = median(bytes) / 1024, 每通道均值KB = mean(bytes) / 1024,
                               每小时记录KB = sum(bytes) / sum(caseend / 3600) / 1024), by = tname]
  tot <- merge(DSK, tids[, .(n_all = .N), by = tname], by = "tname")
  tot[, 估计总量MB := 每通道均值KB * n_all / 1024]
  w(table_text(tot[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)]))
  w("合计估计（服务器传输大小，即 gzip 压缩后）：", sprintf("%.1f MB", sum(tot$估计总量MB)))
  w("抽样：每类通道随机 40 个（种子 20261010），只发送 HEAD 请求读取 content-length，未下载任何数值。")
  fwrite(tot, file.path(OUT_DIR, "tables", "U2_disk_estimate.csv"))
}

# ---------- 6. 与 MOVER 协变量对应的字段 ----------
w("\n## 6. 与 MOVER 协变量对应的字段及缺失率（候选病例）")
miss <- function(v) { x <- cand[[v]]; if (is.character(x)) x[trimws(x) == ""] <- NA; x }
COV <- data.table(
  MOVER协变量 = c("年龄", "性别", "ASA", "手术类型", "入路（腔镜/机器人 vs 开腹）", "手术时长", "手术时长", "高血压", "糖尿病",
                "CKD（术前肌酐 → eGFR）", "贫血（术前血红蛋白）", "急诊",
                "（MOVER 无）术中失血", "（MOVER 无）输红细胞", "（MOVER 无）输血浆", "（MOVER 无）麻黄碱", "（MOVER 无）去氧肾上腺素",
                "（MOVER 无）肾上腺素", "（MOVER 无）晶体液", "（MOVER 无）胶体液", "（MOVER 无）尿量"),
  VitalDB字段 = c("age", "sex", "asa", "optype", "approach", "opstart", "opend", "preop_htn", "preop_dm", "preop_cr", "preop_hb", "emop",
                "intraop_ebl", "intraop_rbc", "intraop_ffp", "intraop_eph", "intraop_phe", "intraop_epi",
                "intraop_crystalloid", "intraop_colloid", "intraop_uo"))
COV <- COV[VitalDB字段 %in% names(cand)]
cp <- fread(file.path(VITALDB_DIR, "clinical_parameters.csv"))
COV <- merge(COV, cp[, .(VitalDB字段 = Parameter, 单位 = Unit)], by = "VitalDB字段", all.x = TRUE, sort = FALSE)
COV[, `:=`(类型 = vapply(VitalDB字段, function(v) class(cand[[v]])[1], ""),
           缺失率 = vapply(VitalDB字段, function(v) sprintf("%.1f%%", 100 * mean(is.na(miss(v)))), ""),
           为0的比例 = vapply(VitalDB字段, function(v) { x <- miss(v); if (is.numeric(x)) sprintf("%.1f%%", 100 * mean(x == 0, na.rm = TRUE)) else "" }, ""))]
setcolorder(COV, c("MOVER协变量", "VitalDB字段"))
w(table_text(COV))
w("手术时长 = opend − opstart；opstart、opend 同时非缺失的比例：", sprintf("%.1f%%", 100 * mean(!is.na(cand$opstart) & !is.na(cand$opend))))
for (v in c("sex", "asa", "approach", "emop", "preop_htn", "preop_dm")) {
  if (!v %in% names(cand)) next
  w("\n  -- ", v, " 取值"); w(table_text(safe_freq(as.character(miss(v)))))
}
w("\n说明：术中药物与输血字段为 0 时，可能表示「未使用」，也可能表示「未记录」，文档未区分；缺失率只统计空值。")
w("VitalDB 没有 MOVER 那样的 ICD 诊断，所以慢性肾病、心衰等合并症只能由术前检验（preop_cr 等）或 preop_htn/preop_dm 代替。")
fwrite(COV, file.path(OUT_DIR, "tables", "U2_covariate_map.csv"))
fwrite(TRK, file.path(OUT_DIR, "tables", "U2_tracks.csv"))
fwrite(LOS, file.path(OUT_DIR, "tables", "U2_los_check.csv"))
rep_$close()
