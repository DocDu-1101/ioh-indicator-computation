# ============================================================
# U23 第 1 节（2026-10-20）：开工前只读核对。不读取任何结局字段，只输出汇总计数（<11 规则，CLAUDE.md §一.4）
#   1. R0 敏感性分析 7 的升压药清单与时间窗（05_main_analysis.R 第 354–387 行，原样复现筛选条件），列出药名
#   2. 这些记录在出入手术室时间窗内的剂量单位（DOSE_UNIT_NM）与药名（MEDICATION_NM）；用药表是否有 DISPLAY_NAME 字段（只读表头）
#   3. 模块 B 调整 (c) 的 VitalDB 输血变量；4. VitalDB 主要人群所需字段（只读表头与代码）；5. R0 三分位与 log 住院天数模型的代码位置
# 输出：output_safe/U23_input_check.md
# ============================================================
source("config.R")
suppressPackageStartupMessages(library(arrow))
out <- c("# U23 开工前只读核对", "", paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U23_check_inputs.R`（不读取结局字段；计数 <11 显示为 <11）"), "")
add <- function(...) out <<- c(out, ...)
mdt <- function(d) c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
fn <- function(n) vapply(n, fmt_n, "")

# ---------- 1–2. MOVER 升压药（与 05_main_analysis.R 敏感性分析 7 相同的筛选） ----------
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "min_below65"), colClasses = list(character = "LOG_ID"))
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
a <- merge(a, cand, by = "LOG_ID")
info <- fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
a <- merge(a, info[, .(LOG_ID, in_or, out_or)], by = "LOG_ID"); stopifnot(nrow(a) == 730)
md <- as.data.table(read_parquet(file.path(LOCAL_DIR, "meds_intraop_dose.parquet")))
cols_cache <- names(md)
md[, t := parse_dt(MED_ACTION_TIME, "MED_ACTION_TIME")]
md <- merge(md, a[, .(MRN, LOG_ID, in_or, out_or)], by = "MRN", allow.cartesian = TRUE)[t >= in_or & t <= out_or]
VASO_RE <- "PHENYLEPHRINE|NOREPINEPHRINE|EPHEDRINE|VASOPRESSIN|EPINEPHRINE"
GIVEN <- c("Given", "New Bag", "Bolus", "Fluid - Given by Anesthesia", "Given by Other", "Rate Change", "Restarted", "Rate Verify")
v <- md[grepl(VASO_RE, MEDICATION_NM) & !grepl("LIDOCAINE|BUPIVACAINE|ROPIVACAINE", MEDICATION_NM) & MAR_ACTION_NM %in% GIVEN]
n_vaso <- uniqueN(v$LOG_ID)
v[, drug := fcase(grepl("NOREPINEPHRINE", MEDICATION_NM), "norepinephrine", grepl("PHENYLEPHRINE", MEDICATION_NM), "phenylephrine",
                  grepl("VASOPRESSIN", MEDICATION_NM), "vasopressin", grepl("EPHEDRINE", MEDICATION_NM), "ephedrine", grepl("EPINEPHRINE", MEDICATION_NM), "epinephrine")]
stopifnot(!anyNA(v$drug))
v[, unit_inf := grepl("/min|/hr", DOSE_UNIT_NM, ignore.case = TRUE)]; v[, name_inf := grepl("infusion", MEDICATION_NM, ignore.case = TRUE)]
v[, infusion := unit_inf | name_inf]
s <- v[, .(any_inf = any(infusion), inf_unit = any(unit_inf), inf_name_only = any(name_inf & !unit_inf) & !any(unit_inf)), by = LOG_ID]
hdr <- readLines(find_file("patient_medications"), n = 1, warn = FALSE)
add("## 1. R0 敏感性分析 7 的升压药定义（05_main_analysis.R 第 354–387 行）", "",
    "- 药物（MEDICATION_NM 正则，区分大小写）：PHENYLEPHRINE、NOREPINEPHRINE、EPHEDRINE、VASOPRESSIN、EPINEPHRINE；排除含 LIDOCAINE、BUPIVACAINE、ROPIVACAINE 的记录（局麻药中的肾上腺素）。",
    paste0("- 给药动作（MAR_ACTION_NM）限于：", paste(GIVEN, collapse = "、"), "。"),
    "- 时间窗：MED_ACTION_TIME 在出入手术室时间之间（含端点；IN_OR_DTTM–OUT_OR_DTTM）。",
    paste0("- 复现：R0 队列 730 台中用过升压药的手术 ", fmt_n(n_vaso), " 台（R0 报告 593 台）", if (n_vaso == 593) "，一致。" else "，**不一致**。"), "",
    "### 时间窗内的升压药药名（MEDICATION_NM）与记录数", "", mdt(v[, .(记录数 = .N, 手术数 = uniqueN(LOG_ID)), by = .(药物 = drug, MEDICATION_NM)][order(药物, -记录数)][, `:=`(记录数 = fn(记录数), 手术数 = fn(手术数))]), "")
add("## 2. 剂量单位与输注判定", "",
    paste0("- 用药表字段（表头）：", hdr), paste0("- 缓存 meds_intraop_dose.parquet 的字段：", paste(cols_cache, collapse = "、")),
    paste0("- DISPLAY_NAME 字段：", if (grepl("DISPLAY", hdr, ignore.case = TRUE)) "存在" else "**不存在**（用药表与缓存中都没有；药名规则只能用 MEDICATION_NM）"), "",
    "### 剂量单位（DOSE_UNIT_NM）× 药物（升压药记录数）", "",
    mdt(dcast(v[, .N, by = .(单位 = fifelse(is.na(DOSE_UNIT_NM) | DOSE_UNIT_NM == "", "（缺）", DOSE_UNIT_NM), drug)], 单位 ~ drug, value.var = "N", fill = 0)[, lapply(.SD, function(z) if (is.numeric(z)) fn(z) else z)]), "",
    "### 给药动作（MAR_ACTION_NM）× 药物（升压药记录数）", "",
    mdt(dcast(v[, .N, by = .(动作 = MAR_ACTION_NM, drug)], 动作 ~ drug, value.var = "N", fill = 0)[, lapply(.SD, function(z) if (is.numeric(z)) fn(z) else z)]), "",
    "### 输注判定规则（U23 计划 P1）的命中", "",
    paste0("- 剂量单位含 /min 或 /hr 的记录：", fmt_n(sum(v$unit_inf)), " 条（", fmt_n(uniqueN(v[unit_inf == TRUE]$LOG_ID)), " 台手术）"),
    paste0("- MEDICATION_NM 含 infusion（不分大小写）的记录：", fmt_n(sum(v$name_inf)), " 条；其中单位不含 /min、/hr 的：", fmt_n(sum(v$name_inf & !v$unit_inf)), " 条"),
    paste0("- 缺剂量单位的升压药记录：", fmt_n(sum(is.na(v$DOSE_UNIT_NM) | v$DOSE_UNIT_NM == "")), " 条"),
    paste0("- 手术分类：未用升压药 ", fmt_n(730 - n_vaso), "；只用推注 ", fmt_n(sum(!s$any_inf)), "；用过任何输注 ", fmt_n(sum(s$any_inf)),
           "（其中只靠药名规则判为输注的手术 ", fmt_n(sum(s$inf_name_only)), "）"), "")

# ---------- 3–4. VitalDB ----------
vh <- names(fread(file.path(VITALDB_DIR, "clinical_data.csv"), nrows = 0))
need <- c("intraop_rbc", "intraop_ffp", "anestart", "aneend", "opend", "dis", "death_inhosp")
eng <- readLines("R_exposure_engine.R", encoding = "UTF-8", warn = FALSE)
add("## 3. 模块 B 调整 (c) 的 VitalDB 输血变量", "",
    "- U6_moduleB_vitaldb.R 第 121–123 行：clinical_data.csv 的 intraop_rbc 与 intraop_ffp（数值），any_tx = (intraop_rbc + intraop_ffp > 0)；调整 (c) 先取 rbc、ffp、eph、phe、epi 都不缺的病例（n = 1,326）。",
    paste0("- 字段存在（只读表头）：", paste(sprintf("%s %s", need[1:2], ifelse(need[1:2] %in% vh, "存在", "**缺失**")), collapse = "；")), "",
    "## 4. VitalDB 主要人群的字段（模块 B / H 同一暴露引擎）", "",
    "- 人群与暴露：U12_lib.R::pop_VDB()（与模块 B 主要人群相同：cohort_r2_sens_ids.csv 的「主分析（参照）」，麻醉时间窗，bp_metrics，延续 15 分钟）。",
    paste0("- 暴露引擎 R_exposure_engine.R::bp_metrics() 的输出含 monitored_min、auc、twa（twa = auc / monitored_min）：",
           if (all(vapply(c("monitored_min = sum\\(dur\\)", "auc = sum", "twa = sum"), function(p) any(grepl(p, eng)), TRUE))) "确认" else "**未找到**", "。"),
    "- 手术时长：U_vitaldb_prep.R::vitaldb_covariates() 中 dur_min = (aneend − anestart) / 60，log_dur = log(dur_min)（麻醉时间窗）。",
    "- 术后住院天数：U_vitaldb_prep.R::vitaldb_outcome() 中 post_los = (dis − opend) / 86400（结局字段；本核对只读表头，未读取取值）。",
    paste0("- 字段存在（只读表头）：", paste(sprintf("%s %s", need[3:7], ifelse(need[3:7] %in% vh, "存在", "**缺失**")), collapse = "；")), "",
    "## 5. R0 事后分析的两个模型", "",
    "- 手术时长三分位：05d_posthoc3.R 第 122–136 行。切点 quantile(case_min, c(0, 1/3, 2/3, 1))，cut(include.lowest = TRUE)；各三分位内分别拟合 fit_lin()（线性每 10 分钟，协变量 COVS，**含 log_dur**）；交互检验为 glm(primary ~ x10 + dur_t + COVS) 对 glm(primary ~ x10 + dur_t + x10:dur_t + COVS) 的似然比检验（2 df），**log_dur 仍在模型中**。",
    "- log 术后住院天数：R8_outcomes.R 第 72–76 行。dl = 存活者（death == 0）且 post_los > 0；lm(log(post_los) ~ x10 + COVS)；报告 exp(β) 每 10 分钟（几何均数比值）。估计值已保存在 output_safe/tables/R8_estimates.csv（比值与 95% CI 约 15 位有效数字），exp(6β) 可由已保存值的 6 次方直接换算（CI 端点同样），不需重拟合；U23 真实运行时另按原代码重拟合一次，只作核对。", "")
writeLines(out, file.path(OUT_DIR, "U23_input_check.md"), useBytes = TRUE)
message("完成：output_safe/U23_input_check.md")
