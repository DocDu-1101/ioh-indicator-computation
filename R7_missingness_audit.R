# ============================================================
# 投稿前审查 阶段 7（第一部分：描述性审计，不涉及暴露–结局关联）
# A. 急诊变量全为 0：是队列确实无急诊，还是识别规则没抓到？
# B. 输血：用药表与 flowsheet 中的血制品记录
# C. 术中出血量（QBL）记录质量与缺失机制（按术式、入路、监测来源）
# D. BMI 多重插补的诊断（插补值 vs 观测值分布；与 05 完全相同的插补模型与种子）
# 只输出汇总：output_safe/R7_missingness_audit.txt
# ============================================================
source("config.R")
need_pkgs(c("arrow", "mice"))
suppressPackageStartupMessages({ library(arrow); library(mice) })
rep_ <- open_report(file.path(OUT_DIR, "R7_missingness_audit.txt"))
w <- rep_$w
w("缺失值与「无记录」审计（投稿前审查阶段 7，第一部分）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
a <- merge(a, cand[, .(LOG_ID, MRN)], by = "LOG_ID")
info_all <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
info <- info_all[LOG_ID %in% a$LOG_ID]

# ---------- A. 急诊 ----------
w("\n## A. 急诊识别")
pn_all <- toupper(info_all$PRIMARY_PROCEDURE_NM)
w("全库手术名称含 EMERGEN：", fmt_n(sum(grepl("EMERGEN", pn_all))), " / ", fmt_n(nrow(info_all)), "；含 URGENT：", fmt_n(sum(grepl("URGENT", pn_all))))
w("分析队列手术名称含 EMERGEN：", fmt_n(sum(grepl("EMERGEN", toupper(info$PRIMARY_PROCEDURE_NM)))))
w("\n  -- 全库 ASA_RATING 文本取值（检查是否有「E」急诊后缀）")
w(table_text(safe_freq(info_all$ASA_RATING, top = 20)))
w("  全库 ASA_RATING 含 E 后缀（如 3E）的手术：", fmt_n(sum(grepl("[0-9]\\s*E\\b", info_all$ASA_RATING))))
w("\n  -- 分析队列 PATIENT_CLASS_NM")
w(table_text(safe_freq(info$PATIENT_CLASS_NM)))
w("\n  -- 全库 PATIENT_CLASS_NM（看是否存在急诊类别）")
w(table_text(safe_freq(info_all$PATIENT_CLASS_NM, top = 20)))
info[, `:=`(adm = parse_dt(HOSP_ADMSN_TIME), in_or = parse_dt(IN_OR_DTTM))]
gap_h <- as.numeric(difftime(info$in_or, info$adm, units = "hours"))
w(sprintf("\n分析队列：入院到入手术室的时间（小时）P10 %.1f，P25 %.1f，中位 %.1f，P75 %.1f，P90 %.1f；入院 >24 小时后才手术：%s",
          quantile(gap_h, .1, na.rm = TRUE), quantile(gap_h, .25, na.rm = TRUE), median(gap_h, na.rm = TRUE),
          quantile(gap_h, .75, na.rm = TRUE), quantile(gap_h, .9, na.rm = TRUE), fmt_n(sum(gap_h > 24, na.rm = TRUE))))
w("（入院当天手术多为择期；入院后数天手术可能是择期住院准备，也可能是急诊或住院期间决定的手术，无法区分）")

# ---------- B. 输血 ----------
w("\n## B. 输血记录")
meds <- as.data.table(read_parquet(file.path(LOCAL_DIR, "meds_cohort_times.parquet")))[MRN %in% a$MRN]
BP_PAT <- "RED BLOOD|\\bRBC\\b|PRBC|PACKED (RED|CELL)|FRESH FROZEN|\\bFFP\\b|PLASMA, FROZEN|PLATELET|CRYOPRECIP|WHOLE BLOOD|BLOOD PRODUCT|TRANSFUS"
bm <- meds[grepl(BP_PAT, toupper(MEDICATION_NM)) & !grepl("PLASMA-LYTE|PLASMALYTE", toupper(MEDICATION_NM))]
w("用药表中血制品类名称的行数（分析队列患者，任意时间）：", fmt_n(nrow(bm)))
if (nrow(bm)) {
  w(table_text(safe_freq(bm$MEDICATION_NM, top = 20)))
  bm[, t := parse_dt(MED_ACTION_TIME, "MED_ACTION_TIME")]
  bm <- merge(bm, merge(a[, .(LOG_ID, MRN)], info[, .(LOG_ID, in_or)], by = "LOG_ID")[, .(MRN, LOG_ID, in_or)], by = "MRN", allow.cartesian = TRUE)
  w("  其中给药时间在入室前后 12 小时内的手术数：", fmt_n(uniqueN(bm[abs(as.numeric(difftime(t, in_or, units = "hours"))) <= 12]$LOG_ID)))
}
bl <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_blood_parts"), "\\.parquet$", full.names = TRUE),
                       function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% a$LOG_ID]
ba <- bl[grepl("Blood Administration", FLO_NAME)]
w("flowsheet「Blood Administration」模板（输血期间的生命体征记录）：涉及手术 ", fmt_n(uniqueN(ba$LOG_ID)), "；按 RECORD_TYPE：")
w(table_text(ba[, .(手术数 = fmt_n(uniqueN(LOG_ID))), by = RECORD_TYPE]))
w("说明：术中（INTRA-OP）有输血模板记录的手术 <11；用药表中也未见可靠的术中血制品记录。",
  "因此「无记录」不能等同于「未输血」——术中输血可能记录在麻醉记录的其他位置（MOVER 未提供）。正文写「未能可靠识别」。")

# ---------- C. 出血量 ----------
w("\n## C. 术中出血量（QBL）记录质量与缺失机制")
info[, out_or := parse_dt(OUT_OR_DTTM)]
q <- merge(bl[grepl("QBL|EBL|[Bb]lood [Ll]oss", FLO_DISPLAY_NAME)], info[, .(LOG_ID, in_or, out_or)], by = "LOG_ID")
q[, `:=`(t = parse_dt(RECORDED_TIME, "RECORDED_TIME"), val = suppressWarnings(as.numeric(MEAS_VALUE)))]
qi <- q[t >= in_or & t <= out_or + 3600 & !is.na(val) & val >= 0 & val <= 20000]
setorder(qi, LOG_ID, t)
per <- qi[, .(n_rec = .N, monotone = all(diff(val) >= 0), max_v = max(val), sum_v = sum(val)), by = LOG_ID]
w("有 QBL 记录的手术：", fmt_n(nrow(per)), " / ", fmt_n(nrow(a)), sprintf("（%.1f%%）", 100 * nrow(per) / nrow(a)))
w("每台手术 QBL 记录条数：中位 ", median(per$n_rec), "；只有 1 条的手术 ", fmt_n(sum(per$n_rec == 1)))
mult <- per[n_rec > 1]
w("多条记录的手术中，数值随时间单调不减（符合累计值）的比例：", if (nrow(mult) >= MIN_CELL) sprintf("%.1f%%（%s 台）", 100 * mean(mult$monotone), fmt_n(nrow(mult))) else "<11 台，不报告")
w(sprintf("出血量（取最大值）中位 %.0f mL（IQR %.0f–%.0f）；为 0 的手术 %s", median(per$max_v), quantile(per$max_v, .25), quantile(per$max_v, .75), fmt_n(sum(per$max_v == 0))))
a[, has_ebl := LOG_ID %in% per$LOG_ID]
a[, approach := fifelse(mis == 1, "腔镜/机器人", "开腹")]
w("\n  -- 出血量记录覆盖率：按手术类型、入路、监测来源（缺失机制）")
for (v in c("proc_group", "approach", "bp_source")) {
  t <- a[, .(手术数 = fmt_n(.N), 有记录 = fmt_n(sum(has_ebl)), 覆盖率 = sprintf("%.1f%%", 100 * mean(has_ebl))), by = v]
  w(table_text(t))
}
w(sprintf("有/无记录者的手术时长中位数：%.0f vs %.0f 分钟；暴露 MAP<65 分钟中位数：%.0f vs %.0f",
          median(a[has_ebl == TRUE]$case_min), median(a[has_ebl == FALSE]$case_min),
          median(a[has_ebl == TRUE]$min_below65), median(a[has_ebl == FALSE]$min_below65)))
w("（缺失明显依赖术式和入路时，缺失不是完全随机；腔镜手术出血少、可能不记录，「无记录」可能部分代表出血很少）")
fwrite(per[, .(n = .N, monotone_pct = 100 * mean(monotone[n_rec > 1]))], file.path(OUT_DIR, "tables", "R7_qbl_quality.csv"))

# ---------- D. BMI 插补诊断 ----------
w("\n## D. BMI 多重插补（与 05 完全相同的插补模型和种子）")
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, `:=`(log_dur = log(case_min), x10 = min_below65 / 10)]
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
setorder(a, LOG_ID)
mi_dat <- as.data.frame(droplevels(a)[, c("primary", "x10", COVS, "bmi"), with = FALSE])
imp <- mice(mi_dat, m = 20, seed = 20261009, printFlag = FALSE)
w("插补方法（mice 默认）：", paste(sprintf("%s = %s", names(imp$method)[imp$method != ""], imp$method[imp$method != ""]), collapse = "；"))
w("插补模型中的变量（predictorMatrix 中 BMI 一行）：", paste(colnames(imp$predictorMatrix)[imp$predictorMatrix["bmi", ] == 1], collapse = ", "))
w("m = ", imp$m, "；迭代次数 maxit = ", imp$iteration, "；BMI 缺失 ", fmt_n(sum(is.na(mi_dat$bmi))), sprintf("（%.1f%%）", 100 * mean(is.na(mi_dat$bmi))))
obs <- mi_dat$bmi[!is.na(mi_dat$bmi)]; impv <- unlist(imp$imp$bmi)
qq <- function(x) paste(sprintf("%.1f", quantile(x, c(.05, .25, .5, .75, .95))), collapse = " / ")
w("BMI 分位数（P5 / P25 / 中位 / P75 / P95）：观测值 ", qq(obs), "；插补值（20 次合并）", qq(impv))
w(sprintf("均值：观测 %.2f，插补 %.2f；标准差：观测 %.2f，插补 %.2f", mean(obs), mean(impv), sd(obs), sd(impv)))
cm <- sapply(seq_len(ncol(imp$chainMean["bmi", , ])), function(k) imp$chainMean["bmi", imp$iteration, k])
w(sprintf("各插补最后一次迭代的 BMI 插补均值范围：%.2f–%.2f（收敛诊断：各链末端均值应相近）", min(cm), max(cm)))
w("假设：完整病例分析在「BMI 缺失与结局无关（给定协变量）」时无偏；多重插补假设随机缺失（MAR，缺失只依赖模型中的已观测变量，包括结局）。",
  "两者都不能排除非随机缺失（例如身高未测与病情有关）。")
rep_$close()
