# ============================================================
# 升级第 3 批（U3c）：MOVER 与 VitalDB 的术中低血压暴露分布并列表（只做描述，不涉及结局）
# MOVER：R0 分析队列（730 台），用 R_exposure_engine.R 的 bp_metrics() 按两种时间窗重算：
#        入/出手术室（R0 原版本，用于核对与 03 一致）和麻醉开始至结束（跨队列比较用，与 R5 第 D 节相同）
# VitalDB：U3b 的主分析（结直肠 + 胃 + 胰腺）与全部类别（五组）；麻醉开始至结束；有创压每分钟中位数；袖带每次测量一行
# 只从 analysis_data.csv 读取 LOG_ID 与 proc_group（不读任何结局列）
# 输出：output_safe/U3c_exposure_compare.txt、output_safe/tables/U3c_exposure_compare.csv
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("R_exposure_engine.R")
options(width = 220)

# ---------- MOVER ----------
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
ana  <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"), select = c("LOG_ID", "proc_group"))
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ana$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM), an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
info[, win_end   := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]
win_or <- info[, .(LOG_ID, win_start, win_end)]
win_an <- info[, .(LOG_ID, win_start = an_s, win_end = an_e)][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE),
                        function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% ana$LOG_ID]
bp <- prep_bp_rows(raw); rm(raw)
m_or <- merge(bp_metrics(bp, win_or, carry = 15), ana, by = "LOG_ID")
m_an <- merge(bp_metrics(bp, win_an, carry = 15), ana, by = "LOG_ID")

# ---------- VitalDB ----------
LOC <- "vitaldb_local"
ids <- fread(file.path(LOC, "cohort_r2_ids.csv"))
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)
rd <- as.data.table(read_parquet(file.path(LOC, "bp_readings_r2.parquet")))
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
win_v <- cs[caseid %in% ids$caseid, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))][
  !is.na(win_start) & !is.na(win_end) & win_end > win_start]
rd_min <- rd[caseid %in% ids$caseid & val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
bp_v <- rd_min[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE,
                   source = fifelse(src == "art", "有创动脉", "无创袖带"))]
v <- bp_metrics(bp_v, win_v, carry = 15)

# ---------- 并列表 ----------
# 百分比：该计数或其补数 <11 时隐藏（否则可由例数反推小格子）
pc <- function(b) { k <- sum(b); n <- length(b); if (k < MIN_CELL || n - k < MIN_CELL) "--" else sprintf("%.1f%%", 100 * k / n) }
row <- function(x, cohort, version, grp = "全部") {
  if (nrow(x) < MIN_CELL) return(data.table(队列 = cohort, 版本 = version, 术式组 = grp, 例数 = fmt_n(nrow(x))))
  q <- function(z, d = 0) { s <- quantile(z, c(.25, .5, .75), na.rm = TRUE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), s[2], s[1], s[3]) }
  data.table(队列 = cohort, 版本 = version, 术式组 = grp, 例数 = fmt_n(nrow(x)),
             有创来源 = pc(x$bp_source == "有创动脉"),
             监测分钟_中位IQR = q(x$monitored_min), MAP65分钟_中位IQR = q(x$min_below), 中位数 = sprintf("%.1f", median(x$min_below)),
             任一低于65 = pc(x$min_below > 0), 至少15分钟 = pc(x$min_below >= 15),
             至少15分钟_n = fmt_n(sum(x$min_below >= 15)), TWA65_中位IQR = q(x$twa, 2))
}
GR <- c("结直肠", "胃", "胰腺", "肝胆", "食管")
TAB <- rbindlist(list(
  row(m_or, "MOVER", "入/出手术室（R0 原版本）"),
  row(m_an, "MOVER", "麻醉开始至结束（跨队列比较用）"),
  row(v[LOG_ID %in% as.character(ids[cohort == "main"]$caseid)], "VitalDB", "主分析（结直肠+胃+胰腺），麻醉开始至结束"),
  row(v[LOG_ID %in% as.character(ids[cohort == "all"]$caseid)], "VitalDB", "全部类别（五组），麻醉开始至结束"),
  rbindlist(lapply(GR, function(g) row(m_an[proc_group == g], "MOVER", "麻醉开始至结束", g))),
  rbindlist(lapply(GR, function(g) row(v[LOG_ID %in% as.character(ids[cohort == "all" & grp == g]$caseid)], "VitalDB", "全部类别，麻醉开始至结束", g)))
), fill = TRUE)

rep_ <- open_report(file.path(OUT_DIR, "U3c_exposure_compare.txt"))
w <- rep_$w
w("U3c MOVER 与 VitalDB 的术中低血压暴露分布（只做描述，不涉及结局）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("算法：R_exposure_engine.R 的 bp_metrics()；MAP 伪差范围 20–200；读数延续上限 15 分钟；有创读数 ≥10 个的手术整台用有创，否则用袖带。")
w("MOVER 读数为 flowsheet 记录（有创约每分钟一次）；VitalDB 有创为每分钟中位数，袖带为每次测量一行。")
w("\n核对：MOVER 入/出手术室版本与 03 的 exposure_ioh.csv 一致性见 R5（引擎逐台一致）；本表该行应为中位 9（2–27）、任一 79.6%。")
w("MOVER 麻醉时间窗：有麻醉起止时间的手术 ", fmt_n(nrow(m_an)), " / ", fmt_n(nrow(ana)))
w(table_text(TAB))
w("\n术式组 = MOVER 的 proc_group 与 VitalDB 的 opname 映射（U3_whitelist.R）；计数 <11 的组只显示例数；某计数或其补数 <11 时百分比显示为 --。")
fwrite(TAB, file.path(OUT_DIR, "tables", "U3c_exposure_compare.csv"))

# ---------- 协变量分布（不涉及结局） ----------
source("U_vitaldb_prep.R")
mc <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"),
            select = c("LOG_ID", "age", "female", "bmi", "asa", "egfr", "base_hb", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "mis", "case_min"))
mc[, `:=`(asa3 = fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), ckd_lab = as.integer(egfr < 60),
          anemia_lab = as.integer(fifelse(female == 1, base_hb < 12, base_hb < 13)))]
mc <- merge(mc, info[, .(LOG_ID, an_min = as.numeric(difftime(an_e, an_s, units = "mins")))], by = "LOG_ID", all.x = TRUE)
vc <- vitaldb_covariates(cs[caseid %in% ids$caseid])
vc[, asa3c := as.character(asa3)]
qd <- function(x, d = 0) { s <- quantile(x, c(.25, .5, .75), na.rm = TRUE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), s[2], s[1], s[3]) }
pb <- function(b) { b <- b[!is.na(b)]; pc(b == 1) }
pm <- function(x) sprintf("%.1f%%", 100 * mean(is.na(x)))
cov_col <- function(age, female, bmi, asa3, mis, dur, htn, dm, egfr, ckd_lab, anemia_lab, hb, ckd_dx = NULL, anemia_dx = NULL) {
  c(年龄_中位IQR = qd(age), 女性 = pb(female), BMI_中位IQR = qd(bmi, 1),
    ASA_1至2 = pc(asa3[!is.na(asa3)] == "1-2"), ASA_3 = pc(asa3[!is.na(asa3)] == "3"), ASA_4至5 = pc(asa3[!is.na(asa3)] == "4-5"), ASA缺失 = pm(asa3),
    腔镜或机器人 = pb(mis), 时长分钟_中位IQR = qd(dur), 高血压 = pb(htn), 糖尿病 = pb(dm),
    eGFR_中位IQR = qd(egfr), eGFR低于60 = pb(ckd_lab), 贫血_化验定义 = pb(anemia_lab), 血红蛋白_中位IQR = qd(hb, 1),
    慢性肾病_诊断定义 = if (is.null(ckd_dx)) "无此字段" else pb(ckd_dx), 贫血_诊断定义 = if (is.null(anemia_dx)) "无此字段" else pb(anemia_dx),
    eGFR缺失 = pm(egfr), 血红蛋白缺失 = pm(hb))
}
COVT <- data.table(变量 = names(cov_col(1, 1, 1, "1-2", 1, 1, 1, 1, 1, 1, 1, 1)),
  `MOVER（730）` = cov_col(mc$age, mc$female, mc$bmi, mc$asa3, mc$mis, mc$case_min, mc$dx_htn, mc$dx_dm, mc$egfr, mc$ckd_lab, mc$anemia_lab, mc$base_hb, mc$dx_ckd, mc$dx_anemia),
  `VitalDB 主分析（1,363）` = with(vc[caseid %in% ids[cohort == "main"]$caseid], cov_col(age_num, female, as.numeric(bmi), asa3c, mis, dur_min, htn, dm, egfr, ckd, anemia, hb)),
  `VitalDB 全部类别（1,619）` = with(vc[caseid %in% ids[cohort == "all"]$caseid], cov_col(age_num, female, as.numeric(bmi), asa3c, mis, dur_min, htn, dm, egfr, ckd, anemia, hb)))
w("\n## 协变量分布（不涉及结局）")
w("MOVER：时长为入/出手术室（R0 的 case_min），高血压/糖尿病为诊断定义；VitalDB：时长为麻醉开始至结束，高血压/糖尿病为术前字段（preop_htn/preop_dm）。")
w("化验定义：eGFR（CKD-EPI 2021）<60；贫血 = 血红蛋白 <13 g/dL（男）/ <12 g/dL（女）。MOVER 的化验定义只在有化验者中计算（R0 阶段 4 的敏感性分析定义）。")
w(table_text(COVT))
w("MOVER 麻醉时长（分钟）中位（IQR）：", qd(mc$an_min), "（供与 VitalDB 的麻醉时长对照）")
fwrite(COVT, file.path(OUT_DIR, "tables", "U3c_covariate_compare.csv"))
rep_$close()
