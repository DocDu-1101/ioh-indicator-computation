# ============================================================
# 投稿前审查 阶段 7，第二部分
# 【post hoc，投稿前审查时新增，结果已知后制定；定义已于运行前写入 deviations.md（commit 7c234c2）】
# (1) 有 QBL 记录的子集中加入 log(1 + 出血量)（最大值；变体：多条记录取和）
# (2) 排除入院 >24 小时后才手术者（急诊的替代指标）
# 只输出汇总：output_safe/R7b_missingness_posthoc.txt、tables/R7b_estimates.csv
# ============================================================
source("config.R")
need_pkgs(c("arrow", "rms"))
suppressPackageStartupMessages({ library(arrow); library(rms) })
rep_ <- open_report(file.path(OUT_DIR, "R7b_missingness_posthoc.txt"))
w <- rep_$w
w("缺失值相关敏感性分析【post hoc，投稿前审查时新增，结果已知后制定】    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, `:=`(log_dur = log(case_min), x10 = min_below65 / 10)]
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
info[, `:=`(adm = parse_dt(HOSP_ADMSN_TIME), in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM))]

bl <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_blood_parts"), "\\.parquet$", full.names = TRUE),
                       function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% a$LOG_ID]
q <- merge(bl[grepl("QBL|EBL|[Bb]lood [Ll]oss", FLO_DISPLAY_NAME)], info[, .(LOG_ID, in_or, out_or)], by = "LOG_ID")
q[, `:=`(t = parse_dt(RECORDED_TIME, "RECORDED_TIME"), val = suppressWarnings(as.numeric(MEAS_VALUE)))]
q <- q[t >= in_or & t <= out_or + 3600 & !is.na(val) & val >= 0 & val <= 20000]
ebl <- q[, .(ebl_max = max(val), ebl_sum = sum(val)), by = LOG_ID]
a <- merge(a, ebl, by = "LOG_ID", all.x = TRUE)
a <- merge(a, info[, .(LOG_ID, gap_h = as.numeric(difftime(in_or, adm, units = "hours")))], by = "LOG_ID", all.x = TRUE)

EST <- list()
fit <- function(lab, d, extra = character(0)) {
  d <- droplevels(d)
  g <- glm(as.formula(paste("primary ~ x10 +", paste(c(COVS, extra), collapse = " + "))), data = d, family = binomial)
  b <- unname(coef(g)["x10"]); se <- sqrt(vcov(g)["x10", "x10"])
  assign("dd", datadist(d), envir = .GlobalEnv); options(datadist = "dd")
  f <- lrm(as.formula(paste("primary ~ rcs(min_below65, 3) +", paste(c(COVS, extra), collapse = " + "))), data = d)
  an <- anova(f); ps <- an[grep("^min_below65", rownames(an))[1], "P"]
  r <- c(or = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se)))
  w(sprintf("  %s：n = %s，事件 %s，每 10 分钟 OR %.2f（%.2f–%.2f），P = %.3f；样条整体 P = %.3f",
            lab, fmt_n(nrow(d)), fmt_n(sum(d$primary)), r["or"], r["lo"], r["hi"], r["p"], ps))
  EST[[length(EST) + 1]] <<- data.table(section = "R7b_posthoc", label = lab, unit = "per 10 min", or = r["or"], lo = r["lo"], hi = r["hi"],
                                        p = r["p"], n = nrow(d), events = sum(d$primary), p_spline = ps, note = "post hoc (pre-submission review)")
}
w("\n## 1. 术中出血量（有 QBL 记录的子集）")
d1 <- a[!is.na(ebl_max)]
d1[, `:=`(log_ebl_max = log1p(ebl_max), log_ebl_sum = log1p(ebl_sum))]
fit("出血子集，不加出血量", d1)
fit("出血子集，+ log(1+出血量，最大值)", d1, "log_ebl_max")
fit("出血子集，+ log(1+出血量，多条记录取和)", d1, "log_ebl_sum")
w("  解读：出血既可能导致低血压（混杂），也可能是低血压的后果或治疗反应的一部分（中介）；加入后若 OR 下降，不能区分是混杂被控制还是效应被部分阻断。",
  "且有记录者不是随机样本（覆盖率随术式变化 57%–83%）。")
w("\n## 2. 排除入院 >24 小时后才手术者（急诊的替代指标）")
w("  入院 >24 小时后手术：", fmt_n(sum(a$gap_h > 24, na.rm = TRUE)), "；入院时间缺失：", fmt_n(sum(is.na(a$gap_h))))
fit("排除入院 >24 小时后手术", a[!(gap_h > 24) %in% TRUE])
fwrite(rbindlist(EST), file.path(OUT_DIR, "tables", "R7b_estimates.csv"))
rep_$close()
