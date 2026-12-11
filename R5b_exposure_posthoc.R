# ============================================================
# 投稿前审查 阶段 5，第二部分：暴露构建敏感性分析
# 【post hoc，投稿前审查时新增，结果已知后制定；定义已于运行前写入 deviations.md（2026-10-10）】
# 变体：混合时间点规则；覆盖率 ≥95%；延续 10 / 5 分钟；不填补（每读数 1 分钟）；麻醉起止窗口
# 每种变体：主模型协变量；线性每 10 分钟 OR；样条 rcs(暴露, 3) 整体检验 P
# 只输出汇总：output_safe/R5b_exposure_posthoc.txt、tables/R5b_estimates.csv
# ============================================================
source("config.R")
need_pkgs(c("arrow", "rms"))
suppressPackageStartupMessages({ library(arrow); library(rms) })
source("R_exposure_engine.R")
rep_ <- open_report(file.path(OUT_DIR, "R5b_exposure_posthoc.txt"))
w <- rep_$w
w("暴露构建敏感性分析【post hoc，投稿前审查时新增，结果已知后制定】    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, log_dur := log(case_min)]
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")

cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM), an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
info[, win_end   := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
win    <- info[, .(LOG_ID, win_start, win_end)]
win_an <- info[, .(LOG_ID, win_start = an_s, win_end = an_e)][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE),
                        function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% a$LOG_ID]
bp <- prep_bp_rows(raw); rm(raw)

fit_one <- function(d, x) {
  d <- copy(d); d[, xx := get(x)]; d <- droplevels(d[!is.na(xx)])
  g <- glm(as.formula(paste("primary ~ I(xx / 10) +", paste(COVS, collapse = " + "))), data = d, family = binomial)
  b <- unname(coef(g)[2]); se <- sqrt(vcov(g)[2, 2])
  p_spl <- tryCatch({ assign("dd", datadist(d), envir = .GlobalEnv); options(datadist = "dd")
    f <- lrm(as.formula(paste("primary ~ rcs(xx, 3) +", paste(COVS, collapse = " + "))), data = d)
    an <- anova(f); an[grep("^xx", rownames(an))[1], "P"] }, error = function(e) NA_real_)
  c(n = nrow(d), events = sum(d$primary), or = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se),
    p = 2 * pnorm(-abs(b / se)), p_spline = p_spl, median_x = median(d$xx))
}
VAR <- list(
  list("原规则（复算核对）", 15, "case", NULL, win),
  list("混合时间点规则", 15, "hybrid", NULL, win),
  list("读数延续上限 10 分钟", 10, "case", NULL, win),
  list("读数延续上限 5 分钟", 5, "case", NULL, win),
  list("不填补（每读数最多 1 分钟）", 15, "case", 1, win),
  list("麻醉开始至结束窗口", 15, "case", NULL, win_an))
R <- list()
for (v in VAR) {
  e <- bp_metrics(bp, v[[5]], carry = v[[2]], mode = v[[3]], cap_fixed = v[[4]])[, .(LOG_ID, x_var = min_below)]
  d <- merge(a, e, by = "LOG_ID", all.x = TRUE)
  R[[v[[1]]]] <- fit_one(d, "x_var")
}
R[["覆盖率 ≥95%（原暴露）"]] <- fit_one(a[coverage >= 0.95], "min_below65")
res <- rbindlist(lapply(names(R), function(k) as.data.table(as.list(R[[k]]))[, analysis := k]))
setcolorder(res, "analysis")
w("\n每 10 分钟 OR（线性项，主模型协变量）；样条整体 P（rcs 3 节点）")
w(table_text(res[, .(分析 = analysis, n = fmt_n(n), 事件 = fmt_n(events), 暴露中位分钟 = sprintf("%.0f", median_x),
                     OR每10分钟 = sprintf("%.2f (%.2f-%.2f)", or, lo, hi), P = sprintf("%.3f", p),
                     样条整体P = ifelse(is.na(p_spline), "NA", sprintf("%.3f", p_spline)))]))
w("\n说明：「原规则（复算核对）」应与主分析一致（OR 1.10）。「不填补」只给每个读数 1 分钟，是暴露量的下限，",
  "袖带手术（读数间隔中位 3 分钟）的暴露被系统性低估，因此每 10 分钟 OR 的尺度与其他行不可直接比较。")
fwrite(res[, .(section = "R5b_posthoc", label = analysis, unit = "per 10 min", or, lo, hi, p, n, events, p_spline,
               note = "post hoc (pre-submission review)")], file.path(OUT_DIR, "tables", "R5b_estimates.csv"))
rep_$close()
