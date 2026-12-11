# ============================================================
# 模块 C：探索性分析（补充方案 §5；只放补充材料）——默认试跑：结局整体随机打乱、数值遮蔽（U_outcome_guard.R）
# C1 第 14 天结局（方案 v1.1 §5）：术后第 14 天前未存活出院，即住院 >14 天或任何时间院内死亡（两个数据库都没有死亡时间）
#    MOVER：R0 主模型（rcs(暴露, 3) + R0 协变量）；VitalDB：模块 B 主模型（rcs，MOVER 节点 + 协调协变量）；按术式组报告事件数
# C2 最长连续 MAP<65：模块 A 人群、参照版本（MOVER R1、VitalDB R-hi），只纳入有暴露且最长段未被截断者；
#    logistic：累计分钟（每 10 分钟）+ 最长段（每 5 分钟）+ 简化协变量；报告最长段的 OR
# ============================================================
source("config.R")
need_pkgs("rms")
suppressPackageStartupMessages(library(rms))
source("U_vitaldb_prep.R")
source("U_outcome_guard.R")
options(width = 200)
source("U_retry.R")
# 原有的 retry()（3 次后停止）改用共用的 retry_or_stop()：同样最多 3 次、3 次失败停止，另恢复 .Random.seed 并累计重试统计
retry <- function(f) retry_or_stop(f)
or_ci <- function(b) fci(exp(b[1]), exp(b[1] - 1.96 * b[2]), exp(b[1] + 1.96 * b[2]))
mdt <- function(d) { cols <- names(d); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                          apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }

# ---------- 数据 ----------
am <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"),
            select = c("LOG_ID", "min_below65", "age", "female", "asa", "proc_group", "mis", "case_min", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia",
                       "primary", "death", "post_los"))
am[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")),
          proc = factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆")), log_dur = log(case_min),
          day14 = as.integer(death == 1 | post_los > 14))]      # 方案 v1.1 §5：住院 >14 天或院内死亡
am <- guard_outcome(am, c("primary", "death", "post_los", "day14"))
KNOTS <- Hmisc::rcspline.eval(am$min_below65, nk = 3, knots.only = TRUE)
COV_M <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")

ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
vv <- vitaldb_outcome(merge(vitaldb_covariates(cs), ids[, .(caseid, grp)], by = "caseid"), "grp")
eV <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))   # 只用于 C2
# 模块 B 主模型的暴露（每分钟版本、麻醉窗、延续 15 分钟）：沿用 U3c 的计算
need_pkgs("arrow"); suppressPackageStartupMessages(library(arrow)); source("R_exposure_engine.R")
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
rd <- as.data.table(read_parquet(file.path("vitaldb_local", "bp_readings_r2.parquet")))[caseid %in% ids$caseid]
rdm <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
ex <- bp_metrics(rdm[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))],
                 cs[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))], carry = 15)
vv <- merge(vv, ex[, .(caseid = as.integer(LOG_ID), x = min_below)], by = "caseid")
vv[, proc := factor(grp, levels = c("结直肠", "胃", "胰腺"))]
vv <- guard_outcome(vv, c("primary", "death", "post_los", "los_prolonged", "day14"))
COV_V <- c("age_num", "female", "asa3", "proc", "mis", "log_dur", "htn", "dm", "ckd", "anemia")

# ---------- C1 第 14 天 ----------
fit_c1 <- function(d, xvar, covs) {
  d <- d[complete.cases(d[, c("day14", xvar, covs), with = FALSE])]
  d[, xx := get(xvar)]
  dd <<- datadist(as.data.frame(d[, c("xx", covs), with = FALSE])); options(datadist = "dd")
  f <- retry(function() lrm(as.formula(paste("day14 ~ rcs(xx, KNOTS) +", paste(covs, collapse = " + "))), data = d))
  an <- retry(function() anova(f)); g <- retry(function() glm(as.formula(paste("day14 ~ I(xx / 10) +", paste(covs, collapse = " + "))), data = d, family = binomial))
  list(n = nrow(d), events = sum(d$day14), p = an[grep("^xx", rownames(an))[1], "P"], b = coef(summary(g))[2, 1:2],
       ev_num = d[, .(events = sum(day14), n = .N), by = .(proc = as.character(proc))],
       ev = d[, .(事件 = if (U_REAL) fmt_n(sum(day14)) else "▪", 例数 = fmt_n(.N)), by = .(术式组 = as.character(proc))])
}
C1 <- list(MOVER = fit_c1(am, "min_below65", COV_M), VitalDB = fit_c1(vv, "x", COV_V))

# ---------- C2 最长连续段 ----------
fit_c2 <- function(met, base, ref) {
  m <- met$metrics[version == ref & phase == 0 & min_below > 0 & longest_censored == FALSE]
  d <- merge(base, m[, .(LOG_ID, cum = min_below, longest)], by = "LOG_ID")
  d <- d[complete.cases(d[, .(primary, cum, longest, age, asa3, proc, mis, log_dur)])]
  g <- retry(function() glm(primary ~ I(cum / 10) + I(longest / 5) + age + asa3 + proc + mis + log_dur, data = d, family = binomial))
  list(n = nrow(d), events = sum(d$primary), b = coef(summary(g))[3, 1:2], excl = nrow(met$metrics[version == ref & phase == 0 & min_below > 0 & longest_censored == TRUE]))
}
baseM <- am[, .(LOG_ID, primary, age, asa3, proc = droplevels(proc), mis, log_dur)]
baseV <- vv[, .(LOG_ID = as.character(caseid), primary, age = age_num, asa3, proc, mis, log_dur)]
C2 <- list(MOVER = fit_c2(readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds")), baseM, "R1"), VitalDB = fit_c2(eV, baseV, "Rhi"))

md <- c(u_header("U6 模块 C：探索性分析（方案 §5，仅补充材料）"),
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U6_moduleC.R`"), "",
  "## C1. 第 14 天结局：住院 >14 天或院内死亡（方案 v1.1 §5；只反映本次住院，无出院后事件）", "",
  mdt(rbindlist(lapply(names(C1), function(k) data.table(队列 = k, 例数 = fmt_n(C1[[k]]$n), 事件数 = if (U_REAL) fmt_n(C1[[k]]$events) else "▪", 样条整体P = fp(C1[[k]]$p), 每10分钟OR = or_ci(C1[[k]]$b))))), "",
  "按术式组的事件数：", "", mdt(rbindlist(lapply(names(C1), function(k) C1[[k]]$ev[, 队列 := k]))), "",
  "## C2. 最长连续 MAP<65（每 5 分钟；同时校正累计分钟）", "",
  mdt(rbindlist(lapply(names(C2), function(k) data.table(队列 = k, 参照版本 = if (k == "MOVER") "R1" else "R-hi", 纳入例数 = fmt_n(C2[[k]]$n),
                                                          因最长段被截断而排除 = fmt_n(C2[[k]]$excl), 事件数 = if (U_REAL) fmt_n(C2[[k]]$events) else "▪", 最长段每5分钟OR = or_ci(C2[[k]]$b))))), "",
  "说明：最长段在各降级版本下的误差见 U5_moduleA_measurement.md 第 4 节。本分析不作为本研究的新贡献。")
md <- c(md, "", with(retry_summary(), sprintf("运行时错误重试（U_retry.R，同一输入最多 3 次）：调用 %d 次，重试总次数 %d，单次最多 %d，3 次都失败 %d 次（3 次失败即停止运行）。", 调用次数, 重试总次数, 单次调用最多重试, 三次都失败的调用)))
u_save_internal("moduleC", list(C1 = lapply(C1, function(x) x[c("n", "events", "p", "b", "ev_num")]), C2 = C2))
writeLines(md, u_report_path("U6_moduleC.md"))
message("完成：", u_report_path("U6_moduleC.md"))
