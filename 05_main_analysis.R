# ============================================================
# 第 5 步：主分析、稳健性检验、次要/探索性结局、规格曲线
#
# 运行方式（默认是「调试模式」，不会碰真实的暴露-结局关联）：
#   Rscript 05_main_analysis.R                 调试：全部结局在患者间联合随机打乱后跑主分析
#   Rscript 05_main_analysis.R spec nnull=3    调试：打乱数据上的规格曲线（少量零分布模拟）
#   Rscript 05_main_analysis.R real            真实数据：主分析 + 稳健性 + 次要 + AKI
#   Rscript 05_main_analysis.R real spec       真实数据：规格曲线（576 规格 × 500 次模拟，耗时长）
# 真实数据模式要求项目里已有 protocol_frozen_v1.md（方案冻结后才允许运行）。
#
# 定义全部以方案文档和 deviations.md 为准。
# 输出：output_safe/05_results.txt、05_speccurve.txt（调试模式加 DEBUG 前缀）
#       output_safe/figures/（只含汇总图）
# ============================================================
source("config.R")
need_pkgs(c("rms", "WeightIt", "cobalt", "gbm", "mice", "EValue", "arrow", "dplyr"))   # 2026-10-10：不再自动安装（见 config.R）
suppressPackageStartupMessages({ library(rms); library(arrow); library(dplyr) })
options(arrow.use_threads = FALSE)
arrow::set_cpu_count(2)
arrow::set_io_thread_count(2)

args   <- commandArgs(trailingOnly = TRUE)
REAL   <- "real" %in% args
SPEC   <- "spec" %in% args
N_NULL <- if (any(grepl("^nnull=", args))) as.integer(sub("^nnull=", "", grep("^nnull=", args, value = TRUE)[1])) else 500
SEED   <- 20261009
if (REAL && !file.exists("protocol_frozen_v1.md"))
  stop("真实数据运行前必须先冻结方案（项目里应有 protocol_frozen_v1.md）")

pre <- if (REAL) "05_" else "05_DEBUG_"
fig_dir <- file.path(OUT_DIR, "figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
fig_pre <- if (REAL) "" else "DEBUG_"
rep_ <- open_report(file.path(OUT_DIR, paste0(pre, if (SPEC) "speccurve.txt" else "results.txt")))
w <- rep_$w
w(if (SPEC) "规格曲线分析" else "主分析与稳健性检验", "    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
if (!REAL) {
  w(strrep("!", 70))
  w("调试模式：全部结局变量已在患者间联合随机打乱（seed = ", SEED, "）。")
  w("本文件中所有 OR、P 值、曲线都没有任何实际意义，只用于检查代码能否跑通。")
  w(strrep("!", 70))
}

# ---------- 1. 数据 ----------
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
a <- merge(a, cand, by = "LOG_ID")
info <- fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM"),
              colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
a <- merge(a, info[, .(LOG_ID, in_or, out_or)], by = "LOG_ID")
setorder(a, LOG_ID)

# 调试：所有结局变量用同一个随机排列联合打乱（保持结局之间的内部一致，切断与暴露、协变量的联系）
OUT_COLS <- c("primary", "death", "post_los", "los_grp", "los_p75", "los_prolonged", "nonhome",
              "aki_eval", "aki", "aki_stage", "aki23", "base_cr", "max_cr48", "max_cr7", "n_post_cr")
if (!REAL) {
  set.seed(SEED)
  perm <- sample(nrow(a))
  a[, (OUT_COLS) := lapply(.SD, function(x) x[perm]), .SDcols = OUT_COLS]
}

# 协变量编码（deviations.md：年份连续、ASA 三类、手术时长取对数、心衰不进模型）
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, colorectal := as.integer(proc_group == "结直肠")]
a[, log_dur := log(case_min)]
a[, n_comorb4 := dx_htn + dx_dm + dx_ckd + dx_anemia]
a[, x10 := min_below65 / 10]
a[, expo_grp := cut(min_below65, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0", "0-5", "5-15", "15-30", ">30"))]

n_ev_all <- sum(a$primary == 1, na.rm = TRUE)
SIMPLIFY <- n_ev_all < 100     # 方案第 8 节预设规则
# 2026-10-10 投稿前审查：删除手术年份（日期按患者随机平移，年份无日历含义；见 deviations.md）
COVS <- if (!SIMPLIFY) c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia") else
                       c("age", "female", "asa3", "colorectal", "mis", "log_dur", "n_comorb4")
fml <- function(lhs, expo, covs = COVS) as.formula(paste(lhs, "~", paste(c(expo, covs), collapse = " + ")))

miss_rate <- sapply(COVS, function(v) mean(is.na(a[[v]])))
m <- a[complete.cases(a[, c("primary", "min_below65", COVS), with = FALSE])]
m <- droplevels(m)
dd <- datadist(m); options(datadist = "dd")

fmt_p <- function(p) ifelse(is.na(p), "NA", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
fmt_or <- function(or, lo, hi, p = NA) sprintf("%.2f（95%% CI %.2f–%.2f）%s", or, lo, hi,
                                               ifelse(is.na(p), "", paste0("，P = ", fmt_p(p))))
glm_or <- function(g, term) {
  b <- unname(coef(g)[term]); se <- unname(sqrt(diag(vcov(g)))[term])
  c(or = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se)))
}
ev <- function(d, y = "primary") sum(d[[y]] == 1, na.rm = TRUE)
# 结果导出（供 06 作图；只含汇总估计）
EST <- list()
add_est <- function(section, label, unit, r, n = NA, e = NA, note = "") {
  r <- setNames(as.numeric(r), c("or", "lo", "hi", "p"))   # 去掉系数自带的名字，避免取值为 NA
  EST[[length(EST) + 1]] <<- data.table(section = section, label = label, unit = unit, or = unname(r["or"]),
                                        lo = unname(r["lo"]), hi = unname(r["hi"]), p = unname(r["p"]),
                                        n = n, events = e, note = note)
}
dir.create(file.path(OUT_DIR, "tables"), showWarnings = FALSE)

# ---------- 暴露计算引擎（与 03 相同的规则，参数可变；规格曲线和相对阈值用） ----------
load_bp <- function() {
  bp <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), pattern = "\\.parquet$", full.names = TRUE),
                         function(p) as.data.table(read_parquet(p))), fill = TRUE)
  bp <- bp[LOG_ID %in% a$LOG_ID]
  nm <- bp$FLO_DISPLAY_NAME
  bp[, is_map  := grepl("MAP", nm)]
  bp[, is_pair := !is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)]
  bp[, source  := fifelse(grepl("ART|A-line", nm, ignore.case = TRUE), "有创动脉", "无创袖带")]
  bp <- bp[is_map | is_pair]
  v <- bp$MEAS_VALUE
  sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v)))
  dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
  bp[, map := fifelse(is_map, suppressWarnings(as.numeric(v)),
                      fifelse(grepl("/", v) & sys > dia, (sys + 2 * dia) / 3, NA_real_))]
  bp[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
  bp[!is.na(map) & !is.na(t), .(LOG_ID, RECORD_TYPE, t, map, is_map, source)]
}
win <- a[, .(LOG_ID, in_or, out_or)]
engine <- function(bp, rng, carry) {
  b <- merge(bp[map >= rng[1] & map <= rng[2]], win, by = "LOG_ID")
  b <- b[t >= in_or & t <= out_or]
  b[, n_art := sum(source == "有创动脉"), by = LOG_ID]
  b <- b[(n_art >= 10 & source == "有创动脉") | (n_art < 10 & source == "无创袖带")]
  b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
  b <- b[keep == TRUE, .(map = median(map)), by = .(LOG_ID, t, out_or)]
  setorder(b, LOG_ID, t)
  b[, t_next := shift(t, type = "lead"), by = LOG_ID]
  b[, t_stop := pmin(fifelse(is.na(t_next), out_or, t_next), t + carry * 60, out_or)]
  b[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]
  b[, .(LOG_ID, map, dur)]
}
baseline_map <- function(bp, rng) {
  b <- merge(bp[RECORD_TYPE == "PRE-OP" & map >= rng[1] & map <= rng[2]], win, by = "LOG_ID")
  b[t <= in_or & t >= in_or - 24 * 3600, .(base_map = median(map)), by = LOG_ID]
}
metrics <- function(rd, thr_dt) {
  x <- merge(rd, thr_dt, by = "LOG_ID")
  x <- x[, .(minutes = sum(dur[map < thr]), auc = sum(pmax(thr - map, 0) * dur), tot = sum(dur)), by = LOG_ID]
  x[, `:=`(twa = auc / tot, any5 = as.integer(minutes >= 5))]
  x[, tot := NULL]
  x
}

if (!SPEC) {
# ============================================================
# A. 主分析部分
# ============================================================
w("\n## 1. 分析样本")
w("主分析队列：", fmt_n(nrow(a)), " 台；协变量完整、进入模型：", fmt_n(nrow(m)), " 台")
w("主要结局事件：", fmt_n(ev(m)), if (SIMPLIFY) "（<100，按预设规则使用简化协变量）" else "（≥100，使用完整协变量）")
w("协变量缺失率最大值：", sprintf("%.1f%%", 100 * max(miss_rate)),
  if (max(miss_rate) >= 0.05) "（≥5%：主模型另做多重插补，见第 6 节）" else "（<5%：完整病例分析）")
w("模型协变量：", paste(COVS, collapse = ", "))

# ---------- Table 1 ----------
smd_cont <- function(x1, x2) (mean(x1, na.rm = TRUE) - mean(x2, na.rm = TRUE)) /
  sqrt((var(x1, na.rm = TRUE) + var(x2, na.rm = TRUE)) / 2)
smd_bin <- function(x1, x2) { p1 <- mean(x1, na.rm = TRUE); p2 <- mean(x2, na.rm = TRUE)
  s <- sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / 2); if (s == 0) 0 else (p1 - p2) / s }
max_smd <- function(x, g, f) {
  lv <- levels(g); out <- 0
  for (i in seq_along(lv)) for (j in seq_along(lv)) if (i < j) {
    s <- f(x[g == lv[i]], x[g == lv[j]]); if (!is.na(s)) out <- max(out, abs(s)) }
  sprintf("%.2f", out)
}
g <- m$expo_grp; lv <- levels(g); ng <- as.integer(table(g))
cnt_cell <- function(n1, n, show = n1 >= MIN_CELL) {
  if (!show) return("<11")
  if (n - n1 < MIN_CELL) return(paste0("≥", n - (MIN_CELL - 1)))
  sprintf("%s (%.1f%%)", fmt_n(n1), 100 * n1 / n)
}
# 二次隐藏（行、列两个方向）：某行或某列只有一个格子被隐藏时，可由已知的合计数减出，
# 因此再隐藏同一行/列中最小的格子，反复直到没有「单独一个隐藏格」
suppress2d <- function(cnt) {
  show <- cnt >= MIN_CELL
  repeat {
    changed <- FALSE
    if (ncol(cnt) > 1) for (i in seq_len(nrow(cnt))) if (sum(!show[i, ]) == 1) {
      j <- which(show[i, ]); if (length(j)) { show[i, j[which.min(cnt[i, j])]] <- FALSE; changed <- TRUE } }
    if (nrow(cnt) > 1) for (j in seq_len(ncol(cnt))) if (sum(!show[, j]) == 1) {
      i <- which(show[, j]); if (length(i)) { show[i[which.min(cnt[i, j])], j] <- FALSE; changed <- TRUE } }
    if (!changed) break
  }
  show
}
t1 <- list(c("变量", lv, "最大 SMD"), c("手术数", fmt_n(ng), ""))
row_cont <- function(v, lab) {
  x <- m[[v]]
  cells <- sapply(lv, function(l) { q <- quantile(x[g == l], c(.25, .5, .75), na.rm = TRUE)
    sprintf("%.1f (%.1f–%.1f)", q[2], q[1], q[3]) })
  t1[[length(t1) + 1]] <<- c(paste0(lab, "，中位数 (IQR)"), cells, max_smd(x, g, smd_cont))
}
row_bin <- function(v, lab) {
  x <- m[[v]]
  cn <- sapply(seq_along(lv), function(i) sum(x[g == lv[i]] == 1, na.rm = TRUE))
  sh <- suppress2d(matrix(cn, 1))
  cells <- sapply(seq_along(lv), function(i) cnt_cell(cn[i], ng[i], sh[1, i]))
  t1[[length(t1) + 1]] <<- c(paste0(lab, "，n (%)"), cells, max_smd(x, g, smd_bin))
}
row_cat <- function(v, lab) {
  x <- m[[v]]; levs <- levels(factor(x))
  tab <- sapply(seq_along(lv), function(i) sapply(levs, function(k) sum(x[g == lv[i]] == k, na.rm = TRUE)))
  tab <- matrix(tab, nrow = length(levs))
  show <- suppress2d(tab)
  smd <- max(sapply(levs, function(k) as.numeric(max_smd(as.integer(x == k), g, smd_bin))))
  t1[[length(t1) + 1]] <<- c(paste0(lab, "，n (%)"), rep("", length(lv)), sprintf("%.2f", smd))
  for (r in seq_along(levs))
    t1[[length(t1) + 1]] <<- c(paste0("  ", levs[r]),
      sapply(seq_along(lv), function(i) if (show[r, i]) sprintf("%s (%.1f%%)", fmt_n(tab[r, i]), 100 * tab[r, i] / ng[i]) else "<11"), "")
}
row_cont("age", "年龄（岁）"); row_bin("female", "女性"); row_cont("bmi", "BMI（kg/m²，不进模型）")
row_cat("asa3", "ASA 分级"); row_cat("proc", "手术类型"); row_bin("mis", "腔镜/机器人")
row_cont("case_min", "手术时长（分钟）")   # 手术年份行已删除（日期平移，见 deviations.md 2026-10-10）
row_bin("dx_htn", "高血压"); row_bin("dx_dm", "糖尿病"); row_bin("dx_ckd", "慢性肾病")
row_bin("dx_anemia", "贫血"); row_bin("dx_hf", "心衰（不进模型）")   # 急诊行已删除（无法识别；见 deviations.md 2026-10-10）
m[, invasive := as.integer(bp_source == "有创动脉")]; row_bin("invasive", "有创动脉血压")
t1 <- as.data.table(do.call(rbind, t1))
w("\n## 2. Table 1：按 MAP<65 累计分钟分组的基线特征（SMD = 各组两两比较中最大的标准化均数差）")
w(table_text(setnames(t1[-1], unlist(t1[1]))))
fwrite(t1, file.path(OUT_DIR, "tables", paste0(pre, "table1.csv")), col.names = FALSE)

w("\n  -- 结局粗发生率（按暴露分组，未校正）")
crude <- function(y) {
  cn <- sapply(lv, function(l) sum(m[[y]][g == l] == 1, na.rm = TRUE))
  dn <- sapply(lv, function(l) sum(!is.na(m[[y]][g == l])))
  sh <- suppress2d(matrix(cn, 1))
  sapply(seq_along(lv), function(i) cnt_cell(cn[i], dn[i], sh[1, i]))
}
w(table_text(data.table(结局 = c("主要结局", "非回家出院"), rbind(crude("primary"), crude("nonhome"))) |>
  setnames(c("结局", lv))))

# ---------- 主模型 ----------
f_main <- lrm(fml("primary", "rcs(min_below65, 3)"), data = m, x = TRUE, y = TRUE)
an <- anova(f_main)
rn <- rownames(an)
p_overall <- an[grep("^min_below65", rn)[1], "P"]
p_nonlin  <- an[grep("Nonlinear", rn)[1], "P"]
knots <- f_main$Design$parms$min_below65
df_model <- f_main$stats["d.f."]
w("\n## 3. 主模型：logistic 回归，MAP<65 累计分钟以限制性立方样条（3 节点）进入")
w("样本 ", fmt_n(nrow(m)), "，事件 ", fmt_n(ev(m)), "，模型自由度 ", df_model,
  sprintf("，每自由度事件数 %.1f", ev(m) / df_model))
w("样条节点（分钟）：", paste(round(knots, 1), collapse = " / "))
w("暴露整体关联（Wald 检验，2 自由度）：P = ", fmt_p(p_overall), "；非线性检验：P = ", fmt_p(p_nonlin))
w(sprintf("模型 C 统计量 %.3f（仅描述模型拟合，本研究不做预测）", f_main$stats["C"]))

grid <- 0:ceiling(quantile(m$min_below65, 0.95))
ct <- contrast(f_main, list(min_below65 = grid), list(min_below65 = rep(0, length(grid))))
dr <- data.table(x = grid, or = exp(ct$Contrast), lo = exp(ct$Lower), hi = exp(ct$Upper))
w("\n  -- 剂量反应：与 0 分钟相比的校正 OR（样条模型）")
for (xx in c(5, 10, 15, 30, 60)) if (xx %in% dr$x) w(sprintf("  %3d 分钟 vs 0：%s", xx, fmt_or(dr[x == xx]$or, dr[x == xx]$lo, dr[x == xx]$hi)))
w("  （曲线范围 0 至 P95 = ", max(grid), " 分钟）")

g_lin <- glm(fml("primary", "x10"), data = m, family = binomial)
r_lin <- glm_or(g_lin, "x10")
w("\n  -- 每增加 10 分钟的校正 OR（暴露线性项模型）：", fmt_or(r_lin["or"], r_lin["lo"], r_lin["hi"], r_lin["p"]))
# 2026-10-10 投稿前审查（阶段 3）：预设主分析 = 样条模型；线性每 10 分钟 OR 为次要估计（方案文字未指定模型）
add_est("primary_spline", "Spline model: overall Wald test (pre-specified primary)", "2 df", c(NA, NA, NA, p_overall), nrow(m), ev(m))
add_est("primary_spline", "Spline model: test of non-linearity", "1 df", c(NA, NA, NA, p_nonlin), nrow(m), ev(m))
add_est("main", "Linear model, per 10 min (secondary; model not specified in protocol text)", "per 10 min", r_lin, nrow(m), ev(m))
fwrite(dr, file.path(OUT_DIR, "tables", paste0(pre, "dose_response.csv")))

# 剂量反应图（英文标签，论文用）
plot_dr <- function(file, dev) {
  if (dev == "png") png(file, width = 1800, height = 1300, res = 300) else pdf(file, width = 6, height = 4.3)
  par(mar = c(4.2, 4.5, 1, 1), family = "sans", col.axis = "#52514e", col.lab = "#0b0b0b", fg = "#898781")
  yl <- range(c(dr$lo, dr$hi, 1)); yl <- c(max(yl[1], 0.1), min(yl[2], 20))
  plot(NA, xlim = range(dr$x), ylim = yl, log = "y", xlab = "Cumulative minutes with MAP < 65 mmHg",
       ylab = "Adjusted odds ratio (vs 0 min)", bty = "l", las = 1)
  abline(h = 1, lty = 2, col = "#898781", lwd = 1)
  polygon(c(dr$x, rev(dr$x)), c(pmax(dr$lo, yl[1]), rev(pmin(dr$hi, yl[2]))), col = "#cde2fb", border = NA)
  lines(dr$x, dr$or, col = "#2a78d6", lwd = 2)
  dev.off()
}
if (MAKE_FIGURES) {
  plot_dr(file.path(fig_dir, paste0(fig_pre, "fig_dose_response.png")), "png")
  plot_dr(file.path(fig_dir, paste0(fig_pre, "fig_dose_response.pdf")), "pdf")
  w("剂量反应图：figures/", fig_pre, "fig_dose_response.png / .pdf")
}

# ---------- 稳健性检验 ----------
w("\n## 4. 稳健性检验（方案第 7 节）")
fit_alt <- function(dat, xvar, unit = NULL, covs = COVS) {
  dat <- droplevels(dat[!is.na(get(xvar))])
  x <- dat[[xvar]]
  p_spline <- NA; note <- ""
  kn <- quantile(x, c(.1, .5, .9))
  if (length(unique(kn)) == 3) {
    f <- tryCatch(suppressWarnings(lrm(fml("primary", sprintf("rcs(%s, 3)", xvar), covs), data = dat)),
                  error = function(e) NULL)
    if (inherits(f, "rms") && !isTRUE(f$fail)) {
      p_spline <- anova(f)[grep(paste0("^", xvar), rownames(anova(f)))[1], "P"]
    } else note <- "（样条模型不收敛）"
  } else note <- "（样条节点不唯一，只做线性）"
  if (is.null(unit)) { unit <- IQR(x); if (unit == 0) unit <- sd(x) }
  dat[, xs := x / unit]
  r <- glm_or(glm(fml("primary", "xs", covs), data = dat, family = binomial), "xs")
  list(n = nrow(dat), e = ev(dat), unit = unit, r = r, p_spline = p_spline, note = note)
}
rob_line <- function(lab, res, unit_lab, key = lab, unit_en = unit_lab) {
  add_est("robust", key, unit_en, res$r, res$n, res$e, res$note)
  w(sprintf("%s：n = %s，事件 %s；每 %s %s；样条整体 P = %s%s", lab, fmt_n(res$n), fmt_n(res$e), unit_lab,
            fmt_or(res$r["or"], res$r["lo"], res$r["hi"], res$r["p"]), fmt_p(res$p_spline), res$note))
}

# 1 IPW（gbm）
suppressPackageStartupMessages({ library(WeightIt); library(cobalt) })
m[, expo15 := as.integer(min_below65 >= 15)]
set.seed(SEED)
W <- weightit(as.formula(paste("expo15 ~", paste(COVS, collapse = " + "))), data = m,
              method = "gbm", estimand = "ATE", criterion = "smd.max")
bt <- bal.tab(W, un = TRUE, stats = "m", binary = "std", continuous = "std")
bt$Balance <- bt$Balance[rownames(bt$Balance) != "prop.score", ]   # 倾向评分本身不是协变量，不参与平衡判断
smd_adj <- abs(bt$Balance$Diff.Adj); smd_un <- abs(bt$Balance$Diff.Un)
ess <- summary(W)$effective.sample.size
fw <- glm_weightit(primary ~ expo15, data = m, weightit = W, family = binomial)
bw <- coef(fw)["expo15"]; sew <- sqrt(diag(vcov(fw)))["expo15"]
w(sprintf("1. IPW（gbm 倾向评分，ATE）：暴露 = MAP<65 ≥15 分钟（%s 台）vs <15 分钟（%s 台）",
          fmt_n(sum(m$expo15)), fmt_n(sum(1 - m$expo15))))
w(sprintf("   加权前最大 |SMD| = %.3f，加权后最大 |SMD| = %.3f（%s）", max(smd_un, na.rm = TRUE), max(smd_adj, na.rm = TRUE),
          ifelse(max(smd_adj, na.rm = TRUE) < 0.1, "全部 <0.1，平衡达标",
                 paste0("未全部 <0.1；最差的协变量：", rownames(bt$Balance)[which.max(smd_adj)]))))
w("   有效样本量（加权后）：", paste(sprintf("%s %.0f", colnames(ess), ess["Weighted", ]), collapse = "；"))
w("   加权 OR：", fmt_or(exp(bw), exp(bw - 1.96 * sew), exp(bw + 1.96 * sew), 2 * pnorm(-abs(bw / sew))))
add_est("robust", "IPW (gbm), >=15 vs <15 min", ">=15 vs <15 min",
        c(or = exp(bw), lo = exp(bw - 1.96 * sew), hi = exp(bw + 1.96 * sew), p = 2 * pnorm(-abs(bw / sew))),
        nrow(m), ev(m), ifelse(max(smd_adj, na.rm = TRUE) < 0.1, "", "balance not achieved"))

# 2 替代暴露定义
rob_line("2a. MAP<55 累计分钟", fit_alt(m, "min_below55"), sprintf("%.1f 分钟（IQR）", IQR(m$min_below55)), "MAP<55 minutes", sprintf("per %.1f min (IQR)", IQR(m$min_below55)))
rob_line("2b. AUC65", fit_alt(m, "auc65"), sprintf("%.0f mmHg·min（IQR）", IQR(m$auc65)), "AUC65", sprintf("per %.0f mmHg*min (IQR)", IQR(m$auc65)))
rob_line("2c. TWA65", fit_alt(m, "twa65"), sprintf("%.2f mmHg（IQR）", IQR(m$twa65)), "TWA65", sprintf("per %.2f mmHg (IQR)", IQR(m$twa65)))

# 3 相对阈值（较术前基线下降 ≥20%）
bp_all <- load_bp()
rd_main <- engine(bp_all, c(20, 200), 15)
chk <- metrics(rd_main, data.table(LOG_ID = unique(rd_main$LOG_ID), thr = 65))
chk <- merge(chk, m[, .(LOG_ID, min_below65)], by = "LOG_ID")
w(sprintf("   （核对：暴露引擎重算的 MAP<65 分钟数与 03 结果的最大绝对差 = %.3f 分钟，%s 台）",
          max(abs(chk$minutes - chk$min_below65)), fmt_n(nrow(chk))))
bm <- baseline_map(bp_all, c(20, 200))
rel <- metrics(rd_main, bm[, .(LOG_ID, thr = 0.8 * base_map)])
m <- merge(m, rel[, .(LOG_ID, rel20_min = minutes)], by = "LOG_ID", all.x = TRUE)
rob_line("3. 较术前基线下降 ≥20% 的累计分钟（有术前基线者）", fit_alt(m, "rel20_min", 10), "10 分钟", "Relative: >=20% below baseline", "per 10 min")

# 4-6 子集
rob_line("4. 仅本次就诊有肿瘤诊断", fit_alt(m[dx_visit_cancer == 1], "min_below65", 10), "10 分钟", "Cancer diagnosis at index visit", "per 10 min")
rob_line("5. 排除急诊（名称含 EMERGENT）", fit_alt(m[emergent == 0], "min_below65", 10), "10 分钟", "Excluding emergent cases", "per 10 min")
rob_line("6. 仅有创动脉血压", fit_alt(m[bp_source == "有创动脉"], "min_below65", 10), "10 分钟", "Arterial line only", "per 10 min")

# 7 额外校正升压药与补液
meds_cache <- file.path(LOCAL_DIR, "meds_intraop_dose.parquet")
FLUID_RE <- "^(PLASMA-LYTE A IV|LACTATED RINGERS IV|SODIUM CHLORIDE 0\\.9 % IV (SOLN|BOLUS))"
VASO_RE  <- "PHENYLEPHRINE|NOREPINEPHRINE|EPHEDRINE|VASOPRESSIN|EPINEPHRINE"
if (!file.exists(meds_cache)) {
  f_med <- find_file("patient_medications")
  mrns <- unique(a$MRN)
  message("正在扫描用药表（7.4 GB）提取术中升压药与补液……")
  keep <- c("MRN", "MEDICATION_NM", "MAR_ACTION_NM", "MED_ACTION_TIME", "ADMIN_SIG", "DOSE_UNIT_NM")
  types <- do.call(arrow::schema, lapply(keep, function(n) arrow::field(n, utf8())))
  res <- tryCatch(
    open_dataset(f_med, format = "csv", read_options = csv_read_options(block_size = 4L * 1024L * 1024L),
                 convert_options = csv_convert_options(col_types = types)) |>
      filter(MRN %in% mrns) |> select(all_of(keep)) |> collect() |> as.data.table(),
    error = function(e) { message("    arrow 读取失败（", conditionMessage(e), "），改用 readr 分块读取……"); NULL })
  if (is.null(res)) {
    cb <- readr::DataFrameCallback$new(function(x, pos) x[x$MRN %in% mrns, keep])
    res <- as.data.table(readr::read_csv_chunked(f_med, cb, chunk_size = 500000, progress = FALSE,
                                                 col_types = readr::cols(.default = readr::col_character())))
  }
  res <- res[grepl(FLUID_RE, MEDICATION_NM) | grepl(VASO_RE, MEDICATION_NM)]
  tmp <- paste0(meds_cache, ".tmp"); write_parquet(as.data.frame(res), tmp); file.rename(tmp, meds_cache)
}
md <- as.data.table(read_parquet(meds_cache))
md[, t := parse_dt(MED_ACTION_TIME, "MED_ACTION_TIME")]
md <- merge(md, a[, .(MRN, LOG_ID, in_or, out_or)], by = "MRN")[t >= in_or & t <= out_or]
GIVEN <- c("Given", "New Bag", "Bolus", "Fluid - Given by Anesthesia", "Given by Other", "Rate Change", "Restarted", "Rate Verify")
vaso <- md[grepl(VASO_RE, MEDICATION_NM) & !grepl("LIDOCAINE|BUPIVACAINE|ROPIVACAINE", MEDICATION_NM) & MAR_ACTION_NM %in% GIVEN, unique(LOG_ID)]
m[, vaso := as.integer(LOG_ID %in% vaso)]
# 补液：用药表中术中晶体液记录约 98% 单位为 mL/hr 且无剂量值，无法计算总量 → 只校正升压药（见 deviations.md）
fl_any <- md[grepl(FLUID_RE, MEDICATION_NM), uniqueN(LOG_ID)]
w(sprintf("7. 额外校正术中升压药：使用升压药 %s。补液量无法计算（有术中补液记录的手术 %s，但记录为输注速率且无剂量），按 deviations.md 只校正升压药",
          cnt_cell(sum(m$vaso), nrow(m)), cnt_cell(fl_any, nrow(m))))
rob_line("   校正后", fit_alt(m, "min_below65", 10, c(COVS, "vaso")), "10 分钟", "Adjusted for vasopressors", "per 10 min")

# 8 E 值
ev_res <- EValue::evalues.OR(r_lin["or"], r_lin["lo"], r_lin["hi"], rare = FALSE)
w(sprintf("8. E 值（针对每 10 分钟 OR，结局不罕见按 rare = FALSE 换算）：点估计 %.2f；置信区间端点 %s",
          ev_res["E-values", "point"],
          ifelse(all(is.na(ev_res["E-values", c("lower", "upper")])), "1（区间已含 1）",
                 sprintf("%.2f", max(ev_res["E-values", c("lower", "upper")], na.rm = TRUE)))))

# 9 BMI 多重插补
suppressPackageStartupMessages(library(mice))
mi_vars <- c("primary", "x10", COVS, "bmi")
mi_dat <- as.data.frame(m[, ..mi_vars])
imp <- mice(mi_dat, m = 20, seed = SEED, printFlag = FALSE)
fit_mi <- with(imp, glm(as.formula(paste("primary ~", paste(c("x10", COVS, "bmi"), collapse = " + "))), family = binomial))
pl <- summary(pool(fit_mi), conf.int = TRUE, exponentiate = TRUE)
pr <- pl[pl$term == "x10", ]
cc_bmi <- glm_or(glm(fml("primary", c("x10", "bmi")), data = m, family = binomial), "x10")
add_est("robust", "BMI multiply imputed (m = 20)", "per 10 min",
        c(or = pr$estimate, lo = pr$`2.5 %`, hi = pr$`97.5 %`, p = pr$p.value), nrow(m), ev(m))
w(sprintf("9. BMI 插补（mice，m = 20，BMI 缺失 %s）：每 10 分钟 OR %s",
          cnt_cell(sum(is.na(m$bmi)), nrow(m)), fmt_or(pr$estimate, pr$`2.5 %`, pr$`97.5 %`, pr$p.value)))
w("   对照：BMI 完整病例（n = ", fmt_n(sum(!is.na(m$bmi))), "）每 10 分钟 OR ",
  fmt_or(cc_bmi["or"], cc_bmi["lo"], cc_bmi["hi"], cc_bmi["p"]))

# ---------- 亚组（探索性） ----------
w("\n## 5. 亚组分析（探索性；每 10 分钟 OR，交互作用 P 来自似然比检验）")
subgroup <- function(var, labs) {
  g0 <- glm(fml("primary", "x10"), data = m, family = binomial)
  g1 <- glm(fml("primary", c("x10", var, paste0("x10:", var))), data = m, family = binomial)
  p_int <- anova(g0, g1, test = "LRT")$`Pr(>Chi)`[2]
  b <- coef(g1); V <- vcov(g1); it <- paste0("x10:", var)
  for (k in 0:1) {
    est <- b["x10"] + k * b[it]; se <- sqrt(V["x10", "x10"] + k^2 * V[it, it] + 2 * k * V["x10", it])
    w(sprintf("  %s（n = %s）：%s", labs[k + 1], fmt_n(sum(m[[var]] == k)), fmt_or(exp(est), exp(est - 1.96 * se), exp(est + 1.96 * se))))
  }
  w("  交互作用 P = ", fmt_p(p_int))
}
w("手术类型：");     subgroup("colorectal", c("上消化道/胰腺/肝胆", "结直肠"))
w("慢性肾病诊断："); subgroup("dx_ckd", c("无", "有"))
w("手术入路：");     subgroup("mis", c("开腹", "腔镜/机器人"))

# ---------- 次要结局与 AKI ----------
w("\n## 6. 次要结局：非回家出院（预设精简模型：暴露线性项 + 年龄 + ASA 三类 + 结直肠 vs 其他 + 入路）")
ms <- m[!is.na(nonhome)]
g_nh <- glm(nonhome ~ x10 + age + asa3 + colorectal + mis, data = ms, family = binomial)
r_nh <- glm_or(g_nh, "x10")
w("n = ", fmt_n(nrow(ms)), "，事件 ", fmt_n(ev(ms, "nonhome")), "；每 10 分钟 OR ", fmt_or(r_nh["or"], r_nh["lo"], r_nh["hi"], r_nh["p"]))
add_est("secondary", "Non-home discharge (reduced model)", "per 10 min", r_nh, nrow(ms), ev(ms, "nonhome"))

w("\n## 7. 探索性：AKI 子集（只做描述和未校正 OR）")
ak <- m[aki_eval == 1]
w("可评估 AKI：", fmt_n(nrow(ak)), " 台；AKI ", cnt_cell(ev(ak, "aki"), nrow(ak)))
qa <- function(x) { q <- quantile(x, c(.25, .5, .75)); sprintf("%.1f（IQR %.1f–%.1f）", q[2], q[1], q[3]) }
w("MAP<65 累计分钟：AKI 组 ", if (ev(ak, "aki") >= MIN_CELL) qa(ak[aki == 1]$min_below65) else "--",
  "；非 AKI 组 ", qa(ak[aki == 0]$min_below65))
r_ak <- glm_or(glm(aki ~ x10, data = ak, family = binomial), "x10")
w("未校正 OR（每 10 分钟）：", fmt_or(r_ak["or"], r_ak["lo"], r_ak["hi"], r_ak["p"]))
w("提示：有术前住院化验的患者是特殊人群，存在选择偏倚，结果只用于生成假设。")
add_est("exploratory", "AKI subset (unadjusted)", "per 10 min", r_ak, nrow(ak), ev(ak, "aki"))
fwrite(rbindlist(EST), file.path(OUT_DIR, "tables", paste0(pre, "estimates.csv")))

} else {
# ============================================================
# B. 规格曲线（576 个规格；零分布：参数化自助法）
# ============================================================
t0 <- Sys.time()
X <- model.matrix(as.formula(paste("~", paste(COVS, collapse = " + "))), data = m)
y_obs <- m$primary
ids <- m$LOG_ID
bp_all <- load_bp()

THR <- list(abs55 = 55, abs60 = 60, abs65 = 65, abs70 = 70, rel20 = 0.8, rel30 = 0.7)
RNG <- list(loose = c(20, 200), strict = c(40, 160))
CARRY <- c(c5 = 5, c15 = 15)
SRC <- c("all", "invasive", "noninvasive")
METRIC <- c("minutes", "auc", "twa", "any5")

expo <- list()   # 每个暴露变体：与 m 行对齐的向量
for (rn in names(RNG)) for (cn in names(CARRY)) {
  rd <- engine(bp_all, RNG[[rn]], CARRY[[cn]])
  bm <- baseline_map(bp_all, RNG[[rn]])
  for (tn in names(THR)) {
    thr_dt <- if (startsWith(tn, "abs")) data.table(LOG_ID = unique(rd$LOG_ID), thr = THR[[tn]]) else
              bm[, .(LOG_ID, thr = THR[[tn]] * base_map)]
    mt <- metrics(rd, thr_dt)
    for (me in METRIC) expo[[paste(tn, me, rn, cn, sep = "|")]] <- mt[[me]][match(ids, mt$LOG_ID)]
  }
}

# 规格定义
specs <- CJ(thr = names(THR), metric = METRIC, src = SRC, rng = names(RNG), carry = names(CARRY), model = c("logit", "ipw"), sorted = FALSE)
src_rows <- list(all = rep(TRUE, nrow(m)), invasive = m$bp_source == "有创动脉", noninvasive = m$bp_source == "无创袖带")
prep <- vector("list", nrow(specs))
for (i in seq_len(nrow(specs))) {
  s <- specs[i]
  x <- expo[[paste(s$thr, s$metric, s$rng, s$carry, sep = "|")]]
  rows <- which(src_rows[[s$src]] & !is.na(x))
  Xs <- X[rows, , drop = FALSE]
  Xs <- Xs[, c(TRUE, apply(Xs[, -1, drop = FALSE], 2, var) > 0), drop = FALSE]
  xr <- x[rows]
  if (s$model == "logit") {
    z <- if (s$metric == "any5") xr else (xr - mean(xr)) / sd(xr)
    ok <- length(unique(z)) > 1 && all(is.finite(z))
    prep[[i]] <- list(rows = rows, D = cbind(Xs, z = z), ok = ok, type = "logit")
  } else {
    cut <- quantile(xr, 0.67, names = FALSE)
    e <- if (cut == 0) as.integer(xr > 0) else as.integer(xr >= cut)
    ok <- length(unique(e)) > 1
    wts <- NULL
    if (ok) { ps <- glm.fit(Xs, e, family = binomial())$fitted.values; wts <- e / ps + (1 - e) / (1 - ps) }
    prep[[i]] <- list(rows = rows, D = cbind(1, e = e), w = wts, ok = ok, type = "ipw")
  }
}

est_logit <- function(D, y) {
  f <- suppressWarnings(glm.fit(D, y, family = binomial()))
  r <- f$rank; piv <- f$qr$pivot[seq_len(r)]
  V <- chol2inv(f$qr$qr[seq_len(r), seq_len(r), drop = FALSE])
  j <- which(colnames(D)[piv] == "z")
  if (!length(j)) return(c(NA, NA))
  c(f$coefficients["z"], sqrt(V[j, j]))
}
est_ipw <- function(D, y, wts) {
  f <- suppressWarnings(glm.fit(D, y, weights = wts, family = quasibinomial()))
  mu <- f$fitted.values
  A <- crossprod(D, D * (wts * mu * (1 - mu)))
  U <- D * (wts * (y - mu))
  Ai <- tryCatch(solve(A), error = function(e) NULL)
  if (is.null(Ai)) return(c(NA, NA))
  V <- Ai %*% crossprod(U) %*% Ai
  c(f$coefficients[2], sqrt(V[2, 2]))
}
run_specs <- function(y) {
  t(vapply(prep, function(p) {
    if (!p$ok) return(c(NA_real_, NA_real_))
    yy <- y[p$rows]
    if (p$type == "logit") est_logit(p$D, yy) else est_ipw(p$D, yy, p$w)
  }, numeric(2)))
}
spec_stats <- function(es) {
  ok <- !is.na(es[, 1]) & !is.na(es[, 2]) & es[, 2] > 0
  b <- es[ok, 1]; z <- b / es[ok, 2]
  med <- median(b); dom <- sign(med)
  c(median = med, n_sig = sum(abs(z) > 1.96 & sign(z) == dom), stouffer = sum(z) / sqrt(length(z)), k = length(z))
}

obs <- run_specs(y_obs)
specs[, `:=`(est = obs[, 1], se = obs[, 2])]
specs[, `:=`(or = exp(est), lo = exp(est - 1.96 * se), hi = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))]
S_obs <- spec_stats(obs)

# 零分布：只含协变量的模型 → 预测概率 → 模拟结局 → 重跑全部规格
p_hat <- glm.fit(X, y_obs, family = binomial())$fitted.values
set.seed(SEED)
S_null <- matrix(NA_real_, N_NULL, 4)
for (r in seq_len(N_NULL)) {
  ys <- rbinom(length(p_hat), 1, p_hat)
  S_null[r, ] <- spec_stats(run_specs(ys))
  if (r %% 25 == 0) message(sprintf("零分布模拟 %d / %d（%s）", r, N_NULL, format(Sys.time(), "%H:%M")))
}
# 经验 P 值用 (k + 1) / (N + 1)，避免模拟次数有限时报告 P = 0
p_med  <- (sum(abs(S_null[, 1]) >= abs(S_obs["median"])) + 1) / (N_NULL + 1)
p_nsig <- (sum(S_null[, 2] >= S_obs["n_sig"]) + 1) / (N_NULL + 1)
p_z    <- (sum(abs(S_null[, 3]) >= abs(S_obs["stouffer"])) + 1) / (N_NULL + 1)

w("\n## 1. 规格曲线总览")
w("规格总数：", nrow(specs), "；可估计：", S_obs["k"], "；零分布模拟次数：", N_NULL)
w("效应尺度：logistic 规格中连续指标为每 1 个标准差的 OR，二分指标（≥5 分钟）与 IPW 规格为暴露 vs 非暴露的 OR")
w(sprintf("中位 OR：%.2f（零分布中 |中位 log OR| ≥ 观测值的比例 P = %s）", exp(S_obs["median"]), fmt_p(p_med)))
w(sprintf("与中位效应同向且 P<0.05 的规格数：%d / %d（P = %s）", S_obs["n_sig"], S_obs["k"], fmt_p(p_nsig)))
w(sprintf("Stouffer 合并 Z：%.2f（P = %s）", S_obs["stouffer"], fmt_p(p_z)))
w(sprintf("OR >1 的规格：%d；OR <1 的规格：%d", sum(specs$or > 1, na.rm = TRUE), sum(specs$or < 1, na.rm = TRUE)))
w("\n  -- 各维度选项下的中位 OR（及 P<0.05 的规格比例）")
for (dim in c("thr", "metric", "src", "rng", "carry", "model")) {
  s <- specs[!is.na(est), .(中位OR = round(exp(median(est)), 2), 显著比例 = sprintf("%.0f%%", 100 * mean(p < 0.05)), 规格数 = .N), by = dim]
  w("  [", dim, "]"); w(table_text(s))
}
main_spec <- specs[thr == "abs65" & metric == "minutes" & src == "all" & rng == "loose" & carry == "c15" & model == "logit"]
w("\n预设主分析对应的规格（MAP<65 累计分钟，线性项每 SD）：", fmt_or(main_spec$or, main_spec$lo, main_spec$hi, main_spec$p))
fwrite(specs, file.path(OUT_DIR, paste0(pre, "speccurve_specs.csv")))
w("全部规格的估计值：", paste0(pre, "speccurve_specs.csv"), "（只含汇总估计）")
w("耗时：", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " 分钟")

# 规格曲线图：上为按大小排序的 OR 与 95% CI，下为各规格的选择
plot_spec <- function(file, dev) {
  s <- specs[!is.na(est)][order(est)]; s[, rank := .I]
  if (dev == "png") png(file, width = 2400, height = 2000, res = 300) else pdf(file, width = 8, height = 6.7)
  layout(matrix(1:2, 2), heights = c(1, 1.25))
  par(mar = c(0.5, 8.5, 1, 1), col.axis = "#52514e", fg = "#898781")   # 上下面板左边距相同，规格竖直对齐
  sig <- s$p < 0.05
  col <- ifelse(sig, "#2a78d6", "#898781")
  yl <- range(c(s$lo, s$hi)); yl <- c(max(yl[1], 0.2), min(yl[2], 5))
  plot(s$rank, s$or, log = "y", ylim = yl, pch = 16, cex = 0.35, col = col, xaxt = "n", xlab = "",
       ylab = "Odds ratio", bty = "l", las = 1)
  segments(s$rank, pmax(s$lo, yl[1]), s$rank, pmin(s$hi, yl[2]), col = adjustcolor(col, 0.35), lwd = 0.6)
  points(s$rank, s$or, pch = 16, cex = 0.35, col = col)
  abline(h = 1, lty = 2, col = "#898781")
  mk <- s[thr == "abs65" & metric == "minutes" & src == "all" & rng == "loose" & carry == "c15" & model == "logit"]$rank
  points(mk, s[rank == mk]$or, pch = 1, cex = 1.4, col = "#0b0b0b", lwd = 1.2)
  legend("topleft", c("P < 0.05", "P >= 0.05", "Pre-specified main exposure"), pch = c(16, 16, 1),
         col = c("#2a78d6", "#898781", "#0b0b0b"), bty = "n", cex = 0.75)
  dims <- list(model = c(logit = "Logistic", ipw = "IPW"), carry = c(c5 = "Carry 5 min", c15 = "Carry 15 min"),
               rng = c(loose = "Artifact 20-200", strict = "Artifact 40-160"),
               src = c(all = "All BP", invasive = "Arterial only", noninvasive = "Cuff only"),
               metric = c(minutes = "Minutes", auc = "AUC", twa = "TWA", any5 = "Any >=5 min"),
               thr = c(abs55 = "MAP<55", abs60 = "MAP<60", abs65 = "MAP<65", abs70 = "MAP<70", rel20 = "-20% baseline", rel30 = "-30% baseline"))
  labs <- unlist(lapply(names(dims), function(d) dims[[d]]))
  par(mar = c(4.2, 8.5, 0.5, 1))
  plot(NA, xlim = range(s$rank), ylim = c(0.5, length(labs) + 0.5), yaxt = "n", xlab = "Specification (ranked by OR)",
       ylab = "", bty = "n")
  axis(2, at = seq_along(labs), labels = labs, las = 1, cex.axis = 0.6, tick = FALSE)
  yy <- 0
  for (d in names(dims)) for (k in names(dims[[d]])) {
    yy <- yy + 1; hit <- s[[d]] == k
    points(s$rank[hit], rep(yy, sum(hit)), pch = 15, cex = 0.25, col = col[hit])
  }
  dev.off()
}
if (MAKE_FIGURES) {
  plot_spec(file.path(fig_dir, paste0(fig_pre, "fig_spec_curve.png")), "png")
  plot_spec(file.path(fig_dir, paste0(fig_pre, "fig_spec_curve.pdf")), "pdf")
  w("规格曲线图：figures/", fig_pre, "fig_spec_curve.png / .pdf")
}
}

w("\n完成。", if (!REAL) "【调试模式，结果无意义】" else "")
rep_$close()
