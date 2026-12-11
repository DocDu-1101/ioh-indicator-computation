# ============================================================
# 投稿前审查 阶段 5：血压暴露构建审计（第一部分：不涉及任何结局）
# A. 引擎核对：R_exposure_engine.R 的 bp_metrics() 在全部候选手术上重算，与 03 的 exposure_ioh.csv 逐台比较
# B. 记录质量：按监测来源与暴露组汇总记录间隔、重复时间戳、直接 MAP vs 换算、>15 分钟缺口、覆盖率
# C. 有创 vs 袖带一致性：同一手术中相隔 ±2 分钟内的配对读数，Bland–Altman 汇总
# 只输出汇总：output_safe/R5_exposure_audit.txt、tables/R5_*.csv
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("R_exposure_engine.R")
rep_ <- open_report(file.path(OUT_DIR, "R5_exposure_audit.txt"))
w <- rep_$w
w("血压暴露构建审计（投稿前审查阶段 5，第一部分：不涉及结局）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))
ana  <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"), select = c("LOG_ID", "min_below65", "bp_source"))
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% cand$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM), an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
info[, win_end   := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]
win <- info[, .(LOG_ID, win_start, win_end)]

raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE),
                        function(p) as.data.table(read_parquet(p))), fill = TRUE)
raw <- raw[LOG_ID %in% cand$LOG_ID]
bp <- prep_bp_rows(raw); rm(raw)

# ---------- A. 引擎核对 ----------
w("\n## A. 引擎核对：bp_metrics() vs 03 的 exposure_ioh.csv（全部候选手术）")
e <- bp_metrics(bp, win, carry = 15)
cmp <- merge(expo[!is.na(n_readings), .(LOG_ID, n_readings, monitored_min, min_below65, min_below55, auc65, twa65, map_median)],
             e, by = "LOG_ID", suffixes = c("_03", "_eng"), all = TRUE)
dif <- function(a, b) max(abs(a - b), na.rm = TRUE)
w("手术数：03 有读数 ", fmt_n(sum(!is.na(cmp$n_readings_03))), "；引擎 ", fmt_n(sum(!is.na(cmp$n_readings_eng))))
chk <- data.table(指标 = c("n_readings", "monitored_min", "min_below65", "min_below55", "auc65", "twa65", "map_median"),
                  最大绝对差 = c(dif(cmp$n_readings_03, cmp$n_readings_eng), dif(cmp$monitored_min_03, cmp$monitored_min_eng),
                             dif(cmp$min_below65, cmp$min_below), dif(cmp$min_below55_03, cmp$min_below55_eng),
                             dif(cmp$auc65, cmp$auc), dif(cmp$twa65, cmp$twa), dif(cmp$map_median_03, cmp$map_median_eng)))
w(table_text(chk[, .(指标, 最大绝对差 = sprintf("%.2e", 最大绝对差))]))
w("引擎与 03 一致（全部 <1e-8）：", if (all(chk$最大绝对差 < 1e-8)) "PASS" else "FAIL")
w("单元测试：见 output_safe/R5_unit_tests.txt（tests/test_exposure_engine.R）")

# ---------- B. 记录质量（分析队列 730，按 03 选定的数据源） ----------
w("\n## B. 记录质量（分析队列；只统计 03 选定数据源的读数、时间窗内）")
b <- merge(bp[map >= 20 & map <= 200], win, by = "LOG_ID")[t >= win_start & t <= win_end]
b <- merge(b, ana[, .(LOG_ID, chosen = bp_source, min_below65)], by = "LOG_ID")
b <- b[source == chosen]
b[, expo_grp := cut(min_below65, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0", ">0-5", ">5-15", ">15-30", ">30"))]
dup <- b[, .(n_rows = .N, n_t = uniqueN(t), direct = sum(is_map)), by = .(LOG_ID, chosen, expo_grp)]
setorder(b, LOG_ID, t)
bt <- unique(b[, .(LOG_ID, t, chosen, expo_grp)])
bt[, gap := as.numeric(difftime(shift(t, type = "lead"), t, units = "mins")), by = LOG_ID]
g <- bt[!is.na(gap)]
cov <- merge(expo[, .(LOG_ID, coverage)], ana[, .(LOG_ID, chosen = bp_source, min_below65)], by = "LOG_ID")
cov[, expo_grp := cut(min_below65, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0", ">0-5", ">5-15", ">15-30", ">30"))]
qfmt <- function(x) { q <- quantile(x, c(.25, .5, .75), na.rm = TRUE); sprintf("%.1f (%.1f-%.1f)", q[2], q[1], q[3]) }
summ <- function(by) {
  G <- g[, .(间隔分钟_中位IQR = qfmt(gap), 缺口超15分钟比例 = sprintf("%.2f%%", 100 * mean(gap > 15))), by = by]
  D <- dup[, .(手术数 = fmt_n(.N), 重复时间戳行比例 = sprintf("%.2f%%", 100 * (1 - sum(n_t) / sum(n_rows))),
               直接MAP行比例 = sprintf("%.1f%%", 100 * sum(direct) / sum(n_rows))), by = by]
  C <- cov[, .(覆盖率_中位IQR = qfmt(100 * pmin(coverage, 1)), 覆盖率低于80比例 = sprintf("%.1f%%", 100 * mean(coverage < 0.8))), by = by]
  Reduce(function(x, y) merge(x, y, by = by), list(D, G, C))
}
w("\n  -- 按监测来源"); S1 <- summ("chosen"); w(table_text(S1))
w("\n  -- 按监测来源 × 暴露组"); S2 <- summ(c("chosen", "expo_grp"))[order(chosen, expo_grp)]; w(table_text(S2))
w("说明：间隔 = 同一手术相邻两个不同时间戳之间的分钟数；缺口 >15 分钟的部分按算法不计入任何类别；",
  "覆盖率 = 有读数覆盖的分钟 / 手术时长（03 定义，>100% 截为 100%）。")
fwrite(rbind(S1[, level := "source"], S2[, level := "source x exposure"], fill = TRUE), file.path(OUT_DIR, "tables", "R5_bp_quality.csv"))

# ---------- C. 有创 vs 袖带一致性 ----------
w("\n## C. 有创与袖带血压一致性（同一手术、时间窗内、相隔 ±2 分钟的配对）")
pb <- merge(bp[map >= 20 & map <= 200], win, by = "LOG_ID")[t >= win_start & t <= win_end]
pb[, keep := is_map == max(is_map), by = .(LOG_ID, t, source)]
pb <- pb[keep == TRUE, .(map = median(map)), by = .(LOG_ID, t, source)]
art <- pb[source == "有创动脉", .(LOG_ID, t_a = t, map_a = map)]
cuf <- pb[source == "无创袖带", .(LOG_ID, t_c = t, map_c = map)]
# 每个袖带读数配对最近的有创读数（±2 分钟内）
setkey(art, LOG_ID, t_a); cuf[, t_join := t_c]; art[, t_join := t_a]
setkey(art, LOG_ID, t_join); setkey(cuf, LOG_ID, t_join)
pr <- art[cuf, roll = "nearest", on = .(LOG_ID, t_join)]
pr <- pr[!is.na(map_a) & abs(as.numeric(difftime(t_a, t_c, units = "mins"))) <= 2]
pr[, d := map_a - map_c]
n_pairs <- nrow(pr); n_case <- uniqueN(pr$LOG_ID)
bias <- mean(pr$d); sdd <- sd(pr$d)
w("配对数：", fmt_n(n_pairs), "；涉及手术：", fmt_n(n_case), "（其中属于分析队列：", fmt_n(uniqueN(pr[LOG_ID %in% ana$LOG_ID]$LOG_ID)), "）")
if (n_case >= MIN_CELL) {
  w(sprintf("偏差（有创 − 袖带）均值 %.1f mmHg；SD %.1f；95%% 一致性界限 %.1f 至 %.1f mmHg", bias, sdd, bias - 1.96 * sdd, bias + 1.96 * sdd))
  # 按手术聚类：先算每台手术的平均差，再汇总，避免读数多的手术主导
  pc <- pr[, .(d = mean(d), n = .N), by = LOG_ID]
  w(sprintf("按手术平均后：偏差 %.1f mmHg（手术间 SD %.1f）；每台手术配对数中位 %.0f（IQR %.0f-%.0f）",
            mean(pc$d), sd(pc$d), median(pc$n), quantile(pc$n, .25), quantile(pc$n, .75)))
  # MAP<65 分类的一致性
  kt <- table(art = factor(pr$map_a < 65, c(TRUE, FALSE)), cuff = factor(pr$map_c < 65, c(TRUE, FALSE)))
  w(sprintf("以 65 mmHg 分类：两者都 <65 %s；仅有创 <65 %s；仅袖带 <65 %s；两者都 ≥65 %s",
            fmt_n(kt["TRUE", "TRUE"]), fmt_n(kt["TRUE", "FALSE"]), fmt_n(kt["FALSE", "TRUE"]), fmt_n(kt["FALSE", "FALSE"])))
  w("注意：配对只来自同时有两种监测的手术（多为置管前后或并行测量），不能代表全部手术；",
    "一致性界限未校正同一手术内读数的相关性。")
  fwrite(data.table(n_pairs = n_pairs, n_cases = n_case, bias = bias, sd = sdd, loa_lo = bias - 1.96 * sdd, loa_hi = bias + 1.96 * sdd,
                    bias_by_case = mean(pc$d), sd_by_case = sd(pc$d)), file.path(OUT_DIR, "tables", "R5_bland_altman.csv"))
}

# ---------- D. 混合规则会多保留多少读数（只描述暴露，不涉及结局） ----------
w("\n## D. 暴露定义变体的描述（分析队列；不涉及结局）")
VAR <- list(
  "原规则（整台、延续 15 分钟、手术室进出）" = list(carry = 15, mode = "case", cap = NULL, w = "or"),
  "混合时间点规则" = list(carry = 15, mode = "hybrid", cap = NULL, w = "or"),
  "延续 10 分钟" = list(carry = 10, mode = "case", cap = NULL, w = "or"),
  "延续 5 分钟" = list(carry = 5, mode = "case", cap = NULL, w = "or"),
  "不填补（每个读数 1 分钟）" = list(carry = 15, mode = "case", cap = 1, w = "or"),
  "麻醉起止窗口" = list(carry = 15, mode = "case", cap = NULL, w = "an"))
win_an <- info[, .(LOG_ID, win_start = an_s, win_end = an_e)][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
DV <- rbindlist(lapply(names(VAR), function(k) { v <- VAR[[k]]
  r <- bp_metrics(bp, if (v$w == "an") win_an else win, carry = v$carry, mode = v$mode, cap_fixed = v$cap)[LOG_ID %in% ana$LOG_ID]
  q <- quantile(r$min_below, c(.25, .5, .75))
  data.table(定义 = k, 手术数 = fmt_n(nrow(r)), MAP65分钟_中位IQR = sprintf("%.0f (%.0f-%.0f)", q[2], q[1], q[3]),
             任一低于65比例 = sprintf("%.1f%%", 100 * mean(r$min_below > 0)),
             监测分钟_中位 = sprintf("%.0f", median(r$monitored_min)),
             混合来源手术 = if (v$mode == "hybrid") fmt_n(sum(r$bp_source == "混合")) else "") }))
w(table_text(DV))
w("麻醉起止窗口：分析队列中有麻醉起止时间的手术 ", fmt_n(sum(ana$LOG_ID %in% win_an$LOG_ID)))
rep_$close()
