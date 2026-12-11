# ============================================================
# 升级第 1 批（U1）：可行性描述，不计算任何暴露与结局的关联
# A. 分析队列中以有创动脉压为来源的手术：例数、动脉记录覆盖率、记录间隔、覆盖率 ≥90% 的例数
# B. 分析队列术中 MAP（读数水平）的百分位数，供以后模拟 INSPIRE 的分箱
# 复用 R_exposure_engine.R 的 prep_bp_rows() / bp_metrics()（不修改引擎）；
# 只从 analysis_data.csv 读取 LOG_ID 与 bp_source 两列，不读任何结局列。
# 输出：output_safe/U1_feasibility_data.txt、output_safe/tables/U1_*.csv（只含汇总）
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("R_exposure_engine.R")
options(width = 200)
rep_ <- open_report(file.path(OUT_DIR, "U1_feasibility_data.txt"))
w <- rep_$w
w("U1 可行性（不涉及结局）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
ana  <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"), select = c("LOG_ID", "bp_source"))
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% cand$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM), an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]
info[, win_end   := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]
info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]
win <- info[LOG_ID %in% ana$LOG_ID, .(LOG_ID, win_start, win_end)]

raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE),
                        function(p) as.data.table(read_parquet(p))), fill = TRUE)
raw <- raw[LOG_ID %in% ana$LOG_ID]
bp <- prep_bp_rows(raw); rm(raw)

# 与 bp_metrics(mode = "case", carry = 15) 相同的读数选择，保留读数水平的结果（时间点、MAP、持续分钟）
readings <- function(bp, win, carry = 15, rng = c(20, 200), art_min = 10) {
  b <- bp[!is.na(map) & !is.na(t) & map >= rng[1] & map <= rng[2]]
  b <- merge(b, win[!is.na(win_start) & !is.na(win_end)], by = "LOG_ID")[t >= win_start & t <= win_end]
  b[, n_art := sum(source == "有创动脉"), by = LOG_ID]
  b <- b[(n_art >= art_min & source == "有创动脉") | (n_art < art_min & source == "无创袖带")]
  b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
  b <- b[keep == TRUE, .(map = median(map), source = source[1]), by = .(LOG_ID, t, win_start, win_end)]
  setorder(b, LOG_ID, t)
  b[, t_next := shift(t, type = "lead"), by = LOG_ID]
  b[, t_stop := pmin(fifelse(is.na(t_next), win_end, t_next), t + carry * 60, win_end)]
  b[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]
  b[]
}
r <- readings(bp, win)
eng <- bp_metrics(bp, win, carry = 15)
chk <- merge(r[, .(n = .N, mon = sum(dur), src = source[1]), by = LOG_ID], eng, by = "LOG_ID")
ok_eng <- nrow(chk) == nrow(eng) && all(chk$n == chk$n_readings) && max(abs(chk$mon - chk$monitored_min)) < 1e-8 && all(chk$src == chk$bp_source)
w("\n读数水平重建与 bp_metrics() 一致（读数个数、监测分钟、来源）：", if (ok_eng) "PASS" else "FAIL")
ok_src <- all(merge(eng[, .(LOG_ID, s1 = bp_source)], ana[, .(LOG_ID, s2 = bp_source)], by = "LOG_ID")[, s1 == s2])
w("引擎选定来源与 analysis_data 的 bp_source 一致：", if (ok_src) "PASS" else "FAIL")
w("分析队列手术数：", fmt_n(nrow(ana)), "；有时间窗内读数：", fmt_n(uniqueN(r$LOG_ID)))

# ---------- A. 有创动脉来源手术 ----------
w("\n## A. 以有创动脉压为来源的手术（03 规则：时间窗内动脉读数 ≥10 个）")
a <- r[source == "有创动脉"]
case_win <- unique(a[, .(LOG_ID, case_min = as.numeric(difftime(win_end, win_start, units = "mins")))])
a[, gap := as.numeric(difftime(t_next, t, units = "mins"))]
per <- a[, .(first_t = min(t), last_t = max(t), covered = sum(dur),
             span = as.numeric(difftime(max(t), min(t), units = "mins")),
             cov_span = sum(pmin(gap, 15), na.rm = TRUE) / sum(gap, na.rm = TRUE),
             min_bins = uniqueN(floor(as.numeric(difftime(t, min(t), units = "mins")))),
             gap_med = median(gap, na.rm = TRUE)), by = LOG_ID]
per <- merge(per, case_win, by = "LOG_ID")
per[, cov_or := pmin(covered / case_min, 1)]
per[, cov_min := pmin(min_bins / (floor(span) + 1), 1)]
n_art <- nrow(per)
w("例数：", fmt_n(n_art), "（占分析队列 ", fmt_pct(n_art, nrow(ana)), "%）")

qrow <- function(x, lab) { q <- quantile(x, c(.05, .10, .25, .5, .75, .90, .95), na.rm = TRUE, names = FALSE)
  data.table(指标 = lab, P5 = q[1], P10 = q[2], P25 = q[3], 中位 = q[4], P75 = q[5], P90 = q[6], P95 = q[7]) }
fmtq <- function(d) d[, lapply(.SD, function(v) if (is.numeric(v)) sprintf("%.1f", v) else v)]
COV <- rbind(qrow(100 * per$cov_or,  "覆盖率① 手术室时间窗（%）"),
             qrow(100 * per$cov_span, "覆盖率② 首末动脉读数之间（%）"),
             qrow(100 * per$cov_min,  "覆盖率③ 首末之间有读数的 1 分钟格（%）"),
             qrow(per$span / per$case_min * 100, "首末动脉读数跨度 / 手术时长（%）"))
w("\n  -- 动脉记录覆盖率分布（按手术）")
w(table_text(fmtq(COV)))
w("定义：① 引擎算法（每个读数延续到下一个读数，最多 15 分钟）覆盖的分钟 / 入出手术室时长，即 03 的 coverage；",
  "② 同样的延续规则，但分母只取首个到末个动脉读数之间（置管前、拔管后不计）；",
  "③ 首末动脉读数之间、至少有一个动脉读数的 1 分钟格所占比例（不做任何延续）。")

# 只分两组（<90% / ≥90%）：分更细时，<11 的格子可由总数相减得出
bins <- function(x) c("<90%" = fmt_n(sum(x < .9)), ">=90%" = fmt_n(sum(x >= .9)))
BIN <- rbind(data.table(定义 = "①", t(bins(per$cov_or))), data.table(定义 = "②", t(bins(per$cov_span))),
             data.table(定义 = "③", t(bins(per$cov_min))))
w("\n  -- 覆盖率分组的例数")
w(table_text(BIN))

g <- a[!is.na(gap)]$gap
GAP <- data.table(指标 = c("全部相邻间隔（汇总）", "每台手术的间隔中位数（按手术分布）"),
                  间隔数或手术数 = c(fmt_n(length(g)), fmt_n(n_art)),
                  中位数 = c(median(g), median(per$gap_med)),
                  P5 = c(quantile(g, .05), quantile(per$gap_med, .05)),
                  P25 = c(quantile(g, .25), quantile(per$gap_med, .25)),
                  P75 = c(quantile(g, .75), quantile(per$gap_med, .75)),
                  P95 = c(quantile(g, .95), quantile(per$gap_med, .95)))
w("\n  -- 动脉记录间隔（分钟；同一手术相邻两个不同时间戳）")
w(table_text(fmtq(GAP)))
w("间隔 >15 分钟所占比例：", sprintf("%.2f%%", 100 * mean(g > 15)), "；间隔 ≤1 分钟所占比例：", sprintf("%.1f%%", 100 * mean(g <= 1)))
fwrite(rbind(COV, GAP[, .(指标, 中位 = 中位数, P5, P25, P75, P95)], fill = TRUE), file.path(OUT_DIR, "tables", "U1_art_coverage_interval.csv"))
fwrite(BIN, file.path(OUT_DIR, "tables", "U1_art_coverage_bins.csv"))

# ---------- B. MAP 百分位数 ----------
w("\n## B. 分析队列术中 MAP 百分位数（读数水平；03 规则选定来源、时间窗内、剔除伪差、同一时刻合并后）")
probs <- c(.025, .05, seq(.10, .90, by = .05), .95, .975)
wq <- function(x, wt, p) { o <- order(x); x <- x[o]; cw <- cumsum(wt[o]) / sum(wt); vapply(p, function(pp) x[which(cw >= pp)[1]], numeric(1)) }
PCT <- data.table(百分位 = sprintf("P%s", 100 * probs),
                  全部读数 = quantile(r$map, probs, names = FALSE),
                  有创读数 = quantile(r[source == "有创动脉"]$map, probs, names = FALSE),
                  袖带读数 = quantile(r[source == "无创袖带"]$map, probs, names = FALSE),
                  全部_按时间加权 = wq(r$map, r$dur, probs))
w("读数数：全部 ", fmt_n(nrow(r)), "；有创 ", fmt_n(sum(r$source == "有创动脉")), "；袖带 ", fmt_n(sum(r$source == "无创袖带")),
  "；手术数 ", fmt_n(uniqueN(r$LOG_ID)))
w(table_text(fmtq(PCT)))
for (col in c("全部读数", "有创读数", "袖带读数", "全部_按时间加权")) {
  i <- which.min(abs(PCT[[col]] - 65))
  w(sprintf("最接近 65 mmHg 的分箱值（%s）：%s = %.1f mmHg", col, PCT$百分位[i], PCT[[col]][i]))
}
w("读数中 MAP<65 所占比例（全部读数）：", sprintf("%.1f%%", 100 * mean(r$map < 65)),
  "；按时间加权：", sprintf("%.1f%%", 100 * sum(r$dur[r$map < 65]) / sum(r$dur)))
w("时间加权 = 每个读数以引擎的持续分钟（延续到下一个读数，最多 15 分钟）为权重。")
fwrite(PCT, file.path(OUT_DIR, "tables", "U1_map_percentiles.csv"))

# ---------- C. 分箱推演：「取最近的分位值」后，「MAP<65」实际对应的原始阈值（不涉及结局） ----------
w("\n## C. 分箱推演：每个原始 MAP 归到最近的分位值（恰在中点时分别按归低、归高两种规则）")
# grid：分箱值（已排序）。原始 MAP 落在相邻分箱值的中点之间时归到该分箱值。
# tie = "low"：恰在中点时归到较低分箱（区间左开右闭）；"high"：归到较高分箱（左闭右开）
bin_to <- function(x, grid, tie = "low") grid[findInterval(x, (head(grid, -1) + tail(grid, -1)) / 2, left.open = tie == "low") + 1]
p5_95 <- PCT$百分位 %in% sprintf("P%s", seq(5, 95, 5))
grids <- list(   # 分箱值来源，以及套用到哪些读数（来源一致）
  list(k = "全部读数，P5–P95（5% 步长）",       g = PCT[p5_95]$全部读数,        x = r$map),
  list(k = "全部读数，P2.5 + P5–P95 + P97.5",   g = PCT$全部读数,               x = r$map),
  list(k = "按时间加权，P5–P95（5% 步长）",     g = PCT[p5_95]$全部_按时间加权, x = r$map),
  list(k = "有创读数，P5–P95（5% 步长）",       g = PCT[p5_95]$有创读数,        x = r[source == "有创动脉"]$map),
  list(k = "袖带读数，P5–P95（5% 步长）",       g = PCT[p5_95]$袖带读数,        x = r[source == "无创袖带"]$map))
w("原始 MAP 为非整数的读数比例：", sprintf("%.1f%%", 100 * mean(r$map != round(r$map))),
  "（多为由收缩/舒张压换算的 MAP）")
BINS <- rbindlist(lapply(grids, function(G) rbindlist(lapply(c("low", "high"), function(tie) {
  gr <- sort(unique(G$g)); x <- G$x
  if (!any(gr < 65)) return(data.table(分箱方案 = G$k, 中点归属 = if (tie == "low") "归低" else "归高", 归到低于65的最高分箱 = "无（最低分箱值 ≥65）",
    归到高于65的最低分箱 = sprintf("%.1f", min(gr)), 分箱后MAP低于65等价于原始MAP = "不可能出现",
    分类不一致的读数比例 = sprintf("%.2f%%", 100 * mean(x < 65)), 原始低于65比例 = sprintf("%.2f%%", 100 * mean(x < 65)), 分箱后低于65比例 = "0.00%"))
  lo <- max(gr[gr < 65]); hi <- min(gr[gr >= 65]); cut65 <- (lo + hi) / 2
  lo2 <- if (any(gr < lo)) (max(gr[gr < lo]) + lo) / 2 else -Inf
  hi2 <- if (any(gr > hi)) (hi + min(gr[gr > hi])) / 2 else Inf
  br <- if (tie == "low") c("(", "]") else c("[", ")")
  bin65 <- bin_to(x, gr, tie) < 65
  data.table(分箱方案 = G$k, 中点归属 = if (tie == "low") "归低" else "归高",
             归到低于65的最高分箱 = sprintf("%.2f：原始 MAP 在 %s%.2f, %.2f%s", lo, br[1], lo2, cut65, br[2]),
             归到高于65的最低分箱 = sprintf("%.2f：原始 MAP 在 %s%.2f, %.2f%s", hi, br[1], cut65, hi2, br[2]),
             分箱后MAP低于65等价于原始MAP = sprintf("%s %.2f", if (tie == "low") "≤" else "<", cut65),
             分类不一致的读数比例 = sprintf("%.2f%%", 100 * mean((x < 65) != bin65)),
             原始低于65比例 = sprintf("%.2f%%", 100 * mean(x < 65)), 分箱后低于65比例 = sprintf("%.2f%%", 100 * mean(bin65)))
}))))
w(table_text(BINS))
w("说明：分箱规则只把原始 MAP 换成最近的分位值，所以「分箱后 MAP<65」等价于「原始 MAP 低于（或等于）65 两侧两个分箱值的中点」。",
  "原始 MAP 多为整数：中点落在 64 与 65 之间时，整数读数的分类不变，只有中点与 65 之间的非整数读数会改变分类；",
  "中点恰为 65.00 时，MAP = 65 的读数归哪一侧取决于中点归属规则。各方案的分箱值都套用到同来源的读数上（时间加权方案套用到全部读数，比例按读数计）。")
fwrite(BINS, file.path(OUT_DIR, "tables", "U1_binning_threshold.csv"))
rep_$close()
