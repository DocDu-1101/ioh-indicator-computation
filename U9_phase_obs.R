# ============================================================
# v2.1 第一批：起点与有效观察时间检查（2026-10-11，U 模块真实结果已知后，事后分析；不拟合任何模型）
#   1. 已报告的各起点 OR 之比（U6_moduleA_assoc.md 第 3 节）的离散程度：最小值、最大值、log 尺度 SD；
#      另列各起点的暴露中位数与 15 分钟阈值的错分比例
#   2. 两种误差算法的比较：只在共同观察时间上算（U5 的做法） vs 各版本按自身观察时间算（模块 A 关联模型所用的暴露）
#   3. 无记录时段的处理：给出代码位置（文件与行号，运行时由代码文本定位），并报告各版本的无记录分钟总数
# 输入：U5 已保存的逐例指标、共同时间指标与窗口；模块 A 主运行保存的内部点估计（只读，用于核对报告值的四舍五入）
# 输出：output_safe/U9_phase_obs.md、output_safe/U9_tables/U9_phase_obs_*.csv
# ============================================================
source("config.R")
source("U9_tools.R")
options(width = 220)
VERS <- c("D1", "D2", "D3", "D4")
mdt <- function(dt) { cols <- names(dt); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                           apply(dt, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
pc <- function(k, n, mover) if (mover && (k < MIN_CELL || n - k < MIN_CELL)) "隐藏（<11）" else sprintf("%.1f%%", 100 * k / n)
CO <- list(MOVER = c(readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds")), ref = "R1"),
           VitalDB = c(readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds")), ref = "Rhi"))

# ---------- 1. 各起点 OR 之比的离散程度 ----------
u6 <- readLines(file.path(OUT_DIR, "U6_moduleA_assoc.md"), encoding = "UTF-8")
s3 <- u6[(grep("^## 3\\.", u6) + 1):(grep("^## 4\\.", u6) - 1)]; s3 <- grep("^\\| (MOVER|VitalDB) \\|", s3, value = TRUE)
PH <- rbindlist(lapply(strsplit(s3, "\\|"), function(x) data.table(队列 = trimws(x[2]), 版本 = trimws(x[3]), 起点 = as.integer(trimws(x[4])),
                                                                   ratio_rep = as.numeric(sub(" .*", "", trimws(x[7]))))))
IA <- readRDS(file.path("derived_local", "U6_internal", "real_moduleA.rds"))      # 主运行内部点估计（只读）
PH[, ratio_int := mapply(function(co, v, p) { P <- IA[[co]]$PT; r <- if (co == "MOVER") "R1_0" else "Rhi_0"; exp(P["b", paste0(v, "_", p)] - P["b", r]) }, 队列, 版本, 起点)]
round_ok <- all(mapply(same_disp, sprintf("%.3f", PH$ratio_rep), PH$ratio_int, 3))
DISP <- PH[版本 %in% VERS, .(起点数 = .N, 最小值 = sprintf("%.3f", min(ratio_rep)), 最大值 = sprintf("%.3f", max(ratio_rep)),
                             `log 尺度 SD（报告值，3 位小数）` = sprintf("%.4f", sd(log(ratio_rep))),
                             `log 尺度 SD（内部全精度）` = sprintf("%.4f", sd(log(ratio_int)))), by = .(队列, 版本)]
# 各起点的暴露中位数与 15 分钟错分（自身观察时间；另列共同观察时间，同 U5）
PE <- rbindlist(lapply(names(CO), function(co) { o <- CO[[co]]; mv <- co == "MOVER"
  X <- o$metrics[version == o$ref & phase == 0, .(LOG_ID, X = min_below)]
  rbindlist(lapply(VERS, function(v) rbindlist(lapply(sort(unique(o$metrics[version == v]$phase)), function(p) {
    d <- merge(X, o$metrics[version == v & phase == p, .(LOG_ID, W = min_below)], by = "LOG_ID")
    cm <- o$common[version == v & phase == p]
    data.table(队列 = co, 版本 = v, 起点 = p, 例数 = nrow(d), 参照暴露中位数 = sprintf("%.1f", median(d$X)), 版本暴露中位数 = sprintf("%.1f", median(d$W)),
               错分15_自身观察时间 = pc(sum((d$X >= 15) != (d$W >= 15)), nrow(d), mv),
               错分15_共同观察时间 = pc(sum((cm$min_below_ref >= 15) != (cm$min_below_ver >= 15)), nrow(cm), mv))
  }))))
}))
PE <- merge(PE, PH[, .(队列, 版本, 起点, 报告OR之比 = sprintf("%.3f", ratio_rep))], by = c("队列", "版本", "起点"), all.x = TRUE)
setorder(PE, 队列, 版本, 起点)
fwrite(PE, file.path(U9_DIR, "U9_phase_obs_by_phase.csv"))

# ---------- 2. 两种误差算法 ----------
ALG <- rbindlist(lapply(names(CO), function(co) { o <- CO[[co]]; mv <- co == "MOVER"
  X <- o$metrics[version == o$ref & phase == 0, .(LOG_ID, X = min_below, obsX = obs_min)]
  rbindlist(lapply(VERS, function(v) rbindlist(lapply(sort(unique(o$metrics[version == v]$phase)), function(p) {
    d <- merge(X, o$metrics[version == v & phase == p, .(LOG_ID, W = min_below, obsW = obs_min)], by = "LOG_ID")
    cm <- o$common[version == v & phase == p]; ec <- cm$min_below_ver - cm$min_below_ref; eo <- d$W - d$X
    data.table(队列 = co, 版本 = v, 起点 = p,
               共同观察分钟_中位 = median(cm$obs_min_ref), 版本自身观察分钟_中位 = median(d$obsW), 参照自身观察分钟_中位 = median(d$obsX),
               均值误差_共同 = mean(ec), 均值误差_自身 = mean(eo), 平均绝对误差_共同 = mean(abs(ec)), 平均绝对误差_自身 = mean(abs(eo)),
               错分15_共同k = sum((cm$min_below_ref >= 15) != (cm$min_below_ver >= 15)), 错分15_自身k = sum((d$X >= 15) != (d$W >= 15)), n = nrow(d))
  }))))
}))
ALG_avg <- ALG[, .(共同观察分钟_中位 = sprintf("%.0f", mean(共同观察分钟_中位)), 版本自身观察分钟_中位 = sprintf("%.0f", mean(版本自身观察分钟_中位)),
                   均值误差_共同 = sprintf("%.2f", mean(均值误差_共同)), 均值误差_自身 = sprintf("%.2f", mean(均值误差_自身)),
                   平均绝对误差_共同 = sprintf("%.2f", mean(平均绝对误差_共同)), 平均绝对误差_自身 = sprintf("%.2f", mean(平均绝对误差_自身)),
                   错分15_共同 = pc(mean(错分15_共同k), n[1], 队列[1] == "MOVER"), 错分15_自身 = pc(mean(错分15_自身k), n[1], 队列[1] == "MOVER")), by = .(队列, 版本)]
fwrite(ALG, file.path(U9_DIR, "U9_phase_obs_algorithms.csv"))

# ---------- 3. 无记录时段的处理：代码位置（按代码文本定位行号）与无记录分钟 ----------
loc <- function(file, pattern) { s <- readLines(file, encoding = "UTF-8", warn = FALSE); i <- grep(pattern, s, fixed = TRUE)
  if (length(i) != 1) stop("代码定位失败：", file, " / ", pattern); sprintf("`%s:%d`", file, i) }
CODE <- data.table(位置 = c(
    loc("U_moduleA_engine.R", "b[, t1 := pmin(fifelse(is.na(t_next), we, t_next), t + carry, we)]"),
    loc("U_moduleA_engine.R", "b[t1 > t, .(LOG_ID, t0 = t, t1, map)]"),
    loc("U_moduleA_engine.R", "j[!is.na(map) & t < t1, .(LOG_ID, t, map)]"),
    loc("U_moduleA_engine.R", "out[obs >= min_frac * len - 1e-9 & !is.na(map), .(LOG_ID, t0 = w0, t1 = w1, map)]"),
    loc("U_moduleA_engine.R", "m <- d[, .(obs_min = sum(dur), min_below = sum(dur[map < thr])"),
    loc("U_moduleA_engine.R", "j[, .(LOG_ID, t0 = pmax(s, i.s), t1 = pmin(e, i.e), map_a, map_b)][t1 > t0][order(LOG_ID, t0)]"),
    loc("R_exposure_engine.R", "b[, t_stop := pmin(fifelse(is.na(t_next), win_end, t_next), t + cap * 60, win_end)]"),
    loc("R_exposure_engine.R", "min_below = sum(dur[map < thr]),")),
  作用 = c(
    "读数 → 区间：每个读数只延续到下一个读数，且最多 carry 秒（R1 2 分钟、D1 3 分钟、D2 5 分钟、R-hi 10 秒），不超过窗口末端；超过部分不生成区间",
    "只保留长度 >0 的区间；区间以外的时间在整个引擎中都是「未观测」，没有任何取值",
    "D1/D2 取样：取样时刻落在参照未观测的时段时，该时刻没有读数（不补值）",
    "D3/D4 窗口中位数：窗口内参照观测 <80% 的窗口无效，不生成区间（该 5 分钟为未观测）",
    "指标：观测分钟与 MAP<65 分钟都只对区间求和；未观测时段既不计入分子，也不计入观测时间（既不算低血压，也不算正常）",
    "共同观察时间：两个版本区间的交集；只在交集上比较误差",
    "R0 引擎（MOVER 主分析）：同样的延续上限（15 分钟），超过部分不计入任何类别",
    "R0 引擎：MAP<65 分钟只对有读数代表的时段求和"))
UN <- rbindlist(lapply(names(CO), function(co) { o <- CO[[co]]; mv <- co == "MOVER"
  w <- o$win[, .(LOG_ID, win_min)]
  rbindlist(lapply(c(o$ref, VERS), function(v) { ph <- sort(unique(o$metrics[version == v]$phase))
    r <- rbindlist(lapply(ph, function(p) { d <- merge(w, o$metrics[version == v & phase == p, .(LOG_ID, obs_min)], by = "LOG_ID", all.x = TRUE)
      d[is.na(obs_min), obs_min := 0]; u <- d$win_min - d$obs_min
      data.table(tot = sum(u), pct = 100 * sum(u) / sum(d$win_min), med = median(u), none = sum(d$obs_min == 0)) }))
    data.table(队列 = co, 版本 = if (v == o$ref) paste0(v, "（参照）") else v, 起点数 = length(ph), 窗口分钟合计 = sprintf("%.0f", sum(w$win_min)),
               无记录分钟合计_起点平均 = sprintf("%.0f", mean(r$tot)), 占窗口时间 = sprintf("%.1f%%", mean(r$pct)),
               每例无记录分钟_中位_起点平均 = sprintf("%.1f", mean(r$med)),
               完全没有区间的病例_起点平均 = if (mv && mean(r$none) > 0 && mean(r$none) < MIN_CELL) "<11" else sprintf("%.1f", mean(r$none)))
  }))
}))

# ---------- 报告 ----------
md <- c("# U9：起点与有效观察时间检查（v2.1 第一批；事后检查，不拟合模型）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9_phase_obs.R`"), "",
  "人群为模块 A 构建人群（MOVER 320、VitalDB 745）；暴露 = MAP<65 累计分钟。MOVER 的比例在分子或其补数 <11 时显示「隐藏（<11）」。", "",
  "## 1. 各起点 OR 之比的离散程度", "",
  sprintf("OR 之比（每 10 分钟，版本 ÷ 参照）取自 `U6_moduleA_assoc.md` 第 3 节（3 位小数）。另用主运行保存的内部全精度点估计重算，核对报告值的四舍五入：%s。log 尺度 SD 为各起点 log(OR 之比) 的样本标准差（D1 3 个起点，D2–D4 5 个起点）。",
          if (round_ok) "全部一致" else "**有不一致**"), "",
  mdt(DISP), "",
  "### 1.1 各起点的暴露中位数、15 分钟错分比例与 OR 之比", "",
  "错分 = 参照与版本在「≥15 分钟」上分类不一致的比例；「自身观察时间」为模块 A 关联模型所用的暴露，「共同观察时间」与 U5 相同。", "",
  mdt(PE), "",
  "## 2. 两种误差算法：共同观察时间 vs 各版本自身观察时间（起点平均）", "",
  "共同观察时间：只在参照与版本都有观测的时段比较（U5_moduleA_measurement.md 的做法）。自身观察时间：参照与版本各自在自己的观测时段上计算 MAP<65 分钟后相减（模块 A 关联模型实际使用的暴露差）。两者之差来自只有一方有观测的时段。误差单位为分钟。", "",
  mdt(ALG_avg), "",
  "各起点的明细见 `output_safe/U9_tables/U9_phase_obs_algorithms.csv`。", "",
  "## 3. 无记录时段没有被当作「没有低血压」", "",
  "代码位置（行号由本脚本运行时按代码文本定位，代码改动后若定位失败脚本会停止）：", "",
  mdt(CODE), "",
  "因此，一段时间没有记录时，它既不进入 MAP<65 分钟（分子），也不进入观测时间；不存在「无记录 = 血压正常」的默认值。各版本的无记录分钟（模块 A 窗口内、该版本没有区间覆盖的时间）：", "",
  mdt(UN), "",
  "说明：参照本身也有无记录时段（读数间隔超过延续上限）。D1–D4 都由 R1 生成：D1/D2 的无记录主要来自取样时刻落在 R1 的缺口；D3/D4 来自 R1 观测不足 80% 的 5 分钟窗口（窗口开头不足 5 分钟的残窗按方案通常无效）。VitalDB 的参照 R-hi 每个读数只延续 10 秒，而 R1 为每分钟中位数、延续 2 分钟，能盖住 R-hi 中较短的缺口，所以 VitalDB 的 D1 无记录分钟比参照还少。")
writeLines(md, file.path(OUT_DIR, "U9_phase_obs.md"))
message("完成：output_safe/U9_phase_obs.md；报告值四舍五入核对：", if (round_ok) "一致" else "不一致")
