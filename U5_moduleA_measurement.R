# ============================================================
# 模块 A 测量误差（补充方案 §3.5；纯描述，不涉及结局）
# 输入：U5_moduleA_versions.R 存在本地的逐例指标（derived_local/U5_moduleA_mover.rds、vitaldb_local/U5_moduleA_vitaldb.rds）
# 比较：MOVER 各版本 vs R1；VitalDB 的 R1 与 D1–D4 vs R-hi。误差 = 版本 − 参照，只在两者共同观测的时间上计算。
# 指标：MAP<65 累计分钟的有符号误差与平均绝对误差（患者 bootstrap 2,000 次，百分位 CI，种子 20261009）、误差分布、
#       ≥15 分钟错分比例、参照 0 / 版本 >0 及相反、按参照观测比例三分位分层的误差、最长连续 MAP<65 的误差；
#       另报 AUC65、TWA65 的平均有符号误差。
# 输出：output_safe/U5_moduleA_measurement.md、output_safe/tables/U5_moduleA_measurement.csv
# ============================================================
source("config.R")
options(width = 220)
SEED <- 20261009; B <- 2000
LAB <- c(R1 = "R1（每分钟）", D1 = "D1（每 3 分钟取样）", D2 = "D2（每 5 分钟取样）", D3 = "D3（5 分钟中位数）", D4 = "D4（D3 + 分位数分箱）")

boot_ci <- function(e, f) {
  set.seed(SEED)
  n <- length(e); idx <- matrix(sample.int(n, n * B, replace = TRUE), n, B)
  st <- apply(idx, 2, function(i) f(e[i]))
  quantile(st, c(.025, .975), names = FALSE)
}
fmt_ci <- function(est, ci, d = 1) sprintf(paste0("%.", d, "f (%.", d, "f 至 %.", d, "f)"), est, ci[1], ci[2])
pc <- function(k, n) if (k < MIN_CELL || n - k < MIN_CELL) sprintf("%s / %s", fmt_n(k), fmt_n(n)) else sprintf("%.1f%%", 100 * k / n)

analyse <- function(obj, ref, cohort) {
  cm <- obj$common; win <- obj$win
  rf <- merge(obj$metrics[version == ref & phase == 0, .(LOG_ID, obs_ref_own = obs_min)], win[, .(LOG_ID, win_min)], by = "LOG_ID")
  rf[, frac := obs_ref_own / win_min]
  # 三分位按秩分成大小相等的三组（观测比例多为 100% 时分位点会重合；同值按 LOG_ID 顺序决定）
  setorder(rf, frac, LOG_ID)
  rf[, tert := factor(c("低", "中", "高")[ceiling(3 * seq_len(.N) / .N)], levels = c("低", "中", "高"))]
  cm <- merge(cm, rf[, .(LOG_ID, tert)], by = "LOG_ID")
  rbindlist(lapply(split(cm, by = c("version", "phase"), keep.by = TRUE), function(d) {
    e <- d$min_below_ver - d$min_below_ref; n <- nrow(d)
    q <- quantile(e, c(.05, .25, .5, .75, .95))
    r15 <- d$min_below_ref >= 15; v15 <- d$min_below_ver >= 15
    r0 <- d$min_below_ref == 0; v0 <- d$min_below_ver == 0
    el <- d$longest_ver - d$longest_ref
    tt <- d[, .(n = .N, se = mean(min_below_ver - min_below_ref), mae = mean(abs(min_below_ver - min_below_ref))), by = tert][order(tert)]
    data.table(队列 = cohort, 版本 = LAB[d$version[1]], 起点_分钟 = d$phase[1], 例数 = fmt_n(n),
               共同观测分钟_中位 = sprintf("%.0f", median(d$obs_min_ref)),
               有符号误差_均值CI = fmt_ci(mean(e), boot_ci(e, mean), 2),
               平均绝对误差_CI = fmt_ci(mean(abs(e)), boot_ci(abs(e), mean), 2),
               误差_中位IQR = sprintf("%.1f (%.1f 至 %.1f)", q[3], q[2], q[4]), 误差_P5至P95 = sprintf("%.1f 至 %.1f", q[1], q[5]),
               至少15分钟错分 = pc(sum(r15 != v15), n),
               # 两个方向之和 = 总错分：任一方向 <11 时另一方向也隐藏，避免相减得出
               参照达15版本未达 = if (min(sum(r15 & !v15), sum(!r15 & v15)) < MIN_CELL) "隐藏" else pc(sum(r15 & !v15), n),
               参照未达版本达15 = if (min(sum(r15 & !v15), sum(!r15 & v15)) < MIN_CELL) "隐藏" else pc(sum(!r15 & v15), n),
               参照0版本非0 = pc(sum(r0 & !v0), n), 参照非0版本0 = pc(sum(!r0 & v0), n),
               分层_低中高_有符号误差 = paste(sprintf("%.2f", tt$se), collapse = " / "), 分层_低中高_平均绝对误差 = paste(sprintf("%.2f", tt$mae), collapse = " / "),
               AUC65_有符号误差均值 = sprintf("%.1f", mean(d$auc_ver - d$auc_ref)), TWA65_有符号误差均值 = sprintf("%.3f", mean(d$twa_ver - d$twa_ref)),
               最长段_有符号误差均值 = sprintf("%.2f", mean(el)), 最长段_平均绝对误差 = sprintf("%.2f", mean(abs(el))),
               最长段_误差中位IQR = sprintf("%.1f (%.1f 至 %.1f)", median(el), quantile(el, .25), quantile(el, .75)),
               参照最长段受截断 = pc(sum(d$longest_censored_ref), n))
  }))
}
mov <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))
vit <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))
TM <- analyse(mov, "R1", "MOVER（参照 = R1）")
TV <- analyse(vit, "Rhi", "VitalDB（参照 = R-hi，原始 2 秒）")
TAB <- rbind(TM, TV)
setorder(TAB, 队列, 版本, 起点_分钟)
fwrite(TAB, file.path(OUT_DIR, "tables", "U5_moduleA_measurement.csv"))

mdt <- function(d, cols) c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                           apply(d[, ..cols], 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
c1 <- c("队列", "版本", "起点_分钟", "例数", "共同观测分钟_中位", "有符号误差_均值CI", "平均绝对误差_CI", "误差_中位IQR", "误差_P5至P95")
c2 <- c("队列", "版本", "起点_分钟", "至少15分钟错分", "参照达15版本未达", "参照未达版本达15", "参照0版本非0", "参照非0版本0")
c3 <- c("队列", "版本", "起点_分钟", "分层_低中高_有符号误差", "分层_低中高_平均绝对误差", "AUC65_有符号误差均值", "TWA65_有符号误差均值")
c4 <- c("队列", "版本", "起点_分钟", "最长段_有符号误差均值", "最长段_平均绝对误差", "最长段_误差中位IQR", "参照最长段受截断")
md <- c("# U5：模块 A 测量误差（纯描述，不涉及结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U5_moduleA_versions.R`（版本构建）、`U5_moduleA_measurement.R`（本表）　　方案：§3.2–3.5"), "",
  "**说明**：误差 = 版本 − 参照（单位：MAP<65 累计分钟，除非另注），只在参照与该版本**共同观测**的时间上计算。95% CI 来自患者层面 bootstrap（2,000 次，百分位法，种子 20261009）。",
  "MOVER 的参照为 R1（flowsheet 有创 MAP，约每分钟一次，延续 ≤2 分钟）；VitalDB 的参照为 R-hi（原始 ART_MBP，约每 2 秒，延续 ≤10 秒），R1 在 VitalDB 中也作为被比较的版本。",
  "起点 = 取样或 5 分钟窗口相对模块 A 窗口起点的偏移（分钟）；起点 0 为方案的主版本，其余为敏感性（方案 §3.3）。比例的分子或其补数 <11 时显示为「分子 / 分母」形式中的 <11。", "",
  "## 1. MAP<65 累计分钟的误差", "", mdt(TAB, c1), "",
  "## 2. 分类错误", "", "「至少15分钟错分」= 参照与版本在「≥15 分钟」上的分类不一致的比例。", "", mdt(TAB, c2), "",
  "## 3. 按记录质量分层（参照版本的观测比例三分位：低 / 中 / 高）与其他暴露指标", "", mdt(TAB, c3), "",
  "## 4. 最长连续 MAP<65（分钟）的误差（方案 §5 的探索性指标；共同观测时间上）", "",
  "「参照最长段受截断」= 参照版本中最长段的起点或终点紧邻未观测时段的病例（这些病例在模块 C 的最长段分析中按方案排除）。", "", mdt(TAB, c4))
writeLines(md, file.path(OUT_DIR, "U5_moduleA_measurement.md"))
