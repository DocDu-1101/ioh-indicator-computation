# ============================================================
# v2.1 第一批 T2：误差来源（2026-10-11，U 模块真实结果已知后，事后分析；只用暴露数据与协变量，不涉及结局）
# 人群：模块 A 构建人群（MOVER 320、VitalDB 745）；X = 参照的 MAP<65 累计分钟，W = 版本的（各自观察时间，模块 A 关联分析所用）
#   1. 平移、压缩还是排序变化：均值差（W − X）、SD 比（W/X）、Spearman ρ、Kendall τ，另列 W 对 X 的最小二乘截距与斜率
#   2. 参照中的低血压发作按长度分为 <3、3–<5、5–<10、≥10 分钟，各类在「丢失分钟」中所占比例
#      丢失分钟 = 参照中 MAP<65、而版本没有计为 MAP<65 的分钟，分两部分：(a) 版本有观测但 ≥65；(b) 版本在该时段没有观测
#   3. 误差与手术时长（模块 A 窗口长度）、与参照暴露（三分位）的关系
#   4. 协变量条件化的 λc = Cov(rX, rW)/Var(rW)（rX、rW 为 X、W 对模块 A 协变量线性回归的残差），
#      与 U8_results.md 中已报告的每 10 分钟 OR 之比并列（只读报告中的汇总数字）；λc 只是近似，是否成立留待后续模拟研究检验
# 输入：U9_moduleA_rebuild.R 存在本地的区间（已与 U5 逐项核对一致）
# 输出：output_safe/U9_T2_error_sources.md、output_safe/U9_tables/U9_T2_*.csv
# ============================================================
source("config.R")
source("U_moduleA_engine.R")
source("U_vitaldb_prep.R")
source("U9_tools.R")
options(width = 220)
VERS <- c("D1", "D2", "D3", "D4")
f2 <- function(x, d = 2) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = d))

load_cohort <- function(cohort) {
  if (cohort == "MOVER") {
    o <- readRDS(file.path(LOCAL_DIR, "U9_moduleA_iv_mover.rds"))
    a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"), select = c("LOG_ID", "age", "asa", "proc_group", "mis", "case_min"))
    cov <- a[, .(LOG_ID, age, asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")),
                 proc = factor(proc_group), mis, log_dur = log(case_min))]
  } else {
    o <- readRDS(file.path("vitaldb_local", "U9_moduleA_iv_vitaldb.rds"))
    ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
    cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
    v <- merge(vitaldb_covariates(cs), ids[, .(caseid, grp)], by = "caseid")         # 只用协变量，不构建结局
    cov <- v[, .(LOG_ID = as.character(caseid), age = age_num, asa3, proc = factor(grp, levels = c("结直肠", "胃", "胰腺")), mis, log_dur)]
  }
  o$cohort <- cohort; o$cov <- cov; o
}
CO <- list(MOVER = load_cohort("MOVER"), VitalDB = load_cohort("VitalDB"))
stopifnot(nrow(CO$MOVER$win) == 320, nrow(CO$VitalDB$win) == 745)

xw <- function(o, v, p) {                                   # 按 LOG_ID 对齐的 X、W
  ids <- sort(o$win$LOG_ID)
  X <- o$metrics[version == o$ref & phase == 0][match(ids, LOG_ID)]$min_below
  W <- o$metrics[version == v & phase == p][match(ids, LOG_ID)]$min_below
  list(ids = ids, X = X, W = W)
}
phases_of <- function(o, v) sort(unique(o$metrics[version == v]$phase))

# ---------- 1. 平移 / 压缩 / 排序 ----------
T21 <- rbindlist(lapply(CO, function(o) rbindlist(lapply(VERS, function(v) {
  r <- rbindlist(lapply(phases_of(o, v), function(p) { z <- xw(o, v, p); cf <- coef(lm(z$W ~ z$X))
    data.table(队列 = o$cohort, 版本 = v, 起点 = as.character(p), 均值差 = mean(z$W - z$X), SD比 = sd(z$W) / sd(z$X),
               Spearman = cor(z$X, z$W, method = "spearman"), Kendall = cor(z$X, z$W, method = "kendall"), 截距 = cf[[1]], 斜率 = cf[[2]]) }))
  rbind(r, r[, c(.(队列 = 队列[1], 版本 = 版本[1], 起点 = "平均"), lapply(.SD, mean)), .SDcols = 均值差:斜率])
}))))
fwrite(T21, file.path(U9_DIR, "U9_T2_shift_scale_rank.csv"))

# ---------- 2. 按参照发作长度分解丢失分钟 ----------
EP_BR <- c(0, 3, 5, 10, Inf); EP_LAB <- c("<3 分钟", "3–<5 分钟", "5–<10 分钟", "≥10 分钟")
ref_episodes <- function(ref) {
  d <- copy(ref); setorder(d, LOG_ID, t0); d[, rid := .I]; d[, dur := (t1 - t0) / 60]; d[, low := map < 65]
  d[, contig := abs(t0 - shift(t1, fill = -Inf)) <= 1e-6, by = LOG_ID]
  d[, brk := !low | low != shift(low, fill = FALSE) | !contig, by = LOG_ID]
  d[, ep := cumsum(brk), by = LOG_ID]
  d[low == TRUE, ep_len := sum(dur), by = .(LOG_ID, ep)]
  d[low == TRUE, ep_cls := cut(ep_len, EP_BR, labels = EP_LAB, right = FALSE)]
  d
}
iv_join <- function(a, b) {                                  # 保留参照区间编号 rid 的交集
  A <- a[, .(LOG_ID, s = t0, e = t1, map_a = map, rid)]; B <- b[, .(LOG_ID, s = t0, e = t1, map_b = map)]
  setkey(B, LOG_ID, s, e)
  j <- foverlaps(A, B, by.x = c("LOG_ID", "s", "e"), by.y = c("LOG_ID", "s", "e"), nomatch = NULL)
  j[, .(LOG_ID, rid, t0 = pmax(s, i.s), t1 = pmin(e, i.e), map_a, map_b)][t1 > t0]
}
lost_one <- function(o, v, p) {
  R <- ref_episodes(o$V[[o$ref]][["0"]])
  J <- iv_join(R[low == TRUE, .(LOG_ID, t0, t1, map, rid)], o$V[[v]][[as.character(p)]])
  J[, dur := (t1 - t0) / 60]
  per <- J[, .(obs_low = sum(dur[map_b < 65]), obs_notlow = sum(dur[map_b >= 65]), obs = sum(dur)), by = rid]
  L <- merge(R[low == TRUE, .(rid, ep_cls, dur)], per, by = "rid", all.x = TRUE)
  for (cc in c("obs_low", "obs_notlow", "obs")) set(L, which(is.na(L[[cc]])), cc, 0)
  L[, unobs := pmax(dur - obs, 0)]
  # 版本多计的分钟（版本 MAP<65 而参照有观测但 ≥65，或参照无观测）：用于说明净误差
  Vv <- o$V[[v]][[as.character(p)]]; Jg <- iv_join(R[, .(LOG_ID, t0, t1, map, rid)], Vv[map < 65])
  gain_obs <- sum(Jg[map_a >= 65, (t1 - t0) / 60]); ver_low <- sum(Vv[map < 65, (t1 - t0) / 60])
  list(L = L[, .(参照低血压分钟 = sum(dur), 丢失_有观测 = sum(obs_notlow), 丢失_无观测 = sum(unobs)), by = ep_cls],
       gain_obs = gain_obs, gain_unobs = ver_low - sum(Jg[, (t1 - t0) / 60]))
}
T22 <- rbindlist(lapply(CO, function(o) rbindlist(lapply(VERS, function(v) {
  per <- lapply(phases_of(o, v), function(p) lost_one(o, v, p))
  L <- rbindlist(lapply(per, `[[`, "L"))[, lapply(.SD, mean), by = ep_cls, .SDcols = c("参照低血压分钟", "丢失_有观测", "丢失_无观测")]   # 起点平均
  L[, 丢失合计 := 丢失_有观测 + 丢失_无观测]
  tot <- sum(L$丢失合计)
  L <- L[match(EP_LAB, ep_cls)]
  data.table(队列 = o$cohort, 版本 = v, 发作长度 = EP_LAB, 参照低血压分钟 = sprintf("%.0f", L$参照低血压分钟),
             该类被丢失的比例 = sprintf("%.1f%%", 100 * L$丢失合计 / L$参照低血压分钟),
             占全部丢失分钟 = sprintf("%.1f%%", 100 * L$丢失合计 / tot),
             其中_有观测但未低于65 = sprintf("%.1f%%", 100 * L$丢失_有观测 / tot), 其中_版本无观测 = sprintf("%.1f%%", 100 * L$丢失_无观测 / tot),
             全部丢失分钟 = sprintf("%.0f", tot),
             版本多计分钟_有观测 = sprintf("%.0f", mean(vapply(per, `[[`, numeric(1), "gain_obs"))),
             版本多计分钟_参照无观测 = sprintf("%.0f", mean(vapply(per, `[[`, numeric(1), "gain_unobs"))))
}))))
fwrite(T22, file.path(U9_DIR, "U9_T2_lost_minutes.csv"))

# ---------- 3. 误差与手术时长、参照暴露的关系 ----------
tert <- function(x, ids) { o <- order(x, ids); g <- integer(length(x)); g[o] <- ceiling(3 * seq_along(x) / length(x)); factor(c("低", "中", "高")[g], levels = c("低", "中", "高")) }
T23 <- rbindlist(lapply(CO, function(o) rbindlist(lapply(VERS, function(v) {
  r <- rbindlist(lapply(phases_of(o, v), function(p) { z <- xw(o, v, p); e <- z$W - z$X
    dur <- o$win[match(z$ids, LOG_ID)]$win_min; td <- tert(dur, z$ids); tx <- tert(z$X, z$ids)
    data.table(起点 = p, rho_时长 = cor(e, dur, method = "spearman"), rho_绝对误差_时长 = cor(abs(e), dur, method = "spearman"),
               t(setNames(tapply(e, td, mean), paste0("时长", levels(td), "_均值误差"))),
               t(setNames(tapply(abs(e), td, mean), paste0("时长", levels(td), "_平均绝对误差"))),
               t(setNames(tapply(e, tx, mean), paste0("参照暴露", levels(tx), "_均值误差"))),
               t(setNames(tapply(abs(e), tx, mean), paste0("参照暴露", levels(tx), "_平均绝对误差")))) }))
  data.table(队列 = o$cohort, 版本 = v, r[, lapply(.SD, mean), .SDcols = -"起点"])
}))))
fwrite(T23, file.path(U9_DIR, "U9_T2_error_vs_duration_exposure.csv"))
TERT_MED <- rbindlist(lapply(CO, function(o) { z <- xw(o, "D1", 0); dur <- o$win[match(z$ids, LOG_ID)]$win_min
  data.table(队列 = o$cohort, 分组 = c("时长低", "时长中", "时长高", "参照暴露低", "参照暴露中", "参照暴露高"),
             中位数_分钟 = sprintf("%.0f", c(tapply(dur, tert(dur, z$ids), median), tapply(z$X, tert(z$X, z$ids), median)))) }))

# ---------- 4. 协变量条件化的 λc ----------
# U8_results.md 已报告的汇总数字（只读）：起点平均的每 10 分钟 OR 之比；参照的每 10 分钟 OR
u8 <- readLines(file.path(OUT_DIR, "U8_results.md"), encoding = "UTF-8")
rep_ratio <- function(cohort, v) { l <- grep(sprintf("^\\| %s \\| %s（", cohort, v), u8, value = TRUE)[1]
  as.numeric(sub("^([0-9.]+).*", "\\1", trimws(strsplit(l, "\\|")[[1]][4]))) }
rep_ref <- c(MOVER = as.numeric(sub(".*\\| R1 \\| ([0-9.]+) \\|.*", "\\1", grep("^\\| MOVER \\| R1 \\|", u8, value = TRUE)[1])),
             VitalDB = as.numeric(sub(".*\\| R-hi \\| ([0-9.]+) \\|.*", "\\1", grep("^\\| VitalDB \\| R-hi \\|", u8, value = TRUE)[1])))
stopifnot(!anyNA(rep_ref))
# 各起点的 OR 之比（U6_moduleA_assoc.md 第 3 节，3 位小数）
u6 <- readLines(file.path(OUT_DIR, "U6_moduleA_assoc.md"), encoding = "UTF-8")
s3 <- u6[(grep("^## 3\\.", u6) + 1):(grep("^## 4\\.", u6) - 1)]; s3 <- grep("^\\| (MOVER|VitalDB) \\|", s3, value = TRUE)
PH <- rbindlist(lapply(strsplit(s3, "\\|"), function(x) data.table(队列 = trimws(x[2]), 版本 = trimws(x[3]), 起点 = as.integer(trimws(x[4])),
                                                                   ratio = as.numeric(sub(" .*", "", trimws(x[7]))))))
T24 <- rbindlist(lapply(CO, function(o) {
  cv <- o$cov[complete.cases(o$cov)]
  rbindlist(lapply(VERS, function(v) {
    r <- rbindlist(lapply(phases_of(o, v), function(p) { z <- xw(o, v, p); k <- match(cv$LOG_ID, z$ids); k <- k[!is.na(k)]
      Zm <- model.matrix(~ age + asa3 + proc + mis + log_dur, data = cv[match(z$ids[k], LOG_ID)])[, -1, drop = FALSE]
      data.table(起点 = p, n = length(k), lambda_c = lambda_c(z$X[k], z$W[k], Zm),
                 lambda_crude = cov(z$X[k], z$W[k]) / var(z$W[k]), 报告OR之比 = PH[队列 == o$cohort & 版本 == v & 起点 == p]$ratio) }))
    r[, 隐含OR之比 := rep_ref[[o$cohort]]^(lambda_c - 1)]
    rbind(r[, .(队列 = o$cohort, 版本 = v, 起点 = as.character(起点), n, lambda_c, lambda_crude, 隐含OR之比, 报告OR之比)],
          data.table(队列 = o$cohort, 版本 = v, 起点 = "平均", n = r$n[1], lambda_c = mean(r$lambda_c), lambda_crude = mean(r$lambda_crude),
                     隐含OR之比 = rep_ref[[o$cohort]]^(mean(r$lambda_c) - 1), 报告OR之比 = rep_ratio(o$cohort, v)))
  }))
}))
fwrite(T24, file.path(U9_DIR, "U9_T2_lambda_c.csv"))

# ---------- 报告 ----------
mdt <- function(dt) { cols <- names(dt); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                           apply(dt, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fmtdt <- function(d, digs) { d <- copy(d); for (cc in names(digs)) set(d, j = cc, value = f2(d[[cc]], digs[[cc]])); d }
md <- c("# U9 T2：测量误差的来源（v2.1 第一批；事后分析，只用暴露数据与协变量）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9_T2_error_sources.R`；区间由 `U9_moduleA_rebuild.R` 重建（与 U5 已保存结果逐项一致）"), "",
  "**定义**：X = 参照的 MAP<65 累计分钟（MOVER：R1；VitalDB：R-hi），W = 版本的 MAP<65 累计分钟，均在各自观察时间上计算（即模块 A 关联模型所用的暴露）。误差 = W − X。人群为模块 A 构建人群（MOVER 320、VitalDB 745）。「平均」行为各起点结果的算术平均。", "",
  "## 1. 整体平移、比例压缩还是排序变化", "",
  "读法：均值差 ≠ 0 表示整体平移；SD 比 <1 表示版本把暴露的差异压缩（>1 为放大）；Spearman ρ 与 Kendall τ 衡量排序是否保持（越接近 1 越保持）；W 对 X 的最小二乘斜率 = ρ_Pearson × SD 比，截距为 X = 0 时的平均 W。", "",
  mdt(fmtdt(T21, list(均值差 = 2, SD比 = 3, Spearman = 3, Kendall = 3, 截距 = 2, 斜率 = 3))), "",
  "## 2. 丢失分钟按参照发作长度的分解（起点平均）", "",
  "参照中的一次发作 = 首尾相接、都 <65 mmHg 的连续观测区间；长度按参照自身的观测计算。丢失分钟 = 参照为 MAP<65、而版本没有计为 MAP<65 的分钟：「有观测但未低于 65」= 版本在该时段有值但 ≥65；「版本无观测」= 版本在该时段没有值（取样间隔或窗口无效造成）。最后两列为反方向：版本计为 MAP<65 而参照 ≥65（有观测）或参照没有观测的分钟，用于理解净误差。分钟数为全体人群合计（各起点平均）。", "",
  mdt(T22), "",
  "## 3. 误差与手术时长、参照暴露的关系（起点平均）", "",
  "rho = 误差（或绝对误差）与模块 A 窗口长度的 Spearman 相关。三分位按秩分成人数相等的三组（同值按 LOG_ID 顺序）。各组的中位数（分钟）：", "",
  mdt(TERT_MED), "",
  mdt(fmtdt(T23, setNames(as.list(c(3, 3, rep(2, 12))), setdiff(names(T23), c("队列", "版本"))))), "",
  "## 4. 协变量条件化的 λc 与已报告的 OR 之比", "",
  "λc = Cov(rX, rW)/Var(rW)，rX、rW 为 X、W 分别对模块 A 协变量（年龄、ASA 三类、术式组、入路、log 时长）做线性回归的残差；λ_粗 为不条件化的同一比值。人群为协变量完整者。",
  sprintf("「隐含 OR 之比」= OR_参照^(λc − 1)，即经典测量误差下回归校准的近似：β_W ≈ λc·β_X，所以每 10 分钟 OR 之比 ≈ exp((λc − 1)·β_X)。OR_参照取 U8_results.md 的报告值（MOVER %.2f，VitalDB %.2f，2 位小数，因此隐含值只是粗略近似）。「报告 OR 之比」：各起点取自 U6_moduleA_assoc.md 第 3 节，「平均」行取自 U8_results.md（起点平均）。", rep_ref[["MOVER"]], rep_ref[["VitalDB"]]),
  "**这只是近似**：logistic 模型中回归校准只在误差较小、结局不太常见时近似成立，且要求误差与结局无关（非差异性）、λc 对协变量的条件化正确；这一近似是否成立将在后续模拟研究中检验，本表不作推断。", "",
  mdt(fmtdt(T24, list(lambda_c = 3, lambda_crude = 3, 隐含OR之比 = 4, 报告OR之比 = 3))), "",
  "## 5. 说明", "",
  "- 本分析在 U 模块真实结果已知后、根据外部评审新增（deviations.md 2026-10-11），没有使用结局；「报告 OR 之比」只是从已有报告中读取的汇总数字。",
  "- 全部表格的 csv 见 `output_safe/U9_tables/U9_T2_*.csv`。")
writeLines(md, file.path(OUT_DIR, "U9_T2_error_sources.md"))
message("完成：output_safe/U9_T2_error_sources.md")
