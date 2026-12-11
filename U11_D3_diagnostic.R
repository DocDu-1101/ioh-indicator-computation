# ============================================================
# U11 第 7 项：只用暴露数据的诊断（2026-10-12，方案 v2 登记之前；不读取任何结局）
# 人群：模块 E 的分析人群（A-MOVER 协变量完整 320；A-VitalDB 协变量完整 738）
# 按版本（参照 = MOVER R1 / VitalDB R-hi；D1–D4；另列 VitalDB R1）报告：
#   (a) 暴露（MAP < 65 累计分钟）落在 0、(0, 5]、(5, 10]、(10, 15]、> 15 分钟的人数与比例，按起点平均（各起点分别计数后取平均）；
#   (b) 暴露落在样条节点 1.00 与 15.00 之间（含端点）的人数（起点平均与各起点的范围）。
# 小格子：任何一个起点的计数 < 11（或其余人数 < 11）即整格显示「<11」，两个队列相同（UPGRADE_RULES）；(a) 表中一行只隐藏一格时另隐藏一个相邻区间（互补隐藏，兼顾 U10 已公布的累计人数）
# 输出：output_safe/U11_D3_diagnostic.md
# ============================================================
source("config.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R")
pop <- function(cohort) {
  if (cohort == "MOVER") {
    met <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))$metrics; ref <- "R1"
    cols <- c("LOG_ID", "age", "asa", "proc_group", "mis", "case_min"); assert_no_outcome(cols, OUTCOME_COLS_ANALYSIS)
    a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = cols, colClasses = list(character = "LOG_ID"))
    a <- a[complete.cases(a[, .(age, asa, proc_group, mis, case_min)]), .(LOG_ID)]
  } else {
    met <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))$metrics; ref <- "Rhi"
    ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
    cols <- c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb"); assert_no_outcome(cols, OUTCOME_FIELDS_VITAL)
    v <- merge(vitaldb_covariates(fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = cols, na.strings = NA_STRINGS)[caseid %in% ids$caseid]), ids[, .(caseid, grp)], by = "caseid")
    a <- v[complete.cases(v[, .(age_num, asa3, grp, mis, log_dur)]), .(LOG_ID = as.character(caseid))]
  }
  a <- a[LOG_ID %in% met$LOG_ID]                                              # 限定到模块 A 人群（再按协变量完整筛选）
  m <- met[LOG_ID %in% a$LOG_ID]
  m[, 版本 := fifelse(version == ref, "参照", version)]
  m <- m[版本 == "参照" & phase == 0 | 版本 != "参照"]                     # 参照只用起点 0（同模块 A / E）
  list(m = m, n = nrow(a))
}
BINS <- c("0", "(0, 5]", "(5, 10]", "(10, 15]", "> 15")
bin_of <- function(x) fcase(x <= 0, BINS[1], x <= 5, BINS[2], x <= 10, BINS[3], x <= 15, BINS[4], default = BINS[5])
cell <- function(k, n) { if (any(k < MIN_CELL | n - k < MIN_CELL)) "<11" else sprintf("%.0f（%.1f%%）", mean(k), 100 * mean(k / n)) }
cell_range <- function(k, n) { if (any(k < MIN_CELL | n - k < MIN_CELL)) "<11" else if (length(k) == 1) sprintf("%d", k) else sprintf("%d–%d", min(k), max(k)) }
ORD <- c("参照", "D1", "D2", "D3", "D4", "R1")
TABS <- list(); KN <- list(); NS <- c()
for (co in c("MOVER", "VitalDB")) { P <- pop(co); m <- P$m; n <- P$n; NS[co] <- n
  stopifnot(n == c(MOVER = 320, VitalDB = 738)[[co]], m[, .N, by = .(版本, phase)]$N == n)                                # 每个版本、起点都覆盖全部患者
  m[, bin := factor(bin_of(min_below), levels = BINS)]
  cnt <- m[, .(k = .N), by = .(版本, phase, bin)]
  full <- CJ(版本 = unique(m$版本), bin = factor(BINS, levels = BINS))
  full <- merge(unique(m[, .(版本, phase)]), full, by = "版本", allow.cartesian = TRUE)
  cnt <- merge(full, cnt, by = c("版本", "phase", "bin"), all.x = TRUE); cnt[is.na(k), k := 0L]
  T <- cnt[, .(格 = cell(k, n), km = mean(k)), by = .(版本, bin)]
  # 互补隐藏：一行（各区间之和 = n）中只有一格被隐藏时，可由 n 减其余格反推，所以再隐藏一个相邻区间（两侧都有时取人数较少者）。
  # 取相邻区间而不是任意一格，是因为 U10 已公布累计人数（≤ 0、≤ 5、≤ 10、≤ 15 分钟），隐藏相邻区间后用累计数也只能得到两格之和
  T <- T[order(版本, bin)]
  T[, 格 := { g <- 格; h <- which(g == "<11"); if (length(h) == 1) { nb <- intersect(c(h - 1, h + 1), seq_along(g)); j <- nb[which.min(km[nb])]; g[j] <- "隐藏（互补）" }; g }, by = 版本]
  T[, km := NULL]
  T <- dcast(T, 版本 ~ bin, value.var = "格"); T[, 起点数 := m[, uniqueN(phase), by = 版本][match(T$版本, 版本)]$V1]
  T <- T[order(match(版本, ORD))]; setcolorder(T, c("版本", "起点数", BINS))
  TABS[[co]] <- T
  kn <- m[, .(k = sum(min_below >= 1 & min_below <= 15)), by = .(版本, phase)]
  KN[[co]] <- kn[, .(起点数 = .N, 起点平均人数 = if (any(k < MIN_CELL | n - k < MIN_CELL)) "<11" else sprintf("%.0f（%.1f%%）", mean(k), 100 * mean(k) / n),
                    各起点范围 = cell_range(k, n)), by = 版本][order(match(版本, ORD))]
}
md <- c("# U11 只用暴露数据的诊断：低暴露区的人数（不读取任何结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U11_D3_diagnostic.R`"), "",
  sprintf("人群为模块 E 的分析人群：A-MOVER %d 人、A-VitalDB %d 人（协变量完整）。暴露 = 各版本的 MAP < 65 mmHg 累计分钟。参照只有起点 0，其他版本的起点数见表；每格先在各起点分别计数，再取平均人数与平均比例。任何一个起点的计数 < 11（或其余人数 < 11）时整格显示「<11」；同一行只有一格被隐藏时，再隐藏一个相邻区间（「隐藏（互补）」），防止用总人数相减反推。", NS[["MOVER"]], NS[["VitalDB"]]), "",
  "## (a) 暴露区间的人数（比例）", "")
for (co in names(TABS)) md <- c(md, paste0("### A-", co, "（", NS[[co]], " 人）"), "", mdt(TABS[[co]]), "")
md <- c(md, "## (b) 暴露落在样条节点 1.00 与 15.00 分钟之间（含端点）的人数", "")
for (co in names(KN)) md <- c(md, paste0("### A-", co), "", mdt(KN[[co]]), "")
md <- c(md, "读法：样条在第一个节点（1.00）以下为线性段，1.00–15.00 之间是第一个三次段；r = 5、10、15 都位于这一段，r 附近的人数越少，c 对 r 的对比越依赖样条的外推形状。")
writeLines(md, file.path(OUT_DIR, "U11_D3_diagnostic.md")); message("完成：output_safe/U11_D3_diagnostic.md")
