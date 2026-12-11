# ============================================================
# U12 第 9、10 项：按肿瘤类型的构成表与测量误差（方案 v2 第 3 稿 §2c.1、§2c.3；只用协变量与血压数据，不读取任何结局）
# 9. 构成：MOVER R0 队列（730）与 VitalDB 主要人群（1,326）；模块 A 人群（A-MOVER 320；A-VitalDB 745）
# 10. 模块 A 人群中按肿瘤类型的测量误差（定义同 U5_moduleA_measurement.R：误差 = 版本 − 参照，只在两者共同观测的时间上计算；
#     MOVER 参照 R1，VitalDB 参照 R-hi）：D1–D4 的平均有符号误差、平均绝对误差、≥15 分钟错分比例，各起点分别计算后取平均
#     MOVER 中人数 < 30 的组不单列（合并为「其他」；合并后仍 < 30 则不报告）；两个队列的计数 < 11（含分子或补数）均隐藏，并做互补隐藏
# 输出：output_safe/U12_measurement_by_tumour.md（含构成表）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9_tools.R"); source("U9b_lib.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
LV <- c("结直肠", "胃", "食管", "胰腺", "肝胆")
# ---------- 构成 ----------
R0 <- pop_R0(); VD <- pop_VDB()
grpA_M <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "proc_group"), colClasses = list(character = "LOG_ID"))
UM <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds")); UV <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))
AM <- data.table(LOG_ID = unique(UM$metrics$LOG_ID))[grpA_M, on = "LOG_ID", nomatch = NULL][, .(LOG_ID, grp = proc_group)]
idsV <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
AV <- data.table(LOG_ID = unique(UV$metrics$LOG_ID))[idsV[, .(LOG_ID = as.character(caseid), grp)], on = "LOG_ID", nomatch = NULL]
stopifnot(nrow(AM) == 320, nrow(AV) == 745, nrow(R0) == 730)
# 计数 < 11 的格隐藏；只隐藏一格时再隐藏人数最少的另一格（各组之和 = 总人数，可相减反推）
comp_tab <- function(g, n) { t <- data.table(grp = factor(g, levels = LV))[, .N, by = grp][order(grp)]
  t[, show := N >= MIN_CELL & n - N >= MIN_CELL]
  if (sum(!t$show) == 1) t[which(t$show)[which.min(t[show == TRUE]$N)], show := FALSE]
  t[, .(肿瘤类型 = as.character(grp), 人数 = ifelse(show, format(N, big.mark = ","), ifelse(N < MIN_CELL, "<11", "隐藏（互补）")),
        百分比 = ifelse(show, sprintf("%.1f%%", 100 * N / n), "—"))] }
CT <- list(`MOVER R0 队列` = comp_tab(R0$proc, 730), `VitalDB 主要人群` = comp_tab(VD$proc, nrow(VD)),
           `A-MOVER` = comp_tab(AM$grp, 320), `A-VitalDB` = comp_tab(AV$grp, 745))
NN <- c(`MOVER R0 队列` = 730, `VitalDB 主要人群` = nrow(VD), `A-MOVER` = 320, `A-VitalDB` = 745)

# ---------- 测量误差 ----------
VERS <- c("D1", "D2", "D3", "D4")
meas <- function(U, G, cohort) {
  cm <- merge(U$common[version %in% VERS], G, by = "LOG_ID")
  ng <- G[, .N, by = grp]
  small <- if (cohort == "MOVER") ng[N < 30]$grp else character()
  cm[, g2 := fifelse(grp %in% small, "其他（<30 例的组合并）", grp)]
  per <- cm[, .(n = .N, se = mean(min_below_ver - min_below_ref), mae = mean(abs(min_below_ver - min_below_ref)),
                k = sum((min_below_ref >= 15) != (min_below_ver >= 15))), by = .(g2, version, phase)]
  all <- cm[, .(n = .N, se = mean(min_below_ver - min_below_ref), mae = mean(abs(min_below_ver - min_below_ref)),
                k = sum((min_below_ref >= 15) != (min_below_ver >= 15))), by = .(version, phase)][, g2 := "全部"]
  per <- rbind(per, all)
  out <- per[, .(人数 = n[1], 起点数 = .N, 平均有符号误差 = mean(se), 平均绝对误差 = mean(mae),
                 错分 = if (any(k < MIN_CELL | n - k < MIN_CELL)) "<11（隐藏）" else sprintf("%.1f%%", 100 * mean(k / n))), by = .(g2, version)]
  out <- out[!(g2 != "全部" & 人数 < 30)]                                     # 合并后仍 < 30 的不报告
  # 互补隐藏：同一版本中各组的错分可由「全部」减其余组反推，所以只有一组被隐藏时，再隐藏人数最少的另一组
  out[g2 != "全部", 错分 := { e <- 错分; h <- grepl("^<11", e); if (sum(h) == 1 && sum(!h) >= 1) { j <- which(!h)[which.min(人数[!h])]; e[j] <- "隐藏（互补）" }; e }, by = version]
  out[, 队列 := cohort][]
}
ME <- rbind(meas(UM, AM, "A-MOVER"), meas(UV, AV, "A-VitalDB"))
smallM <- AM[, .N, by = grp][N < 30]
f2 <- function(x) formatC(x, format = "f", digits = 2)
md <- c("# U12 按肿瘤类型的构成与测量误差（只用协变量与血压数据，不读取任何结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U12_composition_measurement.R`"), "",
  "计数 < 11 的格（两个队列都）显示为「<11」；一列只有一格被隐藏时，再隐藏同列人数最少的另一格（「隐藏（互补）」），防止用总人数相减反推。", "",
  "## 1. 构成（第 9 项；不含结局）", "")
for (nm in names(CT)) md <- c(md, sprintf("### %s（%s 人）", nm, format(NN[[nm]], big.mark = ",")), "", mdt(CT[[nm]]), "")
md <- c(md, "VitalDB 主要人群为主分析参照人群（1,363 例）中协变量与暴露完整者，与 R0 型全模型的分析人群相同；方案 §2c.1 中 668 / 557 / 138 是 1,363 例的构成。", "",
  "## 2. 模块 A 人群中按肿瘤类型的测量误差（第 10 项）", "",
  "定义同 U5：误差 = 版本 − 参照（MAP<65 累计分钟），只在两者共同观测的时间上计算；MOVER 参照 R1，VitalDB 参照 R-hi。每个起点分别计算后取平均（D1 3 个起点，D2–D4 5 个起点）。错分 = 参照与版本在「≥ 15 分钟」上的归类不同的比例；任何一个起点的错分人数或其余人数 < 11 时隐藏。",
  # 只写组名，不写这些小组的人数（人数可能 < 11，且可与构成表相互反推）
  sprintf("MOVER 中人数 < 30 的组（%s）不单列：合并为「其他」%s。", if (nrow(smallM)) paste(smallM$grp, collapse = "、") else "无",
          if (nrow(smallM)) { if (sum(smallM$N) < 30) "后仍不足 30 例，也不报告" else "后报告" } else ""), "")
for (co in c("A-MOVER", "A-VitalDB")) { x <- ME[队列 == co]
  x[, g2 := factor(g2, levels = c("全部", LV, "其他（<30 例的组合并）"))]; x <- x[order(version, g2)]
  md <- c(md, paste0("### ", co), "", mdt(x[, .(版本 = version, 肿瘤类型 = as.character(g2), 人数 = ifelse(人数 < MIN_CELL, "<11", 人数), 平均有符号误差_分钟 = f2(平均有符号误差),
                                                 平均绝对误差_分钟 = f2(平均绝对误差), 错分比例_15分钟 = 错分)]), "") }
writeLines(md, file.path(OUT_DIR, "U12_measurement_by_tumour.md")); message("完成：output_safe/U12_measurement_by_tumour.md")
