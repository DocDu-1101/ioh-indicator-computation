# ============================================================
# 方案 v2 草稿模块 F：生成机制的成分（只用暴露数据）——P1–P4 中各成分与总分钟数的 Spearman 相关和分布摘要
# 成分（由参照版本区间计算）：总分钟数（MAP<65）、超过 15 分钟的部分、log(1 + 分钟)、AUC65、短于 3 分钟发作的分钟数、
#   ≥10 分钟发作的分钟数、监测开始后前 30 分钟内的分钟数（监测开始 = 模块 A 窗口起点，即首个有效有创读数）
# P1 = A-MOVER（320）、P2 = A-VitalDB（协变量完整 738）：参照区间取自 U9_moduleA_rebuild.R 已核对的区间
# P3 = T8a MOVER 全库分析人群（8,292）、P4 = T8a VitalDB（3,325）：参照区间按 T8a 的代码逐批重建（MOVER R1；VitalDB R-hi），
#   重建后总分钟数须与 T8a 已保存的参照指标逐例一致；成分存本地供以后的模拟使用（derived_local/ 与 vitaldb_local/）
# 输出：output_safe/U10_T5_components.md（只含相关系数与分布摘要；MOVER 的比例在分子或补数 <11 时隐藏）
# ============================================================
source("config.R"); need_pkgs("arrow"); suppressPackageStartupMessages(library(arrow))
source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R")
source("U9b_lib_analysis.R")
CP <- list()
# P1、P2
for (pc in c("P1", "P2")) { P <- load_P(pc)
  ref <- if (pc == "P1") "R1" else "Rhi"
  met <- readRDS(file.path(if (pc == "P1") LOCAL_DIR else "vitaldb_local", if (pc == "P1") "U5_moduleA_mover.rds" else "U5_moduleA_vitaldb.rds"))$metrics[version == ref & phase == 0]
  stopifnot(same_num(P$d$total, met[match(P$d$LOG_ID, LOG_ID)]$min_below, 1e-9))     # 成分的总分钟数 = 模块 A 参照指标
  CP[[pc]] <- P$d[, .(LOG_ID, total, excess15, log1p, auc, short, long, early)]; message(format(Sys.time(), "%H:%M:%S"), " ", pc, " 完成") }
# P3：MOVER 全库，逐桶重建 R1 区间
CM <- load_full("MOVER"); idsM <- CM$ids; message(format(Sys.time(), "%H:%M:%S"), " 载入 MOVER 全库"); kb <- 0
outP3 <- list()
for (f in sort(list.files(file.path(LOCAL_DIR, "U9b_mover_art"), "\\.parquet$", full.names = TRUE))) {
  art <- as.data.table(read_parquet(f))[LOG_ID %in% idsM]; if (!nrow(art)) next
  artM <- dedupe_readings(art[, .(LOG_ID, t, map, is_map)])
  winM <- artM[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]; artM <- artM[LOG_ID %in% winM$LOG_ID]
  R1 <- readings_to_iv(artM, winM, carry = 2 * 60)
  outP3[[length(outP3) + 1]] <- components_from_iv(R1, winM); kb <- kb + 1; if (kb %% 32 == 0) message(format(Sys.time(), "%H:%M:%S"), " P3 桶 ", kb)
}
P3 <- rbindlist(outP3); stopifnot(nrow(P3) == length(idsM))
stopifnot(same_num(P3$total, CM$metrics[version == "R1" & phase == 0][match(P3$LOG_ID, LOG_ID)]$min_below, 1e-9))
saveRDS(P3, file.path(LOCAL_DIR, "U10_T5_components_P3.rds"))
CP$P3 <- P3[, .(LOG_ID, total, excess15, log1p, auc, short, long, early)]
# P4：VitalDB 全库，分批重建 R-hi 区间（原始约 2 秒读数，延续 ≤10 秒，同 U5 / T8a）
CV <- load_full("VitalDB"); idsV <- as.integer(CV$ids)
rd <- as.data.table(read_parquet(file.path("vitaldb_local", "U9b_bp_readings_full.parquet")))[src == "art" & caseid %in% idsV & val >= 20 & val <= 200]
an <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "anestart", "aneend"))[caseid %in% idsV, .(caseid, a0 = as.numeric(anestart), a1 = as.numeric(aneend))]
outP4 <- list()
for (bi in split(idsV, ceiling(seq_along(idsV) / 300))) {
  artV <- merge(rd[caseid %in% bi], an, by = "caseid")[sec >= a0 & sec <= a1][, .(LOG_ID = as.character(caseid), t = sec, map = as.numeric(val))]
  winV <- artV[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]; artV <- artV[LOG_ID %in% winV$LOG_ID]
  RHI <- readings_to_iv(artV, winV, carry = 10)
  outP4[[length(outP4) + 1]] <- components_from_iv(RHI, winV); rm(artV, RHI); invisible(gc()); message(format(Sys.time(), "%H:%M:%S"), " P4 批 ", length(outP4))
}
rm(rd); P4 <- rbindlist(outP4); stopifnot(nrow(P4) == length(idsV))
stopifnot(same_num(P4$total, CV$metrics[version == "Rhi" & phase == 0][match(P4$LOG_ID, LOG_ID)]$min_below, 1e-9))
saveRDS(P4, file.path("vitaldb_local", "U10_T5_components_P4.rds"))
CP$P4 <- P4[, .(LOG_ID, total, excess15, log1p, auc, short, long, early)]
# 报告
LAB <- c(total = "总分钟数（MAP<65）", excess15 = "超过 15 分钟的部分", log1p = "log(1 + 分钟)", auc = "AUC65（mmHg·min）",
         short = "短于 3 分钟发作的分钟数", long = "≥10 分钟发作的分钟数", early = "监测开始后前 30 分钟内的分钟数")
NAMES <- c(P1 = "P1 A-MOVER", P2 = "P2 A-VitalDB", P3 = "P3 MOVER 全库", P4 = "P4 VitalDB 全库")
q <- function(x, d = 1) { s <- quantile(x, c(.25, .5, .75, .9)); sprintf(paste0("%.", d, "f（%.", d, "f–%.", d, "f）；P90 %.", d, "f"), s[2], s[1], s[3], s[4]) }
TAB <- rbindlist(lapply(names(CP), function(pc) { d <- CP[[pc]]; mv <- pc %in% c("P1", "P3")
  rbindlist(lapply(names(LAB), function(k) data.table(人群 = NAMES[[pc]], 例数 = format(nrow(d), big.mark = ","), 成分 = LAB[[k]],
    与总分钟数的Spearman = if (k == "total") "1" else sprintf("%.3f", cor(d[[k]], d$total, method = "spearman")),
    中位数_IQR_P90 = q(d[[k]], if (k %in% c("log1p")) 2 else 1), 为0的比例 = pct_safe(sum(d[[k]] == 0), nrow(d), mv)))) }))
fwrite(TAB, file.path(U9_DIR, "U10_T5_components.csv"))
md <- c("# U10 模块 F：生成机制的成分（只用暴露数据）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U10_T5_components.R`（成分定义在 `U10_T5_lib.R`）"), "",
  "成分由参照版本（MOVER R1；VitalDB R-hi）的区间计算：发作 = 首尾相接、都 <65 mmHg 的连续观测区间（同 T2）；监测开始 = 模块 A 窗口起点（首个有效有创读数）。各人群的总分钟数与模块 A / T8a 已保存的参照指标逐例一致（脚本中断言）。", "",
  "P1 = A-MOVER（320）；P2 = A-VitalDB（协变量完整 738）；P3 = T8a MOVER 全库分析人群；P4 = T8a VitalDB 全库。MOVER 的比例在分子或补数 <11 时隐藏。", "",
  mdt(TAB), "",
  "读法：与总分钟数的相关越低，该机制下「总分钟数」越不能代表真正有害的部分；方案草稿预期短于 3 分钟的发作（M5）与早期低血压（M7）的相关最低，可能需要很大的 β 才能使参照工作模型的 OR 达到 1.10（β 上限：成分自身每单位 OR ≤ 3.0）。")
writeLines(md, file.path(OUT_DIR, "U10_T5_components.md")); message("完成：output_safe/U10_T5_components.md")
