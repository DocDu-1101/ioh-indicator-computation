# ============================================================
# T8a（v2.1）MOVER 全库有创队列：用冻结的模块 A 引擎构建 R1、D1–D4（起点同原方案），算版本指标、共同时间指标与按发作长度的丢失分钟
# 构建代码与 U5_moduleA_versions.R 相同（make_versions 等照抄在 U9b_lib.R）；D4 分箱值沿用原方案（U1 分析队列百分位）
# 逐桶计算（可断点续跑），结果存 derived_local/U9b_mover_moduleA/<桶>.rds，合并为 derived_local/U9b_moduleA_mover_full.rds
# 核对：与第一批（U5，320 例）重叠的手术，版本指标与共同时间指标须与 U5 已保存的逐项相同（差 ≤1e-9）
# 输出摘要（只含计数与核对结果）：output_safe/U9_tables/U9b_T8a_mover_moduleA.txt
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("U_moduleA_engine.R"); source("U9_tools.R"); source("U9b_lib.R")
ART <- file.path(LOCAL_DIR, "U9b_mover_art"); MA <- file.path(LOCAL_DIR, "U9b_mover_moduleA"); dir.create(MA, showWarnings = FALSE)
co <- fread(file.path(LOCAL_DIR, "U9b_mover_cohort.csv"), colClasses = list(character = "LOG_ID"))
gridM <- fread(file.path(OUT_DIR, "tables", "U1_map_percentiles.csv"))$全部读数
for (f in sort(list.files(ART, "\\.parquet$", full.names = TRUE))) {
  outb <- file.path(MA, sub("\\.parquet$", ".rds", basename(f))); if (file.exists(outb)) next
  art <- as.data.table(read_parquet(f))[LOG_ID %in% co$LOG_ID]
  if (!nrow(art)) { saveRDS(NULL, outb); next }
  artM <- dedupe_readings(art[, .(LOG_ID, t, map, is_map)])
  winM <- artM[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]
  artM <- artM[LOG_ID %in% winM$LOG_ID]
  VM <- make_versions(artM, winM)
  VM$D4 <- lapply(VM$D3, function(x) copy(x)[, map := bin_nearest(map, gridM)][])
  met <- metrics_all(VM, winM); com <- common_all(VM, "R1", winM); lo <- lost_all(VM, "R1")
  winM[, win_min := (we - ws) / 60]
  saveRDS(list(metrics = met, common = com, win = winM, L = lo$L, G = lo$G), outb)
  rm(art, artM, VM, met, com, lo); invisible(gc())
  message(format(Sys.time(), "%H:%M:%S"), " ", basename(f), " 完成（", nrow(winM), " 例）")
}
parts <- Filter(Negate(is.null), lapply(sort(list.files(MA, "\\.rds$", full.names = TRUE)), readRDS))
R <- list(metrics = rbindlist(lapply(parts, `[[`, "metrics")), common = rbindlist(lapply(parts, `[[`, "common")), win = rbindlist(lapply(parts, `[[`, "win")),
          L = rbindlist(lapply(parts, `[[`, "L")), G = rbindlist(lapply(parts, `[[`, "G")), ref = "R1", grid = gridM)
saveRDS(R, file.path(LOCAL_DIR, "U9b_moduleA_mover_full.rds"), compress = FALSE)
# 与第一批（U5）重叠部分的核对
old <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))
ov <- intersect(old$win$LOG_ID, R$win$LOG_ID)
ok_met <- same_table(R$metrics[LOG_ID %in% ov], old$metrics[LOG_ID %in% ov], c("LOG_ID", "version", "phase"))
ok_com <- same_table(R$common[LOG_ID %in% ov], old$common[LOG_ID %in% ov], c("LOG_ID", "version", "phase"))
ok_win <- same_table(R$win[LOG_ID %in% ov], old$win[LOG_ID %in% ov], "LOG_ID")
writeLines(c(sprintf("MOVER 全库模块 A 构建    %s", format(Sys.time(), "%Y-%m-%d %H:%M")),
             sprintf("队列 %d 台；可定义模块 A 窗口 %d 台", nrow(co), nrow(R$win)),
             sprintf("与第一批 320 例重叠 %d 例：版本指标 %s；共同时间指标 %s；窗口 %s（与 U5 逐项比较，差 ≤1e-9）", length(ov),
                     if (ok_met) "一致" else "不一致", if (ok_com) "一致" else "不一致", if (ok_win) "一致" else "不一致")),
           file.path(U9_DIR, "U9b_T8a_mover_moduleA.txt"))
if (!(ok_met && ok_com && ok_win)) stop("与第一批重叠部分不一致")
message("完成")
