# ============================================================
# C0b 提取（2026-10-21；不含结局；写法同 R/UC0_extract.R，人群改为 R/UC0b_lib.R::uc0b_candidates）：只读原始流程表，输出到 derived_local（行级，只留本机）
#   血压行：确认人群候选（R/UC0_lib.R::uc0_candidates）与 R0 候选队列（cohort_candidates.csv，823 台，用于逐台核对）的
#     FLO_DISPLAY_NAME 含 MAP 或 BP 的记录（03 第 68 行的筛选，原样，区分大小写），字段同 03（LOG_ID、FLO_DISPLAY_NAME、RECORD_TYPE、RECORDED_TIME、MEAS_VALUE）
#     → derived_local/uc0_bp_parts/<文件>.parquet
#   急诊科生命体征：确认人群候选中 FLO_NAME 或 FLO_DISPLAY_NAME 整词含 ED Vitals／ED Tech Vitals 的记录（LOG_ID、RECORDED_TIME；供 N2 的 D1 定义）
#     → derived_local/uc0_ed_parts/<文件>.parquet
# 每个文件一个结果，已完成的文件跳过（可续跑）；每个文件出错时原地重试，最多 3 次；完成标记 derived_local/uc0b_extract_done_1.flag
# 运行：powershell -File U13_chunk_run.ps1 -Script R/UC0b_extract.R -FromVar UC0BX_A -ToVar UC0BX_B -First 1 -Last 1 -Size 1 -PartPattern derived_local\uc0b_extract_done_{0}.flag -TimeoutSec 5400
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/UC0_lib.R"); source("R/UC0b_lib.R")
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
t0 <- Sys.time(); say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
r0 <- pop_R0(FALSE)
cand_r0 <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
r0_mrns <- unique(cand_r0[LOG_ID %in% r0$LOG_ID]$MRN); stopifnot(length(r0_mrns) == 730)
cc <- uc0b_candidates(r0_mrns)
fwrite(cc$d[, .(LOG_ID, MRN)], file.path(LOCAL_DIR, "uc0b_candidate_ids.csv"))
ids_c0 <- cc$d$LOG_ID; ids_all <- union(ids_c0, cand_r0$LOG_ID)
FLOW <- file.path(DATA_DIR, "MOVER", "extracted", "Epic_flowsheets_cleaned")
fsl <- list.files(FLOW, "\\.csv$", full.names = TRUE); fsl <- fsl[order(file.size(fsl))]
hdr <- vapply(fsl, function(f) readLines(f, n = 1, warn = FALSE), "")
stopifnot(length(fsl) == 19, all(gsub("\"", "", hdr) == ",LOG_ID,MRN,FLO_NAME,FLO_DISPLAY_NAME,RECORD_TYPE,RECORDED_TIME,MEAS_VALUE,UNITS"))
types <- arrow::schema(LOG_ID = utf8(), MRN = utf8(), FLO_NAME = utf8(), FLO_DISPLAY_NAME = utf8(), RECORD_TYPE = utf8(), RECORDED_TIME = utf8(), MEAS_VALUE = utf8(), UNITS = utf8())
RE_ED <- "(?i)\\bED (TECH )?VITALS\\b"
dir_bp <- file.path(LOCAL_DIR, "uc0b_bp_parts"); dir_ed <- file.path(LOCAL_DIR, "uc0b_ed_parts")
dir.create(dir_bp, showWarnings = FALSE); dir.create(dir_ed, showWarnings = FALSE)
wp <- function(x, f) { tmp <- paste0(f, ".tmp"); write_parquet(as.data.frame(x), tmp); file.rename(tmp, f) }
for (i in seq_along(fsl)) {
  nm <- tools::file_path_sans_ext(basename(fsl[i])); fb <- file.path(dir_bp, paste0(nm, ".parquet")); fe <- file.path(dir_ed, paste0(nm, ".parquet"))
  if (file.exists(fb) && file.exists(fe)) { say(sprintf("流程表 %d/%d：%s 已完成，跳过", i, length(fsl), nm)); next }
  say(sprintf("流程表 %d/%d：%s（%.1f GB）", i, length(fsl), nm, file.size(fsl[i]) / 1024^3))
  ok <- FALSE
  for (a in 1:3) {
    r <- tryCatch({
      ds <- open_dataset(fsl[i], format = "csv", read_options = csv_read_options(block_size = 4L * 1024L * 1024L, skip_rows = 1L,
                        column_names = c("V1", "LOG_ID", "MRN", "FLO_NAME", "FLO_DISPLAY_NAME", "RECORD_TYPE", "RECORDED_TIME", "MEAS_VALUE", "UNITS")), convert_options = csv_convert_options(col_types = types))
      x <- ds |> filter(LOG_ID %in% ids_all, grepl("MAP|BP", FLO_DISPLAY_NAME) | (LOG_ID %in% ids_c0 & (grepl(RE_ED, FLO_NAME) | grepl(RE_ED, FLO_DISPLAY_NAME)))) |>
        select(LOG_ID, FLO_NAME, FLO_DISPLAY_NAME, RECORD_TYPE, RECORDED_TIME, MEAS_VALUE) |> collect() |> as.data.table()
      x[, ed := LOG_ID %in% ids_c0 & (grepl("\\bED (TECH )?VITALS\\b", toupper(FLO_NAME), perl = TRUE) | grepl("\\bED (TECH )?VITALS\\b", toupper(FLO_DISPLAY_NAME), perl = TRUE))]
      list(bp = x[grepl("MAP|BP", FLO_DISPLAY_NAME), .(LOG_ID, FLO_DISPLAY_NAME, RECORD_TYPE, RECORDED_TIME, MEAS_VALUE)], ed = unique(x[ed == TRUE, .(LOG_ID, RECORDED_TIME)])) },
      error = function(e) { say("  出错（第 ", a, " 次）：", conditionMessage(e)); NULL })
    if (!is.null(r)) { wp(r$bp, fb); wp(r$ed, fe); say(sprintf("  血压行 %s，急诊科记录 %s", format(nrow(r$bp), big.mark = ","), format(nrow(r$ed), big.mark = ","))); ok <- TRUE; break }
    invisible(gc()); Sys.sleep(5)
  }
  if (!ok) stop("流程表文件 ", nm, "：3 次都失败")
  rm(r); invisible(gc())
}
writeLines(c("# C0b 提取（只读原始流程表；行级结果只留在 derived_local）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/UC0b_extract.R`　　本次用时 ", sprintf("%.1f", as.numeric(difftime(Sys.time(), t0, units = "mins"))), " 分钟（已完成的文件跳过）"), "",
  paste0("- 扩大确认人群候选 ", fmt_n(length(ids_c0)), " 台；R0 候选队列 ", fmt_n(nrow(cand_r0)), " 台（逐台核对用）；流程表 19 个文件，每个文件一个结果（uc0b_bp_parts、uc0b_ed_parts）")),
  file.path(OUT_DIR, "UC0b_extract.md"), useBytes = TRUE)
writeLines("done", file.path(LOCAL_DIR, "uc0b_extract_done_1.flag"))
say("完成")
