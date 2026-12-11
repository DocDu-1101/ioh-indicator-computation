# ============================================================
# U24b 提取（2026-10-20；探索性分析第 1 节「数据构建」，不用结局）：只读原始表，输出到 derived_local（行级，只留本机）
#   (a) 流程表（19 个文件逐个流式读入，每个文件出错时原地重试，最多 3 次）：
#       R0 队列 730 台的 QBL、尿量（Urine Output）、补液量（Volume）、输血（Blood Administration）记录 → u24b_flow_io_r0.parquet
#       确认人群（R/U24b_lib.R::confirm_cohort）只保存每台手术的标记：进手术室前 24 小时内有急诊科生命体征（N2 的 D1）、
#       手术室内有任何 MAP、有动脉 MAP（只判断有无，不保存任何血压数值，不计算暴露）→ u24b_confirm_flags.parquet、u24b_confirm_ids.parquet
#   (b) 用药表：R0 队列 MRN 的血制品记录（药名规则同 N1：RED BLOOD CELL、RBC、FRESH FROZEN PLASMA、FFP、PLATELET、CRYOPRECIPITATE、WHOLE BLOOD、PACKED RED；排除含 LYTE 的液体）
#       → u24b_meds_blood_r0.parquet
# 报告 output_safe/U24b_extract.md 只有行数；完成标记 derived_local/u24b_extract_done_1.flag
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
t0 <- Sys.time(); say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
d <- pop_R0(FALSE)
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")[LOG_ID %in% d$LOG_ID]
cf <- confirm_cohort(unique(cand$MRN)); stopifnot(!any(cf$MRN %in% cand$MRN))
ids_r0 <- d$LOG_ID; ids_cf <- cf$LOG_ID
winC <- cf[, .(LOG_ID, in_or, out_or)]; setkey(winC, LOG_ID)
RE_IO <- "(?i)(^QBL|URINE OUTPUT|^VOLUME$)"; RE_BA <- "(?i)BLOOD ADMINISTRATION"; RE_ED <- "(?i)\\bED (TECH )?VITALS\\b"; RE_MAP <- "(?i)\\bMAP\\b"
FLOW <- file.path(DATA_DIR, "MOVER", "extracted", "Epic_flowsheets_cleaned")
fsl <- list.files(FLOW, "\\.csv$", full.names = TRUE); fsl <- fsl[order(file.size(fsl))]
hdr <- vapply(fsl, function(f) readLines(f, n = 1, warn = FALSE), "")
stopifnot(length(fsl) == 19, all(gsub("\"", "", hdr) == ",LOG_ID,MRN,FLO_NAME,FLO_DISPLAY_NAME,RECORD_TYPE,RECORDED_TIME,MEAS_VALUE,UNITS"))
types <- arrow::schema(LOG_ID = utf8(), MRN = utf8(), FLO_NAME = utf8(), FLO_DISPLAY_NAME = utf8(), RECORD_TYPE = utf8(), RECORDED_TIME = utf8(), MEAS_VALUE = utf8(), UNITS = utf8())
retry3 <- function(f, what) { for (a in 1:3) { r <- tryCatch(f(), error = function(e) { say(what, " 出错（第 ", a, " 次）：", conditionMessage(e)); NULL }); if (!is.null(r)) return(r); invisible(gc()); Sys.sleep(5) }
  stop(what, "：3 次都失败") }
batch_fun <- function(b) {
  b <- as.data.table(as.data.frame(b))
  io <- b[LOG_ID %in% ids_r0]
  c0 <- b[LOG_ID %in% ids_cf]
  flags <- if (nrow(c0)) {
    c0[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]; c0 <- winC[c0[!is.na(t)], on = "LOG_ID", nomatch = NULL]
    c0[, `:=`(ed = grepl("\\bED (TECH )?VITALS\\b", toupper(FLO_NAME), perl = TRUE) | grepl("\\bED (TECH )?VITALS\\b", toupper(FLO_DISPLAY_NAME), perl = TRUE))]
    rbind(c0[ed == TRUE & t >= in_or - 86400 & t < in_or, .(LOG_ID, flag = "ed24")],
          c0[ed == FALSE & grepl("\\bMAP\\b", toupper(FLO_DISPLAY_NAME), perl = TRUE) & !is.na(out_or) & t >= in_or & t <= out_or,
             .(LOG_ID, flag = fifelse(grepl("ART|A-LINE", toupper(FLO_DISPLAY_NAME)), "map_art", "map_cuff"))])[, unique(.SD)]
  } else data.table(LOG_ID = character(), flag = character())
  list(io = io, flags = flags) }
IO <- list(); FL <- list()
for (i in seq_along(fsl)) {
  say(sprintf("流程表 %d/%d：%s", i, length(fsl), basename(fsl[i])))
  r <- retry3(function() {
    ds <- open_dataset(fsl[i], format = "csv", read_options = csv_read_options(block_size = 4L * 1024L * 1024L, skip_rows = 1L,
                      column_names = c("V1", "LOG_ID", "MRN", "FLO_NAME", "FLO_DISPLAY_NAME", "RECORD_TYPE", "RECORDED_TIME", "MEAS_VALUE", "UNITS")), convert_options = csv_convert_options(col_types = types))
    q <- ds |> filter((LOG_ID %in% ids_r0 & (grepl(RE_IO, FLO_DISPLAY_NAME) | grepl(RE_BA, FLO_NAME) | grepl(RE_BA, FLO_DISPLAY_NAME))) |
                      (LOG_ID %in% ids_cf & (grepl(RE_ED, FLO_NAME) | grepl(RE_ED, FLO_DISPLAY_NAME) | grepl(RE_MAP, FLO_DISPLAY_NAME)))) |>
      select(LOG_ID, FLO_NAME, FLO_DISPLAY_NAME, RECORD_TYPE, RECORDED_TIME, MEAS_VALUE, UNITS)
    rdr <- as_record_batch_reader(q); res <- list(); k <- 0L
    repeat { bb <- rdr$read_next_batch(); if (is.null(bb)) break; k <- k + 1L; res[[k]] <- batch_fun(bb) }
    list(io = rbindlist(lapply(res, `[[`, "io")), flags = unique(rbindlist(lapply(res, `[[`, "flags")))) }, sprintf("流程表文件 %d", i))
  IO[[i]] <- r$io; FL[[i]] <- r$flags; invisible(gc())
}
io <- unique(rbindlist(IO)); flags <- unique(rbindlist(FL))
say("用药表（血制品）")
BLOOD <- "RED BLOOD CELL|\\bRBC\\b|FRESH FROZEN PLASMA|\\bFFP\\b|PLATELET|CRYOPRECIPITATE|WHOLE BLOOD|PACKED RED"
mrns <- unique(cand$MRN)
mb <- retry3(function() open_dataset(find_file("patient_medications"), format = "csv", read_options = csv_read_options(block_size = 4L * 1024L * 1024L),
                 convert_options = csv_convert_options(col_types = do.call(arrow::schema, lapply(c("MRN", "MEDICATION_NM", "MAR_ACTION_NM", "MED_ACTION_TIME"), function(n) arrow::field(n, utf8()))))) |>
               filter(MRN %in% mrns) |> select(MRN, MEDICATION_NM, MAR_ACTION_NM, MED_ACTION_TIME) |> collect() |> as.data.table(), "用药表")
mb <- mb[grepl(BLOOD, toupper(MEDICATION_NM), perl = TRUE) & !grepl("LYTE", toupper(MEDICATION_NM))]
wp <- function(x, f) { tmp <- paste0(f, ".tmp"); write_parquet(as.data.frame(x), tmp); file.rename(tmp, f) }
wp(io, file.path(LOCAL_DIR, "u24b_flow_io_r0.parquet")); wp(flags, file.path(LOCAL_DIR, "u24b_confirm_flags.parquet"))
wp(cf[, .(LOG_ID, MRN)], file.path(LOCAL_DIR, "u24b_confirm_ids.parquet")); wp(mb, file.path(LOCAL_DIR, "u24b_meds_blood_r0.parquet"))
writeLines(c("# U24b 提取（只读原始表；行级结果只留在 derived_local；确认人群只保存有无标记）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U24b_extract.R`　　用时 ", sprintf("%.1f", as.numeric(difftime(Sys.time(), t0, units = "mins"))), " 分钟"), "",
  paste0("- R0 队列 ", fmt_n(length(ids_r0)), " 台：QBL、尿量、补液量、输血的流程表记录 ", fmt_n(nrow(io)), " 行，涉及 ", fmt_n(uniqueN(io$LOG_ID)), " 台"),
  paste0("- R0 队列 MRN 的血制品用药记录：", fmt_n(nrow(mb)), " 行"),
  paste0("- 确认人群 ", fmt_n(length(ids_cf)), " 台（", fmt_n(uniqueN(cf$MRN)), " 名病人；与 R0 无重叠 MRN）：标记 ", fmt_n(nrow(flags)), " 条（", paste(sprintf("%s %s", names(table(flags$flag)), fn_tab <- vapply(as.integer(table(flags$flag)), fmt_n, "")), collapse = "；"), "）")),
  file.path(OUT_DIR, "U24b_extract.md"), useBytes = TRUE)
writeLines("done", file.path(LOCAL_DIR, "u24b_extract_done_1.flag"))
say("完成：output_safe/U24b_extract.md")
