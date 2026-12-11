# ============================================================
# U24 提取（2026-10-20；post hoc；计划 tag u24-plan-r1，实施说明第 9 条）：只读原始表，输出到 derived_local（行级，只留本机）
#   (a) patient_labs：R0 队列 MRN 的全部肌酐行（字段同 04 的缓存 labs_cr_hb.parquet），与缓存中对应的行逐行核对 → derived_local/u24_cr_mover.parquet
#   (b) patient_information：同次住院再次手术的配对（R/U24_lib.R::reop_pairs）→ derived_local/u24_reop_mover.parquet
# 报告 output_safe/U24_extract.md 只有行数与核对结论；完成标记 derived_local/u24_extract_done_1.flag（供分段运行器判断）
# 运行：powershell -File U13_chunk_run.ps1 -Script R/U24_extract.R -FromVar U24X_A -ToVar U24X_B -First 1 -Last 1 -Size 1 -PartPattern derived_local\u24_extract_done_{0}.flag -TimeoutSec 3600
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R")
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
t0 <- Sys.time()
d <- pop_R0(FALSE)
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")[LOG_ID %in% d$LOG_ID]
mrns <- unique(cand$MRN)
lab_cols <- c("MRN", "Lab Name", "Observation Value", "Measurement Units", "Collection Datetime")
lab_types <- do.call(arrow::schema, lapply(c("LOG_ID", lab_cols), function(n) arrow::field(n, utf8())))
x <- open_dataset(find_file("patient_labs"), format = "csv", read_options = csv_read_options(block_size = 4L * 1024L * 1024L),
                  convert_options = csv_convert_options(col_types = lab_types)) |>
  filter(MRN %in% mrns, tolower(`Lab Name`) == "creatinine") |> select(all_of(lab_cols)) |> collect() |> as.data.table()
key_sort <- function(z) { z <- as.data.table(z)[, ..lab_cols]; setorderv(z, lab_cols, na.last = TRUE); z }
cache <- as.data.table(read_parquet(file.path(LOCAL_DIR, "labs_cr_hb.parquet")))[MRN %in% mrns & tolower(`Lab Name`) == "creatinine"]
same <- identical(key_sort(x), key_sort(cache))
tmp <- file.path(LOCAL_DIR, "u24_cr_mover.parquet.tmp"); write_parquet(as.data.frame(x), tmp); file.rename(tmp, file.path(LOCAL_DIR, "u24_cr_mover.parquet"))
rp <- reop_pairs(d$LOG_ID)
tmp <- file.path(LOCAL_DIR, "u24_reop_mover.parquet.tmp"); write_parquet(as.data.frame(rp), tmp); file.rename(tmp, file.path(LOCAL_DIR, "u24_reop_mover.parquet"))
writeLines(c("# U24 提取（只读原始表；行级结果只留在 derived_local）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U24_extract.R`　　用时 ", sprintf("%.1f", as.numeric(difftime(Sys.time(), t0, units = "mins"))), " 分钟"), "",
  paste0("- (a) patient_labs 中 R0 队列（", fmt_n(nrow(d)), " 台、", fmt_n(length(mrns)), " 个 MRN）的肌酐行：", fmt_n(nrow(x)), " 行 → derived_local/u24_cr_mover.parquet"),
  paste0("  与 04 的缓存 labs_cr_hb.parquet 中同一批 MRN 的肌酐行（", fmt_n(nrow(cache)), " 行）逐行核对（全部字段排序后比较）：", if (same) "**完全相同**" else "**不相同**"),
  paste0("- (b) 同次住院再次手术配对：", fmt_n(nrow(rp)), " 对，涉及 R0 手术 ", fmt_n(uniqueN(rp$LOG_ID)), " 台 → derived_local/u24_reop_mover.parquet")),
  file.path(OUT_DIR, "U24_extract.md"), useBytes = TRUE)
if (!same) stop("U24 提取的肌酐行与 04 缓存不一致")
writeLines("done", file.path(LOCAL_DIR, "u24_extract_done_1.flag"))
message("完成：output_safe/U24_extract.md")
