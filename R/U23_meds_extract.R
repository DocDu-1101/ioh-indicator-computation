# ============================================================
# U23（2026-10-20，实施说明第 6 条；作者确认）：重新扫描用药表，另存带 DISPLAY_NAME 的升压药记录（只读提取，不涉及结局）
# 做法与 05_main_analysis.R 敏感性分析 7 建缓存时相同：arrow 按 R0 队列的 MRN 过滤，字段为 R0 缓存的字段另加 DISPLAY_NAME，全部按文本读入；
#   之后只保留 MEDICATION_NM 匹配升压药正则的记录（筛选给药动作、时间窗、局麻药排除留给分析脚本，与 R0 相同）
# 输出：derived_local/u23_meds_vaso.parquet（不可读）；output_safe/U23_meds_extract.md（只有计数与核对结论）
# 核对：(1) 与 R0 缓存 derived_local/meds_intraop_dose.parquet 中的升压药记录在共同字段上完全相同（多重集合）；(2) 按 R0 条件复现 593 台
# ============================================================
source("config.R")
suppressPackageStartupMessages({ library(arrow); library(dplyr) })   # collect/filter/select 来自 dplyr（同 05_main_analysis.R）
t0 <- Sys.time()
VASO_RE <- "PHENYLEPHRINE|NOREPINEPHRINE|EPHEDRINE|VASOPRESSIN|EPINEPHRINE"
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = "LOG_ID", colClasses = list(character = "LOG_ID"))
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
a <- merge(a, cand, by = "LOG_ID"); stopifnot(nrow(a) == 730)
mrns <- unique(a$MRN)
f_med <- find_file("patient_medications")
keep <- c("MRN", "DISPLAY_NAME", "MEDICATION_NM", "MAR_ACTION_NM", "MED_ACTION_TIME", "ADMIN_SIG", "DOSE_UNIT_NM")
types <- do.call(arrow::schema, lapply(keep, function(n) arrow::field(n, utf8())))
res <- open_dataset(f_med, format = "csv", read_options = csv_read_options(block_size = 4L * 1024L * 1024L),
                    convert_options = csv_convert_options(col_types = types)) |>
  filter(MRN %in% mrns) |> select(all_of(keep)) |> collect() |> as.data.table()
res <- res[grepl(VASO_RE, MEDICATION_NM)]
out_f <- file.path(LOCAL_DIR, "u23_meds_vaso.parquet"); tmp <- paste0(out_f, ".tmp")
write_parquet(as.data.frame(res), tmp); chk <- as.data.table(read_parquet(tmp)); stopifnot(identical(chk, res)); file.rename(tmp, out_f)
# ---------- 核对 ----------
r0 <- as.data.table(read_parquet(file.path(LOCAL_DIR, "meds_intraop_dose.parquet")))[grepl(VASO_RE, MEDICATION_NM)]
common <- setdiff(keep, "DISPLAY_NAME"); stopifnot(all(common %in% names(r0)))
A <- copy(res[, ..common]); B <- copy(r0[, ..common]); setorderv(A, common, na.last = TRUE); setorderv(B, common, na.last = TRUE)
same <- nrow(A) == nrow(B) && isTRUE(all.equal(A, B, check.attributes = FALSE))
info <- fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
a <- merge(a, info[, .(LOG_ID, in_or, out_or)], by = "LOG_ID")
GIVEN <- c("Given", "New Bag", "Bolus", "Fluid - Given by Anesthesia", "Given by Other", "Rate Change", "Restarted", "Rate Verify")
w <- copy(res)[, t := parse_dt(MED_ACTION_TIME, "MED_ACTION_TIME")]
w <- merge(w, a[, .(MRN, LOG_ID, in_or, out_or)], by = "MRN", allow.cartesian = TRUE)[t >= in_or & t <= out_or]
n593 <- uniqueN(w[!grepl("LIDOCAINE|BUPIVACAINE|ROPIVACAINE", MEDICATION_NM) & MAR_ACTION_NM %in% GIVEN]$LOG_ID)
rep_ <- c("# U23：用药表重新扫描（带 DISPLAY_NAME 的升压药记录）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U23_meds_extract.R`　　用时 ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " 分钟"), "",
  paste0("- R0 队列 MRN：", fmt_n(length(mrns)), " 个；保存的升压药记录（未筛时间窗与给药动作）：", fmt_n(nrow(res)), " 条；DISPLAY_NAME 缺失 ", fmt_n(sum(is.na(res$DISPLAY_NAME) | res$DISPLAY_NAME == "")), " 条"),
  paste0("- 与 R0 缓存的升压药记录（共同字段 ", paste(common, collapse = "、"), "）：R0 ", fmt_n(nrow(B)), " 条，本次 ", fmt_n(nrow(A)), " 条；逐条比较", if (same) "**完全相同**" else "**不同**"),
  paste0("- 按 R0 敏感性分析 7 的条件复现用过升压药的手术：", fmt_n(n593), " 台（R0 为 593 台）", if (n593 == 593) "，一致" else "，**不一致**"), "",
  paste0("结论：", if (same && n593 == 593) "PASS" else "FAIL"))
writeLines(rep_, file.path(OUT_DIR, "U23_meds_extract.md"), useBytes = TRUE)
if (!(same && n593 == 593)) quit(status = 1)
message("完成：", out_f)
