# ============================================================
# 模块 M 的准备（2026-10-21 16:30 作者指令第 3 节）：只报覆盖率；不计算任何 BP-03 结果，不按场景（夜间、急诊等）分组；不读任何结局
#   1 MPOG 规格的三个时间点：麻醉开始（AN_START_DATETIME）、进手术室（IN_OR_DTTM）、出手术室（OUT_OR_DTTM）——有记录且可解析的比例
#   2 同一分钟内同时有有创与无创 MAP 的手术比例（时间窗 = 03 的规则：进出手术室，缺失时用麻醉起止；MAP 为直接记录或由收缩压/舒张压计算，20–200 mmHg）
#   人群：R0（730 台）与 C0b r2（derived_local/C0b2_confirm_ids.csv）
# 输出：output_safe/M_prep_coverage.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/UC0_lib.R")
suppressPackageStartupMessages(library(arrow))
say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
must <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) stop("步骤重试 3 次仍失败：", r$msg); r }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
# 覆盖率接近 100% 时（其余 <11 台）只给下限，不给精确数，以免推出 <11 的缺失台数
np <- function(x, n) ifelse(x < MIN_CELL, "<11", ifelse(n - x < MIN_CELL, sprintf("超过 %s 台（>%.1f%%；其余 <11）", fmt_n(n - MIN_CELL), 100 * (n - MIN_CELL) / n), sprintf("%s (%.1f%%)", fmt_n(x), 100 * x / n)))

r0 <- pop_R0(FALSE); ids_r0 <- r0$LOG_ID
ids_c <- fread(file.path(LOCAL_DIR, "C0b2_confirm_ids.csv"), colClasses = "character")$LOG_ID
info <- unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
info <- info[LOG_ID %in% c(ids_r0, ids_c)]
info[, `:=`(an_s = parse_dt(AN_START_DATETIME, "AN_START_DATETIME"), in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
cov3 <- function(ids) { x <- info[LOG_ID %in% ids]; n <- length(ids); stopifnot(nrow(x) == n)
  c(np(sum(!is.na(x$an_s)), n), np(sum(!is.na(x$in_or)), n), np(sum(!is.na(x$out_or)), n), np(sum(!is.na(x$an_s) & !is.na(x$in_or) & !is.na(x$out_or)), n)) }
T1 <- data.table(时间点 = c("麻醉开始（AN_START_DATETIME）", "进手术室（IN_OR_DTTM）", "出手术室（OUT_OR_DTTM）", "三个都有"),
                 R0 = cov3(ids_r0), `C0b r2` = cov3(ids_c))
setnames(T1, c("时间点", sprintf("R0（n = %s）", fmt_n(length(ids_r0))), sprintf("C0b r2（n = %s）", fmt_n(length(ids_c)))))

# ---------- 同一分钟内有创与无创 MAP 并存 ----------
both_min <- function(bp, win) {
  b <- merge(bp[!is.na(map) & map >= 20 & map <= 200, .(LOG_ID, t, map, source)], win[!is.na(win_start) & !is.na(win_end)], by = "LOG_ID")[t >= win_start & t <= win_end]
  b[, m := floor(as.numeric(t) / 60)]
  s <- b[, .(a = any(source == "有创动脉"), c = any(source == "无创袖带")), by = .(LOG_ID, m)]
  p <- s[, .(any_a = any(a), any_c = any(c), both = any(a & c), n_both = sum(a & c)), by = LOG_ID]
  p }
say("R0 血压行"); inR <- must(mover_bp_inputs, ids_r0); pR <- both_min(inR$bp, inR$win); rm(inR); invisible(gc())
say("C0b r2 血压行")
rd_parts <- function(dir) rbindlist(lapply(list.files(file.path(LOCAL_DIR, dir), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)
rawC <- must(function() unique(rbind(rd_parts("uc0b_bp_parts"), rd_parts("uc0b2_bp_parts"), fill = TRUE)[LOG_ID %in% ids_c]))
bpC <- must(prep_bp_rows, rawC); rm(rawC)
winC <- uc0_windows(unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ids_c])[, .(LOG_ID, win_start, win_end)]
pC <- both_min(bpC, winC); rm(bpC); invisible(gc())
row2 <- function(lab, f) data.table(项目 = lab, R0 = f(pR, length(ids_r0)), C0b = f(pC, length(ids_c)))
T2 <- rbind(row2("时间窗内有任何有创 MAP", function(p, n) np(sum(p$any_a), n)),
            row2("时间窗内有任何无创 MAP", function(p, n) np(sum(p$any_c), n)),
            row2("**至少一分钟内同时有有创与无创 MAP**", function(p, n) np(sum(p$both), n)),
            row2("同上，占有任何有创 MAP 的手术", function(p, n) np(sum(p$both), sum(p$any_a))),
            row2("并存的分钟数：中位（IQR），在有并存的手术中", function(p, n) { z <- p[both == TRUE]$n_both; if (length(z) < MIN_CELL) "—" else sprintf("%.0f（%.0f–%.0f）", median(z), quantile(z, .25), quantile(z, .75)) }))
setnames(T2, c("项目", sprintf("R0（n = %s）", fmt_n(length(ids_r0))), sprintf("C0b r2（n = %s）", fmt_n(length(ids_c)))))
writeLines(c("# 模块 M 的准备：覆盖率（不计算任何 BP-03 结果）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/UM_prep_coverage.R`（作者指令 2026-10-21 16:30 第 3 节）。只报覆盖率；不按场景分组；不读任何结局。计数 <11 显示为 <11。"), "",
  "## 1. MPOG 规格所需的三个时间点（有记录且可解析）", "", mdt(T1), "",
  "## 2. 同一分钟内同时有有创与无创 MAP", "",
  "时间窗同 03（进出手术室，缺失时用麻醉起止）；MAP 为直接记录或由收缩压／舒张压计算（R_exposure_engine.R::prep_bp_rows），只用 20–200 mmHg；按记录时间取整到分钟。", "",
  mdt(T2)), file.path(OUT_DIR, "M_prep_coverage.md"), useBytes = TRUE)
say("完成：output_safe/M_prep_coverage.md")
