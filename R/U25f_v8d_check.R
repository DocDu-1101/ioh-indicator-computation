# ============================================================
# U25f 第 6 项：V8d（稿件 v6 的 Table 1 与图）。读入 R/U25e_v8d_check.R（不改），只替换：
#   table1：T1a 仍用 U25e 的同一源码重算 v5 的表并与 manuscript/tables_v5 逐字节相同；另加 T1a6：用 R/U25f_table1.R 的同一源码在临时目录由 v5 重建 v6，
#           与 manuscript/tables_v6 的三个文件逐字节相同；T1b–T1i 改为核对 v6 的表（数字核对与 v5 相同）；
#           另加 T1j：新增两行（存活者术后住院天数、院内死亡）与 U32 的结果文件（derived_local/U32/run1/U32_los.csv，两次运行逐字节相同）逐格相同
#   figures：r8 的图注与 r7 相同，v6 沿用 manuscript/figures_v5（不重画新图），核对同 U25e
#   报告仍写到 output_safe/U25b_v8d_check_table1.txt、_figures.txt（99_verify 的 V8d 读这两个文件）
#   用法：Rscript R/U25f_v8d_check.R table1 ；Rscript R/U25f_v8d_check.R figures（分两个进程）
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25e_v8d_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'T1F <- file.path("manuscript", "tables_v5", c("Table1.csv", "Table1.md", "TableS8_9a_groups.csv"))',
            'T1F5 <- file.path("manuscript", "tables_v5", c("Table1.csv", "Table1.md", "TableS8_9a_groups.csv")); T1F <- file.path("manuscript", "tables_v6", c("Table1.csv", "Table1.md", "TableS8_9a_groups.csv"))')
i <- grep('v8_ck("T1a", ', src, fixed = TRUE); stopifnot(length(i) == 1)
src[i] <- gsub("T1F", "T1F5", src[i], fixed = TRUE)
src[i] <- paste(c(src[i],
  'T6D <- file.path(TMP, "table1_v6"); dir.create(T6D, showWarnings = FALSE); s6 <- readLines("R/U25f_table1.R", encoding = "UTF-8", warn = FALSE)',
  's6 <- sub(\'V6 <- file.path("manuscript", "tables_v6")\', sprintf(\'V6 <- "%s"\', T6D), s6, fixed = TRUE); stopifnot(sum(grepl(T6D, s6, fixed = TRUE)) == 1); run_e(paste(s6, collapse = "\\n"))',
  'v8_ck("T1a6", "Table 1 v6 用 R/U25f_table1.R 的同一源码由 v5 重建，与已提交的 tables_v6 三个文件逐字节相同", all(v8_md5(T1F) == v8_md5(file.path(T6D, basename(T1F)))), paste(sprintf("%s %s", basename(T1F), v8_md5(T1F)), collapse = "；"))'), collapse = "\n")
i <- grep('G <- fread(T1F[3], encoding = "UTF-8"); G[, Characteristic := trimws(Characteristic)]', src, fixed = TRUE); stopifnot(length(i) == 1)
src[i] <- paste(c(
  'LOS <- fread(file.path(LOCAL_DIR, "U32", "run1", "U32_los.csv"), encoding = "UTF-8"); los_cell <- function(p) { r <- LOS[cohort == p]; stopifnot(nrow(r) == 1); sprintf("%.1f (%.1f–%.1f)", r$median, r$q1, r$q3) }',
  'dth_cell <- function(p) { r <- LOS[cohort == p]; sprintf("%d (%.1f)", r$deaths, 100 * r$deaths / r$n) }',
  'okj <- all(vapply(P3, function(p) cell("Postoperative length of stay among survivors, days (post hoc)", p) == los_cell(p) && cell("In-hospital deaths", p) == dth_cell(p) && LOS[cohort == p]$n == NN[[p]], TRUE))',
  'v8_ck("T1j", "新增两行（U32）：存活者术后住院天数的中位数（四分位间距）与院内死亡 n (%) = derived_local/U32/run1/U32_los.csv；分母 = 各队列人数", okj, paste(sprintf("%s %s；%s", P3, vapply(P3, los_cell, ""), vapply(P3, dth_cell, "")), collapse = "；"))',
  src[i]), collapse = "\n")
src <- rep1(src, '（%s；U25e，稿件 v5：R/U25e_v8d_check.R）', '（%s；U25f，稿件 v6：R/U25f_v8d_check.R，包装 R/U25e_v8d_check.R）')
eval(parse(text = src, encoding = "UTF-8"))
