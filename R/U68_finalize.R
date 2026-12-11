# ============================================================
# U68 收尾（计划 protocol/U68_plan.md 第 5 节）：A、B、C 两次独立运行（derived_local/U68/run1、run2）逐字节比较 → output_safe/U68_runs_compare.md；
#   两次相同时把 run1 的输出复制到 output_safe/U68/（合成数据的结果，不做小格子处理）；不同时只写比较报告（停下条件）
#   只处理 R/U68_run_A.R、R/U68_run_B.R、R/U68_run_C.R 写出的文件（合成数据的结果）；不读任何真实数据
#   运行：Rscript --vanilla R/U68_finalize.R
# ============================================================
md5 <- function(f) unname(tools::md5sum(f))
EXPECT <- c("U68_program_exposure.csv", "U68_program_traces.csv", "U68_program_eligibility.csv", "U68_run_A_log.md", "U68_program_outcomes.csv", "U68_program_covariates.csv",
            "U68_run_B_log.md", "U68_program_stats.json", "U68_run_C_log.md")
R1 <- file.path("derived_local", "U68", "run1"); R2 <- file.path("derived_local", "U68", "run2")
f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE))
same_set <- identical(f1, f2) && setequal(f1, EXPECT); m1 <- md5(file.path(R1, f1)); m2 <- if (identical(f1, f2)) md5(file.path(R2, f2)) else character()
same <- same_set && identical(m1, m2)
LOGS <- c("U68_run_A_log.md", "U68_run_B_log.md", "U68_run_C_log.md")
lg_ok <- vapply(LOGS, function(f) { x <- readLines(file.path(R1, f), encoding = "UTF-8", warn = FALSE); any(grepl("输入路径检查通过", x, fixed = TRUE)) && any(x == "- U_REAL_OUTCOME 为空") }, TRUE)
part <- function(f) ifelse(f %in% EXPECT[1:4], "A", ifelse(f %in% EXPECT[5:7], "B", "C"))
writeLines(c("# U68：A、B、C 两次独立运行的比较（R/U68_finalize.R 自动生成）", "", sprintf("run1：`%s`；run2：`%s`（每个部分每次一个新的 R 进程）", R1, R2), "",
  sprintf("结论：%s", if (same) "两次运行的全部输出文件逐字节相同" else "**两次运行不是逐字节相同（停下）**"), "",
  sprintf("- 文件：run1 %d 个，run2 %d 个；文件名相同且为预期的 %d 个：%s", length(f1), length(f2), length(EXPECT), if (same_set) "是" else "**否**"),
  sprintf("- 运行日志中有「输入路径检查通过」与「U_REAL_OUTCOME 为空」两行：%s", paste(sprintf("%s %s", LOGS, ifelse(lg_ok, "是", "**否**")), collapse = "；")), "",
  "| 部分 | 文件 | 字节 | run1 MD5 | run2 MD5 | 相同 |", "|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s | %s |", part(f1), f1, format(file.size(file.path(R1, f1)), big.mark = ","), m1, if (identical(f1, f2)) m2 else "—",
          if (identical(f1, f2)) ifelse(m1 == m2, "是", "**否**") else "—")), file.path("output_safe", "U68_runs_compare.md"), useBytes = TRUE)
if (!same) stop("两次运行不是逐字节相同")
stopifnot(all(lg_ok))
OD <- file.path("output_safe", "U68"); dir.create(OD, showWarnings = FALSE)
stopifnot(all(file.copy(file.path(R1, f1), file.path(OD, f1), overwrite = TRUE, copy.date = FALSE)), identical(md5(file.path(OD, f1)), m1))
cat(sprintf("U68 finalize: %d files byte-identical in run1 and run2; copied to %s\n", length(f1), OD))
