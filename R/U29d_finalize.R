# ============================================================
# U29d 收尾：两次独立运行（derived_local/U29d/run1、run2）的全部输出逐字节比较；通过后写
#   output_safe/U29d_results.md（不含人数与事件数，因此没有 1–10 的计数）与 manuscript/_supp_parts/U29d_results_exact.md（精确数，供补充材料）；
#   output_safe/U29d_runs_compare.md（逐文件 MD5 与实现检查的汇总）。只比较哈希与汇总值，不读任何逐例数据。运行：Rscript --vanilla R/U29d_finalize.R
# ============================================================
R1 <- file.path("derived_local", "U29d", "run1"); R2 <- file.path("derived_local", "U29d", "run2")
f1 <- sort(list.files(R1)); f2 <- sort(list.files(R2)); stopifnot(length(f1) == 6, identical(f1, f2))
m1 <- unname(tools::md5sum(file.path(R1, f1))); m2 <- unname(tools::md5sum(file.path(R2, f2))); same <- m1 == m2
ck <- read.csv(file.path(R1, "U29d_check.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
ok <- all(same)
L <- c("# U29d：两次独立运行的比较与实现检查", "", "脚本 `R/U29d_lboot_sens.R`（计划 `protocol/U29d_plan.md`，tag `u29d-plan-r1`），在两个独立进程中各运行一次；收尾脚本 `R/U29d_finalize.R`。", "",
       "| 文件 | run1 MD5 | run2 MD5 | 逐字节相同 |", "|---|---|---|---|", sprintf("| `%s` | `%s` | `%s` | %s |", f1, m1, m2, ifelse(same, "是", "**否**")), "",
       sprintf("**实现检查**（权重全为 1）：%d 个点估计（6 项对比的各组标准化风险与两个标记的对数 OR）；与冻结函数在同一进程中的结果 identical：%d / %d；与 v3-real-r1 结果文件比较 %d 个（未报告的组不比较），最大绝对差 %s。",
               nrow(ck), sum(ck$identical_frozen == TRUE | ck$identical_frozen == "TRUE"), nrow(ck), sum(!is.na(ck$csv)), format(max(ck$diff_csv, na.rm = TRUE), digits = 3)), "",
       sprintf("结论：%s", if (ok) "PASS（两次运行逐字节相同）" else "FAIL"))
writeLines(L, file.path("output_safe", "U29d_runs_compare.md"), useBytes = TRUE)
if (!ok) stop("两次运行不一致")
safe <- readLines(file.path(R1, "U29d_results_safe.md"), encoding = "UTF-8", warn = FALSE); exact <- readLines(file.path(R1, "U29d_results_exact.md"), encoding = "UTF-8", warn = FALSE)
writeLines(c("# U29d：模块 L bootstrap 区间的事后敏感性分析（output_safe 版：不列人数与事件数）", "", "两次独立运行逐字节相同（见 `output_safe/U29d_runs_compare.md`）。登记结果不变，仍以 v3-real-r1 为准。", "", safe),
           file.path("output_safe", "U29d_results.md"), useBytes = TRUE)
writeLines(exact, file.path("manuscript", "_supp_parts", "U29d_results_exact.md"), useBytes = TRUE)
cat("runs identical:", ok, "\n")
