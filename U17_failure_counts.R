# ============================================================
# U17b 第 9 项（作者确认，U17 待决定第 3 项 (a)）：模块 H 真实结局双次运行的 bootstrap 失败计数（三列）。只读，不重新拟合，不改冻结代码
# 读取两次运行由 u14_save() 另存的结果对象 derived_local/U14_double/H_real/run1、run2/moduleH_results.rds（每个人群的汇总结果，不是逐行数据）
# 用法：
#   Rscript U17_failure_counts.R structure   只打印对象的名称、类别与长度 / 维度（不打印任何取值）；任何原子向量长度 ≥ 100 视为可能的逐行数据，停止
#   Rscript U17_failure_counts.R counts      取每个人群 bootstrap 的三个失败计数（v1.1 规则 / 仅因稳定性检查 / 运行错误），核对两次运行相同，
#                                            写 output_safe/V2_moduleH_failure_counts.md
# 三个计数的来源（U12_moduleH.R 第 60 行）：fail = 失败比例，fail_v11 = v1.1 规则，fail_stab = 仅因稳定性检查；运行错误 = 失败总数 − 前两者
# 这些是 bootstrap 重抽样的次数，不是患者计数（冻结报告 V2_moduleH_results.md 同样报告精确值）
# ============================================================
source("config.R"); source("U9_tools.R")
MODE <- commandArgs(TRUE)[1]
FS <- file.path(LOCAL_DIR, "U14_double", "H_real", c("run1", "run2"), "moduleH_results.rds")
if (!all(file.exists(FS))) stop("找不到结果对象")
walk <- function(x, path = "RES", depth = 0) {
  d <- if (!is.null(dim(x))) paste(dim(x), collapse = " × ") else as.character(length(x))
  cat(sprintf("%s%s  类别 %s  长度/维度 %s\n", strrep("  ", depth), path, paste(class(x), collapse = "/"), d))
  if (is.atomic(x) && is.null(dim(x)) && length(x) >= 100) stop("可能含逐行数据：", path, "（长度 ", length(x), "），停止，不读内容")
  if (is.data.frame(x)) { if (nrow(x) >= 100) stop("可能含逐行数据：", path, "（", nrow(x), " 行），停止，不读内容"); cat(sprintf("%s  列名：%s\n", strrep("  ", depth), paste(names(x), collapse = "、"))); return(invisible()) }
  if (is.list(x)) for (nm in names(x) %||% seq_along(x)) walk(x[[nm]], paste0(path, "$", nm), depth + 1)
}
`%||%` <- function(a, b) if (is.null(a)) b else a
if (identical(MODE, "structure")) {
  for (f in FS) { cat("==", basename(dirname(f)), "\n"); walk(readRDS(f)) }
  cat("结构检查完成：没有长度 ≥ 100 的向量或行数 ≥ 100 的表\n")
} else if (identical(MODE, "counts")) {
  one <- function(f) { R <- readRDS(f)
    do.call(rbind, lapply(seq_along(R), function(i) { r <- R[[i]]; p <- r$pop          # 列表没有名称，人群名在 $pop
      if (!isTRUE(r$ok)) return(data.frame(人群 = p, 全样本 = "失败", bootstrap = NA, 失败总数 = NA, v11 = NA, 稳定性 = NA, 运行错误 = NA))
      tot <- round(r$fail * r$nboot)
      data.frame(人群 = p, 全样本 = "全部成功", bootstrap = r$nboot, 失败总数 = tot, v11 = r$fail_v11, 稳定性 = r$fail_stab, 运行错误 = tot - r$fail_v11 - r$fail_stab) })) }
  A <- one(FS[1]); B <- one(FS[2]); same <- identical(A, B)
  if (!same) stop("两次运行的失败计数不同，不写结果")
  if (any(A$运行错误 < 0, na.rm = TRUE)) stop("运行错误计数为负，检查来源")
  md <- c("# 模块 H：bootstrap 失败计数（真实结局，三列）", "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U17_failure_counts.R`（只读，不重新拟合）"), "",
    paste0("来源：H_real 双次运行两次各自保存的结果对象（moduleH_results.rds）。两次运行的计数逐项相同：", if (same) "是" else "否", "。"), "",
    "| 人群 | 全样本拟合 | bootstrap 次数 | 失败总数 | v1.1 规则 | 仅因稳定性检查 | 运行错误（重试 3 次仍失败） | 失败比例 | 不稳定（> 5%） |",
    "| --- | --- | --- | --- | --- | --- | --- | --- | --- |",
    sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s |", A$人群, A$全样本, A$bootstrap, A$失败总数, A$v11, A$稳定性, A$运行错误,
            ifelse(is.na(A$失败总数), "—", sprintf("%.2f%%", 100 * A$失败总数 / A$bootstrap)), ifelse(is.na(A$失败总数), "—", ifelse(A$失败总数 / A$bootstrap > 0.05, "是", "否"))), "",
    "运行错误 = 失败总数 − v1.1 规则 − 仅因稳定性检查（U12_moduleH.R 中失败原因只有这三种）。这些是 bootstrap 重抽样的次数，不是患者计数。")
  writeLines(md, file.path("output_safe", "V2_moduleH_failure_counts.md")); cat("完成：output_safe/V2_moduleH_failure_counts.md\n")
} else stop("用法：Rscript U17_failure_counts.R structure | counts")
