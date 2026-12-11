# U13 可重复性检查：新进程重跑的 VitalDB 第 1–10 次模拟 vs 已保存的结果（只打印差值，不打印任何数值本身）
# 运行：Rscript U13_repro_check.R（先用分段模式把第 1–10 次重跑到 output_safe/U9_tables/U13E_repro/）
library(data.table)
A <- "output_safe/U9_tables/U11E_sim_parts"; B <- "output_safe/U9_tables/U13E_repro"
res <- rbindlist(lapply(1:10, function(s) { f <- sprintf("VitalDB_%03d.rds", s); x <- readRDS(file.path(A, f)); y <- readRDS(file.path(B, f))
  num <- names(x$w)[vapply(x$w, is.numeric, logical(1))]
  d <- max(vapply(num, function(k) max(abs(x$w[[k]] - y$w[[k]])), numeric(1)))
  data.table(sim = s, 行数相同 = nrow(x$w) == nrow(y$w), 非数值列相同 = identical(x$w[, !num, with = FALSE], y$w[, !num, with = FALSE]),
             数值列最大差 = d, 失败比例差 = abs(x$fail - y$fail), 完全相同 = identical(x$w, y$w) && identical(x$fail, y$fail)) }))
print(res)
cat("RESULT:", if (all(res$行数相同 & res$非数值列相同 & res$数值列最大差 <= 1e-12 & res$失败比例差 <= 1e-12)) "PASS" else "FAIL",
    "；最大差", format(max(res$数值列最大差), digits = 3), "；逐位完全相同", sum(res$完全相同), "/ 10\n")
