# ============================================================
# 结局保护（U_outcome_guard.R）单元测试：合成数据，不含任何患者数据
# 检查：默认是试跑模式；打乱是同一个排列（各结局列一起移动）、改变了顺序、不改变边际分布；数值输出被遮蔽
# ============================================================
suppressPackageStartupMessages(library(data.table))
Sys.unsetenv("U_REAL_OUTCOME")
source("U_outcome_guard.R")
res <- list(); out <- character()
check <- function(name, ok) { line <- sprintf("%s  %s", if (isTRUE(ok)) "PASS" else "FAIL", name); out <<- c(out, line); cat(line, "\n"); res[[name]] <<- isTRUE(ok) }
check("G1 default mode is dry run (U_REAL = FALSE)", !U_REAL)
set.seed(1)
d <- data.table(id = 1:500, y1 = rbinom(500, 1, 0.3), x = rnorm(500))
d[, y2 := y1 * 1000 + id]   # y2 编码了 y1：同一排列下二者仍配对
g <- guard_outcome(d, c("y1", "y2"))
check("G2 outcome order changed", !identical(g$y1, d$y1) || !identical(g$y2, d$y2))
check("G3 marginal distribution preserved", sum(g$y1) == sum(d$y1) && identical(sort(g$y2), sort(d$y2)))
check("G4 same permutation applied to all outcome columns", all(g$y2 %/% 1000 == g$y1))
check("G5 non-outcome columns untouched", identical(g$x, d$x) && identical(g$id, d$id))
check("G6 pairing with non-outcome columns destroyed (y2 no longer tracks id)", abs(cor(g$y2 %% 1000, g$id)) < 0.2)
check("G7 numeric output masked", all(fx(c(1.234, 5)) == "▪") && fci(1, 0.5, 2) == "▪ (▪–▪)" && fp(0.01) == "▪")
check("G8 dry-run report path is prefixed", grepl("U6_dryrun_", u_report_path("x.md")))
Sys.setenv(U_REAL_OUTCOME = "yes")                 # 不是确切口令时仍为试跑
source("U_outcome_guard.R")
check("G9 only the exact phrase enables real outcomes", !U_REAL)
Sys.unsetenv("U_REAL_OUTCOME")
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("结局保护单元测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)),
           "output_safe/U_outcome_guard_tests.txt")
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
