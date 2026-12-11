# ============================================================
# U25b 补充材料 S7–S9 的数字来源：用 R/U29_report.R（v3-real-r1 的结果报告脚本）原样生成同一份报告，只改三处 → manuscript/_supp_parts/U29_results_exact.md
#   1. 计数不显示为 <11（稿件照项目惯例写精确计数；output_safe 的报告 U29_results.md 不变）
#   2. 报告开头说明计数口径的那一句
#   3. 输出路径
#   其余代码（读取的结果文件、表的排法、数字格式）不变；不读取任何行级数据
# ============================================================
src <- readLines("R/U29_report.R", encoding = "UTF-8", warn = FALSE)
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); stopifnot(length(i) == 1); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- rep1(src, 'mk <- function(v) ifelse(is.na(v), "—", ifelse(v >= 1 & v <= 10, "<11", format(v, big.mark = ",", trim = TRUE)))',
            'mk <- function(v) ifelse(is.na(v), "—", format(v, big.mark = ",", trim = TRUE))')
src <- rep1(src, "计数 1–10 显示为 <11（output_safe 的规则；0 照写）。", "计数为精确值（稿件惯例）。")
src <- rep1(src, 'writeLines(L, file.path(OUT_DIR, "U29_results.md"), useBytes = TRUE)', 'dir.create(file.path("manuscript", "_supp_parts"), showWarnings = FALSE); writeLines(L, file.path("manuscript", "_supp_parts", "U29_results_exact.md"), useBytes = TRUE)')
src <- rep1(src, 'cat("written:", file.path(OUT_DIR, "U29_results.md"), length(L), "lines\\n")', 'cat("written: manuscript/_supp_parts/U29_results_exact.md", length(L), "lines\\n")')
eval(parse(text = src, encoding = "UTF-8"), envir = globalenv())
