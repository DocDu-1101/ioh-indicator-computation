# ============================================================
# U25d：重跑 V8c（正文的每个数字都对应到结果文件的一格）。读入 R/U25b_number_check.R（不改），只按 r4 更新核对清单中的两条预设文字，正文不改：
#   1. r1_d3r「(5.5–12.2 across all starts and cohorts)」：r4 删去了这一括号（数字随之去掉），删去这条预设
#   2. r3_m6「Each of 37 rule comparisons … differed in 10 of these 74 pairs」：r4 改写为「Across 74 comparisons of a MOVER cohort with VitalDB,
#      the direction of change differed in 10」，预设改为新文字，数字仍由 M6_side_by_side.csv 计算（74 = 2 × 行数；10 = 方向不同的个数）
#   报告仍写到 output_safe/U25b_number_check.*（99_verify 的 V8c 读这些文件）。运行：Rscript R/U25d_number_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_number_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, '; add("r1_d3r", "r1", sprintf("(%s–%s across all starts and cohorts)", f1(min(alls)), f1(max(alls))), "M_<R0|C|VDB>_item2.csv｜五个起点｜−net_diff（最小–最大）")',
            '   # U25d：r4 删去了「(… across all starts and cohorts)」，这条预设随之删去')
src <- rep1(src, 'add("r3_m6", "r3", sprintf("Each of %d rule comparisons was made for both MOVER cohorts against VitalDB; the direction of change differed in %d of these %d pairs", nrow(M6), ndir, 2 * nrow(M6)),',
            'add("r3_m6", "r3", sprintf("Across %d comparisons of a MOVER cohort with VitalDB, the direction of change differed in %d", 2 * nrow(M6), ndir),')
eval(parse(text = src, encoding = "UTF-8"))
