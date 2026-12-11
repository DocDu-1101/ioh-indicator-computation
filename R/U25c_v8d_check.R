# ============================================================
# U25c 第 4 项：重跑 V8d 的 Table 1 部分。Table 1 自 U25c 第 2 项起由 R/U25c_table1.R 生成（.5 进位；VitalDB 高血压、糖尿病用术前字段），
#   所以读入 R/U25b_v8d_check.R（不改），只把重算所用的脚本换成 R/U25c_table1.R，并在报告第一行注明，其余核对原样执行。
#   报告仍写到 output_safe/U25b_v8d_check_table1.txt（99_verify 的 V8d 读这个文件；U25b 版已在 git 中）。
#   图的部分没有改动，仍用 Rscript R/U25b_v8d_check.R figures。
#   运行：Rscript R/U25c_v8d_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_v8d_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'run_sub("R/U25b_table1.R",', 'run_sub("R/U25c_table1.R",')
src <- rep1(src, 'writeLines(c(sprintf("V8d %s 的数字核对（%s）", c(table1 = "Table 1", figures = "Figure 1–4")[[PART]], format(Sys.time(), "%Y-%m-%d %H:%M")), "",',
            'writeLines(c(sprintf("V8d %s 的数字核对（%s；U25c 重跑：重算用 R/U25c_table1.R，经 R/U25c_v8d_check.R）", c(table1 = "Table 1", figures = "Figure 1–4")[[PART]], format(Sys.time(), "%Y-%m-%d %H:%M")), "",')
commandArgs <- function(trailingOnly = FALSE) "table1"
eval(parse(text = src, encoding = "UTF-8"))
