# ============================================================
# U29d：重跑 V8d。读入 R/U25b_v8d_check.R（不改），重算所用的脚本：Table 1 = u25d_t1_src()（同 R/U25d_v8d_check.R）；
#   图 = R/U25b_figures.R + U29d 的 CSV 替换（u29d_fig_src，见 R/U29d_figures.R）+ U25d 的输出设备替换（u25d_fig_src）
#   报告仍写到 output_safe/U25b_v8d_check_table1.txt、_figures.txt（99_verify 的 V8d 读这两个文件），第一行注明 U29d 重跑
#   用法：Rscript R/U29d_v8d_check.R table1 ；Rscript R/U29d_v8d_check.R figures（分两个进程）
# ============================================================
PART_U29D <- commandArgs(TRUE)[1]; stopifnot(PART_U29D %in% c("table1", "figures"))
U25D_T1_NO_RUN <- U25D_FIG_NO_RUN <- U29D_FIG_NO_RUN <- TRUE; source("R/U25d_table1.R"); source("R/U25d_figures.R"); source("R/U29d_figures.R")
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
run_src <- function(src, from, to) { i <- grep(from, src, fixed = TRUE); stopifnot(length(i) == 1); src[i] <- sub(from, to, src[i], fixed = TRUE)
  e <- new.env(); eval(parse(text = src, encoding = "UTF-8"), envir = e); e }
src <- readLines("R/U25b_v8d_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'E1 <- run_sub("R/U25b_table1.R",', 'E1 <- run_src(u25d_t1_src(),')
src <- rep1(src, 'E2 <- run_sub("R/U25b_figures.R",', 'E2 <- run_src(u25d_fig_src(u29d_fig_src(readLines("R/U25b_figures.R", encoding = "UTF-8", warn = FALSE))),')
src <- rep1(src, 'writeLines(c(sprintf("V8d %s 的数字核对（%s）", c(table1 = "Table 1", figures = "Figure 1–4")[[PART]], format(Sys.time(), "%Y-%m-%d %H:%M")), "",',
            'writeLines(c(sprintf("V8d %s 的数字核对（%s；U29d 重跑：图改读 vitaldb_flow_primary.csv，PDF 用 cairo_pdf、另出 TIFF，经 R/U29d_v8d_check.R）", c(table1 = "Table 1", figures = "Figure 1–4")[[PART]], format(Sys.time(), "%Y-%m-%d %H:%M")), "",')
commandArgs <- function(trailingOnly = FALSE) PART_U29D
eval(parse(text = src, encoding = "UTF-8"))
