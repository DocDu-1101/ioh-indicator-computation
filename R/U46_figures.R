# ============================================================
# U46（R18 指令第 4 节 S2）：稿件 v9 的图 → manuscript/figures_v9/；核对报告 → output_safe/U46_figure_check.md
#   读入 R/U38_figures.R（不改；它读入 R/U36_figures.R 与 R/U38_figures_new.R），只做：
#   1. 输出目录 figures_v8c → figures_v9；核对报告 U38_figure_check.md → U46_figure_check.md
#   2. 模块 M 第 4 项（图 2A 与图 S11.1a 的来源）改读 U42 更正后的重跑（u42-J1 克隆的 derived_local/U29_real/run1；三个文件的 MD5 断言）。
#      图 2A 用全分辨率的规格组合，不受更正影响；图 S11.1a 中五分钟中位数一侧的各行改变
#   3. U35 表 B（图 2B 用第 1、5 种，图 S11.6a 用六种）改读 manuscript/_supp_parts/U42_rerun/J10/U35_results_exact_d3fix.md；
#      脚本中对第 5 种三分类计数的断言换成更正后的值（MOVER 11,729 / 6,932 / 31,295；VitalDB 941 / 1,001 / 1,602）
#   其余（字号、排版、Figure 1、3、4、S10.5a、S12.1a）照 v8c。运行：Rscript R/U46_figures.R
# ============================================================
RUN1M <- file.path(dirname(normalizePath(".", winslash = "/")), "repro_20261027", "u42-J1", "derived_local", "U29_real", "run1")
stopifnot(dir.exists(RUN1M), unname(tools::md5sum(file.path(RUN1M, c("M_C_item4.csv", "M_R0_item4.csv", "M_VDB_item4.csv")))) ==
  c("3a827edff329c9c836c794ef7a1b51d3", "226254b3d169fcfec6a554c335774b1d", "7b3d879554bcc5c70a084d112486d077"))
stopifnot(unname(tools::md5sum("manuscript/_supp_parts/U42_rerun/J10/U35_results_exact_d3fix.md")) == "ddfbe29ef8f80568487e5fe9a955ed5f")
U46X <- c(
  r"---(stopifnot(sum(grepl('file.path(RUN1, sprintf("M_%s_item4.csv", p))', src, fixed = TRUE)) == 2))---",
  r"---(src <- gsub('file.path(RUN1, sprintf("M_%s_item4.csv", p))', 'file.path(RUN1M, sprintf("M_%s_item4.csv", p))', src, fixed = TRUE))---",
  r"---(src <- r1(src, 'file.path("manuscript", "_supp_parts", "U35_results_exact.md")', 'file.path("manuscript", "_supp_parts", "U42_rerun", "J10", "U35_results_exact_d3fix.md")'))---",
  r"---(src <- r1(src, '"manuscript/_supp_parts/U35_results_exact.md（表 B）"', '"manuscript/_supp_parts/U42_rerun/J10/U35_results_exact_d3fix.md（表 B，U42 更正后）"'))---",
  r"---(src <- r1(src, '"12624/6049/31283", "11730/6913/31313"', '"12624/6049/31283", "11729/6932/31295"'))---",
  r"---(src <- r1(src, '"1148/561/1835", "941/998/1605"', '"1148/561/1835", "941/1001/1602"'))---",
  r"---(src <- r1(src, 'file.path("output_safe", "U38_figure_check.md")', 'file.path("output_safe", "U46_figure_check.md")'))---",
  r"---(src <- r1(src, '"# U38a：稿件 v8c 的图的核对（R/U38_figures.R 自动生成；', '"# U46：稿件 v9 的图的核对（R/U46_figures.R 包装 R/U38_figures.R 自动生成；模块 M 第 4 项读 U42 更正后的 u42-J1、U35 表 B 读 J10 更正后的精确数版；'))---")
y <- readLines("R/U38_figures.R", encoding = "UTF-8", warn = FALSE)
k <- which(!startsWith(y, "#") & grepl("figures_v8c", y, fixed = TRUE)); stopifnot(length(k) == 1); y[k] <- gsub("figures_v8c", "figures_v9", y[k], fixed = TRUE)
k <- grep("^x <- append\\(x, U38X, after = k - 1\\)", y); stopifnot(length(k) == 1); y <- append(y, "U38X <- c(U38X, U46X)", after = k - 1)
eval(parse(text = y, encoding = "UTF-8"))
