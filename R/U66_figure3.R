# ============================================================
# U66（R25 指令第 2 步）：图 3 改为六个分面 → manuscript/figures_v16/Figure3.png、.pdf、.tif（只写图 3；figures_v10 等旧图不动）；核对报告 → output_safe/U66_figure_check.md
#   作图代码：生成 Figure S12.1a 的同一条链（R/U46_figures.R → R/U38_figures.R → R/U36_figures.R → R/U25e_figures.R …，都不改）；数据为同一份模块 L 结果（v3-real-r1 的 L_<队列>_<对比>_adjusted.csv）
#   只做以下替换：输出目录 figures_v9 → figures_v16；只保存 Figure3（save_fig 对其他图直接返回）；核对报告改名为 U66_figure_check.md；
#     图 3 的分面由 4 个改为 6 个（两行三列：上行 A–C 主要对比，下行 D–F 次要对比；每行依次为确认队列、发现队列、VitalDB）；面板较窄，标题、图注与组名按面板宽度换行（内容不变）
#   画法同 S12.1a：只画达到报告门槛的组，旁注 n 与事件数；未达门槛的组在分面下方列出 n；每个分面写失败的重抽样数；字号按最终宽度 6.75 英寸不小于 8 pt
#   另存每个分面画出的数据与图注 → manuscript/_v16_build/U66_figure3_panels.rds（供 R/U66_figure3_check.R 读回核对）
#   运行：Rscript R/U66_figure3.R（不加 --vanilla：同 R/U46_figures.R）
# ============================================================
SAVE_ONLY <- "Figure3"; dir.create(file.path("manuscript", "figures_v16"), showWarnings = FALSE); dir.create(file.path("manuscript", "_v16_build"), showWarnings = FALSE)
U66X <- c(
  r"---(src <- r1(src, 'save_fig <- function(name, w, h, draw) {', 'save_fig <- function(name, w, h, draw) { if (!(name %in% SAVE_ONLY)) return(invisible(NULL));'))---",
  r"---(src <- r1(src, 'SEL3 <- c(A = 1, B = 2, C = 4, D = 6)', 'stopifnot(as.character(PAN$contrast[3]) == CT[["primary"]], as.character(PAN$contrast[5]) == CT[["primary"]], grepl("^Discovery", as.character(PAN$cohort[3])), grepl("^VitalDB", as.character(PAN$cohort[5]))); SEL3 <- c(A = 1, B = 3, C = 5, D = 2, E = 4, F = 6)'))---",
  r"---(src <- r1(src, 'P3n <- lapply(names(SEL3), function(L) rewrap(P4[[SEL3[[L]]]], SEL3[[L]], L, wt = 44, wc = 52, fs = 8, gs = 2.85)); NR3 <- NR4[SEL3]; HT3 <- c(max(NR3[1:2]), max(NR3[3:4])) * .5 + 2.35', 'P3n <- lapply(names(SEL3), function(L) rewrap(P4[[SEL3[[L]]]], SEL3[[L]], L, wt = 26, wc = 34, fs = 8, gs = 2.85) + scale_y_discrete(labels = function(z) vapply(z, function(s) paste(strwrap(s, 15), collapse = "\n"), "")) + scale_x_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75, 100)) + labs(x = "Standardized risk of\nprolonged stay or\ndeath, % (95% CI)")); NR3 <- NR4[SEL3]; HT3 <- c(max(NR3[1:3]), max(NR3[4:6])) * .62 + 3.1; saveRDS(list(PAN = PAN, SEL3 = SEL3, data = lapply(P3n, function(p) as.data.frame(p$data)[, c("grp", "n", "ev", "risk", "lo", "hi", "failed")]), title = lapply(P3n, function(p) p$labels$title), caption = lapply(P3n, function(p) p$labels$caption)), file.path("manuscript", "_v16_build", "U66_figure3_panels.rds"))'))---",
  r"---(src <- r1(src, 'grid.layout(2, 2, heights = unit(HT3, "in"))', 'grid.layout(2, 3, heights = unit(HT3, "in"))'))---",
  r"---(src <- r1(src, 'for (k in 1:4) print(P3n[[k]], vp = viewport(layout.pos.row = (k + 1) %/% 2, layout.pos.col = 2 - k %% 2))', 'for (k in 1:6) print(P3n[[k]], vp = viewport(layout.pos.row = (k - 1) %/% 3 + 1, layout.pos.col = (k - 1) %% 3 + 1))'))---",
  r"---(src <- r1(src, 'file.path("output_safe", "U46_figure_check.md")', 'file.path("output_safe", "U66_figure_check.md")'))---",
  r"---(src <- r1(src, '"# U46：稿件 v9 的图的核对（R/U46_figures.R 包装 R/U38_figures.R 自动生成；', '"# U66：稿件 v16 的图 3（六个分面；R/U66_figure3.R 包装 R/U46_figures.R 自动生成；只保存图 3，表中其他图的字号是同一条链计算的，图没有另存；'))---",
  r"---(src <- r1(src, 'Figure 3 4 个、Figure 4 1 个', 'Figure 3 6 个、Figure 4 1 个'))---")
y <- readLines("R/U46_figures.R", encoding = "UTF-8", warn = FALSE)
k <- which(!startsWith(y, "#") & grepl('gsub("figures_v8c", "figures_v9", y[k], fixed = TRUE)', y, fixed = TRUE)); stopifnot(length(k) == 1)
y[k] <- sub('gsub("figures_v8c", "figures_v9", y[k], fixed = TRUE)', 'gsub("figures_v8c", "figures_v16", y[k], fixed = TRUE)', y[k], fixed = TRUE)
k <- grep('^k <- grep\\("\\^x <- append\\\\\\\\\\(x, U38X', y); if (length(k) != 1) k <- grep("U38X <- c(U38X, U46X)", y, fixed = TRUE)
stopifnot(length(k) == 1); y[k] <- sub("U38X <- c(U38X, U46X)", "U38X <- c(U38X, U46X, U66X)", y[k], fixed = TRUE); stopifnot(grepl("U66X", y[k], fixed = TRUE))
stopifnot(!any(grepl("figures_v9\"", y[!startsWith(y, "#")], fixed = TRUE)))
eval(parse(text = y, encoding = "UTF-8"))
