# ============================================================
# U38a 第 13 项：稿件 v8c 的图 → manuscript/figures_v8c/；核对报告 → output_safe/U38_figure_check.md
#   读入 R/U36_figures.R（不改），只做：输出目录改为 figures_v8c；新图部分改读 R/U38_figures_new.R（字号加大）；
#   Figure 1 加大字号，流程框中较长的标签换行、行距加大（文字不变）；Figure 4 加大字号（内容不变）。
#   要求（作者未核实 A&A 的最小字号，按保守做法）：正文 Figure 1–4 按最终印刷宽度（6.75 英寸）最小字号不低于 8 pt；补充材料的图（6.3 英寸）不低于 7 pt
#   运行：Rscript R/U38_figures.R
# ============================================================
x <- readLines("R/U36_figures.R", encoding = "UTF-8", warn = FALSE)
r1x <- function(a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <<- sub(a, b, x[i], fixed = TRUE) }
r1x("src <- u25e_fig_src(od = 'file.path(\"manuscript\", \"figures_v8\")')", "src <- u25e_fig_src(od = 'file.path(\"manuscript\", \"figures_v8c\")')")
r1x('NEW <- readLines("R/U36_figures_new.R"', 'NEW <- readLines("R/U38_figures_new.R"')
r1x("bump(p1a, 3.3) + theme(text = element_text(size = 12.5), axis.text.x = element_text(size = 10), plot.title = element_text(size = 13, face = \"bold\"))",
    "bump(p1a, 3.8) + theme(text = element_text(size = 13.6), axis.text.x = element_text(size = 10.9), plot.title = element_text(size = 14, face = \"bold\"))")
r1x("bump(p1b, 3.3) + theme(text = element_text(size = 12.5), axis.text.x.top = element_text(face = \"bold\", size = 11.5), plot.title = element_text(size = 13, face = \"bold\"))",
    "bump(p1b, 3.8) + theme(text = element_text(size = 13.6), axis.text.x.top = element_text(face = \"bold\", size = 12), plot.title = element_text(size = 14, face = \"bold\"))")
r1x("'save_fig(\"Figure1\", FW[[\"Figure1\"]], 9.5,'", "'save_fig(\"Figure1\", FW[[\"Figure1\"]], 11.5,'")
# 在 U36 的替换之后、运行之前，对作图源代码 src 再做 U38 的替换（流程框换行与行距；Figure 4 的字号）
U38X <- c(
  'src <- gsub(\'paste0("No dialysis or end-stage kidney disease\\\\n"\', \'paste0("No dialysis or end-stage\\\\nkidney disease\\\\n"\', src, fixed = TRUE)',
  'src <- r1(src, \'paste0("Excluding outpatient surgery; age ≥18 yr\\\\n"\', \'paste0("Excluding outpatient surgery;\\\\nage ≥18 yr\\\\n"\')',
  'src <- r1(src, \'sprintf("Excluding patients with ≥2 operations\\\\n%s"\', \'sprintf("Excluding patients\\\\nwith ≥2 operations\\\\n%s"\')',
  'src <- r1(src, \'sprintf("Discovery cohort\\\\n%s patients (first eligible operation)"\', \'sprintf("Discovery cohort\\\\n%s patients\\\\n(first eligible operation)"\')',
  'src <- r1(src, \'sprintf("Confirmation cohort\\\\n%s patients (first eligible operation)"\', \'sprintf("Confirmation cohort\\\\n%s patients\\\\n(first eligible operation)"\')',
  'src <- r1(src, \'BOX[, k := seq_len(.N), by = x][, y := -(k - 1) * 1.15]\', \'BOX[, k := seq_len(.N), by = x][, y := -(k - 1) * 1.4]\')',
  'src <- r1(src, \'AR <- BOX[, .(y0 = y[-.N] - .38, y1 = y[-1] + .38), by = x]\', \'AR <- BOX[, .(y0 = y[-.N] - .5, y1 = y[-1] + .5), by = x]\')',
  'src <- r1(src, \'save_fig("FigureS10_5a", 6.5, 3.4, function() print(pS))\', \'pS <- pS + theme(text = element_text(size = 9.5), axis.text.y = element_text(size = 8)); save_fig("FigureS10_5a", 6.5, 3.6, function() print(pS))\')',
  'src <- r1(src, \'save_fig("Figure4", 7.5, 4.6, function() print(p3))\', \'p3 <- p3 + theme(text = element_text(size = 11.2), axis.text.x = element_text(size = 9), axis.text.y = element_text(size = 9), legend.text = element_text(size = 9)); save_fig("Figure4", 7.5, 5.4, function() print(p3))\')')
k <- grep("^FW <- c\\(Figure1 = 9", x); stopifnot(length(k) == 1)
x <- append(x, U38X, after = k - 1)
x[1:6] <- x[1:6]                                                                    # 头部注释照旧（U36 的说明）
eval(parse(text = x, encoding = "UTF-8"))
