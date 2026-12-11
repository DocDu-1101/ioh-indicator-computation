# ============================================================
# U36 第 1 项：稿件 v8 的图 → manuscript/figures_v8/（PNG 300 dpi；PDF 嵌入字体；TIFF 500 dpi LZW）；核对报告 → output_safe/U36_figure_check.md
#   读入 R/U25e_figures.R 拼出的源代码（U25b + U29d、U25d、U25e 的替换；都不改），再做 U36 的替换与增加（不做任何新分析，数字全部由脚本从结果文件读出）：
#   1. Figure 1：分面 A（时间线）、B（选择流程）的标题与图注一致；时间线上偏技术性的标签缩短（事实不变，见 U36_progress）
#   2. 原 Figure 2（2 × 2 × 2 析因实验）原样改存为补充材料的 Figure S11.1a；新 Figure 2 = 三分类堆叠条形图：
#      A 三个研究队列（模块 M 第 4 项，规格组合，>15，v3-real-r1）；B U35 的两个全库人群，第 1 种与第 5 种实现方式（U35_results_exact.md 的表 B）；
#      数字由脚本读出，并与指令第 1 节列出的数字断言核对；两库分面分开，不放在同一个轴上
#   3. 补充材料 Figure S11.6a：U35 六种实现方式的三分类（两个库各一面）
#   4. 原 Figure 3（6 个分面）原样改存为补充材料的 Figure S12.1a；新 Figure 3 = 其中 4 个分面（A 确认队列主要对比；B 确认队列次要对比；C 发现队列次要对比；D VitalDB 次要对比）
#   5. Figure 4 与 Figure S10.5a 的内容不变；图中文字按正文的美式拼写（Standardized、return to the operating room）
#   6. 三类的颜色在黑白打印时可以区分（深灰、浅灰、白色，带黑色边框）；按最终宽度检查字号（报告）
#   运行：Rscript R/U36_figures.R
# ============================================================
U25E_FIG_NO_RUN <- TRUE; source("R/U25e_figures.R"); rm(U25E_FIG_NO_RUN)
src <- u25e_fig_src(od = 'file.path("manuscript", "figures_v8")')
r1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
# 1. Figure 1
src <- r1(src, 'title = "A  Study timeline (dates from the git repository and the deviation log)"', 'title = "A  Study timeline"')
src <- r1(src, 'title = "B  Cohorts"', 'title = "B  Selection of the cohorts"')
src <- r1(src, '"Post hoc analyses U23–U26"', '"Post hoc analyses"')
src <- r1(src, '"Outcomes linked\\n(double run)"', '"Outcomes linked\\n(two independent runs)"')
src <- r1(src, 'y = c(1.6, -1.6, 1.6, -1.6, 2.0, 0.8, 2.5, -1.6),', 'y = c(1.6, -1.6, 1.6, -1.6, 1.5, -0.8, 2.5, -1.6), dx = c(0, 0, 0, 0, 0, -0.3, 0, 0),')   # 字号放大后标签互不重叠（只改位置）
src <- r1(src, 'geom_label(aes(x = date, y = y, label = label, colour = col)', 'geom_label(aes(x = date + dx, y = y, label = label, colour = col)')
src <- r1(src, 'paste0("With a gastrointestinal cancer diagnosis\\n"', 'paste0("With a gastrointestinal\\ncancer diagnosis\\n"')                                    # 长标签换行（文字不变）
src <- r1(src, 'paste0("Excluding bariatric, transplant and donor operations\\n"', 'paste0("Excluding bariatric, transplant\\nand donor operations\\n"')
src <- r1(src, 'save_fig("Figure1", 9, 9.5,', paste0('bump <- function(p, s) { for (k in seq_along(p$layers)) if (inherits(p$layers[[k]]$geom, c("GeomText", "GeomLabel"))) p$layers[[k]]$aes_params$size <- s; p }   # U36：按最终宽度加大字号（内容不变）\n',
  'p1a <- bump(p1a, 3.3) + theme(text = element_text(size = 12.5), axis.text.x = element_text(size = 10), plot.title = element_text(size = 13, face = "bold")); p1b <- bump(p1b, 3.3) + theme(text = element_text(size = 12.5), axis.text.x.top = element_text(face = "bold", size = 11.5), plot.title = element_text(size = 13, face = "bold"))\n',
  'save_fig("Figure1", FW[["Figure1"]], 9.5,'))
# 2. 原 Figure 2 → Figure S11.1a（内容不变）
src <- r1(src, 'save_fig("Figure2", 9, 4.2, function() print(p2))', paste0('p2 <- p2 + theme(text = element_text(size = 12.5)) + labs(x = paste(strwrap(p2$labels$x, 56), collapse = "\n"))   # U36：嵌入宽度下的字号（内容不变）\n',
  'save_fig("FigureS11_1a", FW[["FigureS11_1a"]], 5.2, function() print(p2))'))
# 4. 原 Figure 3 → Figure S12.1a（内容不变）；5. 拼写
src <- r1(src, "save_fig(\"Figure3\", 9, sum(HT4), function() { grid.newpage();", "save_fig(\"FigureS12_1a\", FW[[\"FigureS12_1a\"]], sum(HT4), function() { grid.newpage();")
src <- r1(src, 'x = "Standardised risk of prolonged stay or death, % (95% CI)"', 'x = "Standardized risk of prolonged stay or death, % (95% CI)"')
src <- r1(src, '"CH3b: return to theatre (O3)"', '"CH3b: return to the operating room (O3)"')
NEW <- readLines("R/U36_figures_new.R", encoding = "UTF-8", warn = FALSE)        # 新图与字号报告（单独成文件，便于阅读）
src <- r1(src, "# ---------- 读取的文件清单 ----------", paste(c(NEW, "# ---------- 读取的文件清单 ----------"), collapse = "\n"))
src <- r1(src, 'writeLines(c("# Figure 1–4 与 Figure S10.5a 读取的文件（R/U25e_figures.R 自动生成；稿件 v5 的编号）", "",',
          'writeLines(c("# 稿件 v8 的图读取的文件（R/U36_figures.R 自动生成）", "", "- **Figure 2（v8）：** M_<C|R0|VDB>_item4.csv（v3-real-r1）；manuscript/_supp_parts/U35_results_exact.md 表 B", "- **Figure S11.6a：** manuscript/_supp_parts/U35_results_exact.md 表 B", "- **Figure 3（v8）与 Figure S12.1a：** 同下「Figure 3（v5）」；**Figure S11.1a：** 同 v4 的 Figure 2", "",')
FW <- c(Figure1 = 9, FigureS11_1a = 9, FigureS12_1a = 9)                          # 设计宽度（英寸）；新图的宽度写在 R/U36_figures_new.R 中
eval(parse(text = src, encoding = "UTF-8"))
