# ============================================================
# U19（2026-10-16）：用现有流程 08_build_docx.R 生成 manuscript.docx 与 supplement.docx（U19 指令第 7.3 条）
# 08_build_docx.R 是 R0 已跟踪文件，不修改；本脚本读取它的代码，只替换两处图清单（正文加 Figure 5；补充材料加 S6–S8），其余原样执行。
# 之后照原流程运行 08_docx_format.ps1、08_docx_check.ps1（manuscript、supplement），再运行 R/U19_docx_check.R
# ============================================================
code <- readLines("08_build_docx.R", encoding = "UTF-8")
rep1 <- function(code, old, new) { i <- grep(old, code, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); code[i] <- sub(old, new, code[i], fixed = TRUE); code }
code <- rep1(code, '"**Figure 4.**" = "output_safe/figures/Figure4_spec_curve.png|6.5in")',
             '"**Figure 4.**" = "output_safe/figures/Figure4_spec_curve.png|6.5in", "**Figure 5.**" = "manuscript/figures/Figure5_moduleF_heatmap.png|6.5in")')
code <- rep1(code, '"**Supplementary Figure S5.**" = "output_safe/figures/FigureS5_posthoc_forest.png|6.5in")',
             paste0('"**Supplementary Figure S5.**" = "output_safe/figures/FigureS5_posthoc_forest.png|6.5in", ',
                    '"**Supplementary Figure S6.**" = "manuscript/figures/FigureS6_moduleE_E3.png|6.5in", ',
                    '"**Supplementary Figure S7.**" = "manuscript/figures/FigureS7_moduleI_forest.png|6.5in", ',
                    '"**Supplementary Figure S8.**" = "manuscript/figures/FigureS8_moduleF_categories.png|6.5in")'))
eval(parse(text = code, encoding = "UTF-8"), envir = new.env())
