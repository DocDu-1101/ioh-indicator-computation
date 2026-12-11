# ============================================================
# U19（2026-10-16）：重跑 R15_docx_check.R（U19 指令第 7.3 条），图注键扩展到新图
# R15_docx_check.R 是 R0 已跟踪文件，不修改；本脚本读取它的代码，只替换：正文图注键 Figure 1–4 → 1–5；补充图注键 S1–S5 → S1–S8；
# 「Supplementary Material S…」引用的取数范围 S1–S10 → S1–S16（原写法会把 S11–S16 截成 S1）；报告首行注明是 U19 包装运行。其余检查原样执行，
# 输出仍为 output_safe/R15_docx_check.txt（99_verify V12c 读取）
# ============================================================
code <- readLines("R15_docx_check.R", encoding = "UTF-8")
rep1 <- function(code, old, new) { i <- grep(old, code, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); code[i] <- sub(old, new, code[i], fixed = TRUE); code }
code <- rep1(code, 'M <- check_doc("manuscript", paste0("Figure ", 1:4))', 'M <- check_doc("manuscript", paste0("Figure ", 1:5))')
code <- rep1(code, 'S <- check_doc("supplement", paste0("Supplementary Figure S", 1:5))', 'S <- check_doc("supplement", paste0("Supplementary Figure S", 1:8))')
code <- rep1(code, '"Supplementary Material S(10|[1-9])"', '"Supplementary Material S(1[0-6]|[1-9])"')
code <- rep1(code, 'w("Word 文档核对（阶段 15）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))',
             'w("Word 文档核对（阶段 15）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "    （U19 包装运行 R/U19_docx_check.R：图注键扩展到 Figure 1–5、Supplementary Figure S1–S8，补充材料小节引用扩展到 S1–S16；其余检查原样）")')
eval(parse(text = code, encoding = "UTF-8"), envir = globalenv())
