# ============================================================
# U25a（2026-10-21）：重跑 R15_docx_check.R（作者指令 U25a 第 6 步），写法同 R/U19_docx_check.R
# R15_docx_check.R 是 R0 已跟踪文件，不修改；本脚本读取它的代码，替换与 U19 包装相同的三处（图注键 Figure 1–5、Supplementary Figure S1–S8），
# 只把「Supplementary Material S…」引用的取数范围再扩到 S1–S23（U19 的写法 S(1[0-6]|[1-9]) 会把 S17–S23 截成 S1、S2，检查不到新增小节）；
# 报告首行注明是 U25a 包装运行。其余检查原样执行，输出仍为 output_safe/R15_docx_check.txt（99_verify V12c 读取）
# ============================================================
code <- readLines("R15_docx_check.R", encoding = "UTF-8")
rep1 <- function(code, old, new) { i <- grep(old, code, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); code[i] <- sub(old, new, code[i], fixed = TRUE); code }
code <- rep1(code, 'M <- check_doc("manuscript", paste0("Figure ", 1:4))', 'M <- check_doc("manuscript", paste0("Figure ", 1:5))')
code <- rep1(code, 'S <- check_doc("supplement", paste0("Supplementary Figure S", 1:5))', 'S <- check_doc("supplement", paste0("Supplementary Figure S", 1:8))')
code <- rep1(code, '"Supplementary Material S(10|[1-9])"', '"Supplementary Material S(2[0-3]|1[0-9]|[1-9])"')
code <- rep1(code, 'w("Word 文档核对（阶段 15）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))',
             'w("Word 文档核对（阶段 15）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "    （U25a 包装运行 R/U25a_docx_check.R：图注键同 U19 包装（Figure 1–5、Supplementary Figure S1–S8），补充材料小节引用扩展到 S1–S23；其余检查原样）")')
eval(parse(text = code, encoding = "UTF-8"), envir = globalenv())
