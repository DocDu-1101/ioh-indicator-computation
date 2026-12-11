# ============================================================
# U19（2026-10-16）：重跑 R15_figure_check.R（99_verify V12b 要求图的核对报告晚于正文与补充材料）
# R15_figure_check.R 是 R0 已跟踪文件，不修改；本脚本读取它的代码，只改一项：
#   B.abs.presd 原要求 Abstract 的 Results 段写出规格曲线预设汇总「(1.19, P = 0.077)」。作者定稿的新 Abstract（草稿 §3.3，逐字使用）按字数
#   不再列规格曲线汇总（草稿 §3.3 注：移到 Results 正文保留），因此改为：Abstract 若写出规格曲线的中位 OR，须与 all_presd 一致；
#   Results 正文中的完整预设汇总仍由原有的上一项（三处数字逐一核对）检查。报告首行注明是 U19 包装运行。其余检查原样执行
# 输出仍为 output_safe/R15_figure_check.txt
# ============================================================
code <- readLines("R15_figure_check.R", encoding = "UTF-8")
i <- grep('ok("B.abs.presd", "摘要中的预设汇总与 all_presd 一致",', code, fixed = TRUE); stopifnot(length(i) == 1)
old <- '   grepl(sprintf("(%s, P = %s)", f2(pre$median_or), sprintf("%.3f", pre$p_median)), ms[grep("^\\\\*\\\\*Results:\\\\*\\\\*", ms)], fixed = TRUE))'
if (code[i + 1] != old) stop("B.abs.presd 的代码与预期不符")
code[i] <- 'ok("B.abs.presd", "摘要中的预设汇总与 all_presd 一致（U19：Abstract 不再列规格曲线汇总时，只要求不出现与 all_presd 不符的中位 OR）",'
code[i + 1] <- paste0('   { a <- ms[grep("^\\\\*\\\\*Results:\\\\*\\\\*", ms)]; !grepl("median OR|specification", a, ignore.case = TRUE) || ',
                      'grepl(sprintf("(%s, P = %s)", f2(pre$median_or), sprintf("%.3f", pre$p_median)), a, fixed = TRUE) })')
j <- grep('w("', code, fixed = TRUE)[1]
code[j] <- sub('w("', 'w("（U19 包装运行 R/U19_figure_check.R：B.abs.presd 一项按作者定稿的新 Abstract 调整，见脚本说明）\n", "', code[j], fixed = TRUE)
eval(parse(text = code, encoding = "UTF-8"), envir = globalenv())
