# ============================================================
# U25c 第 4 项：重建补充材料 v4 → manuscript/supplement_v4.md（及 _supp_parts/numbering_map.csv、supplement_check.txt）
#   读入 R/U25b_supplement.R（不改），只替换后原样执行：
#     1. S1.2、S7–S9、S12 的来源改为第 3 项的英文译本（manuscript/_supp_parts/en/*_en.md；中文原文不动）；
#        S8.2、S9.2 改用第 2 项生成的精确计数版（U29b_checks_exact、U29c_lboot_diag_exact 的译本）
#     2. 表头「协变量水平｜情况」的译文去掉竖线（原译文含「|」，会把表格多分出一列）
#     3. S9 末尾加 S9.3：VitalDB 完整病例中 ASA 4–5 的直接计数（第 1b 项，_supp_parts/U25c_vdb_asa_exact.md）
#     4. 开头的版本说明、S1.2 的引言与 S3.6（内部报告的语言）改为 U25c 的写法，并说明 S12 代码摘录中的中文类别名与注释已译成英文
#   标题、加粗小标题与表头仍由原脚本的 TR / TRH 翻译；组装后用 R/U25c_translation_check.R final 核对全文没有汉字
#   不读取任何行级数据。运行：Rscript R/U25c_supplement.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_supplement.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'rd(file.path(PP, "U29_results_exact.md"))', 'rd(file.path(PP, "en", "U29_results_exact_en.md"))')
src <- rep1(src, 'u29b <- rd(file.path(OUT_DIR, "U29b_checks.md")); u29c <- rd(file.path(OUT_DIR, "U29c_lboot_diag.md")); dv <- rd("deviations.md")',
            'u29b <- rd(file.path(PP, "en", "U29b_checks_exact_en.md")); u29c <- rd(file.path(PP, "en", "U29c_lboot_diag_exact_en.md")); dv <- rd(file.path(PP, "en", "deviations_en.md"))')
src <- rep1(src, 'fil("supplement_S7_codes.md")', 'fil(file.path("_supp_parts", "en", "supplement_S7_codes_en.md"))')
src <- rep1(src, '`协变量水平｜情况` = "Covariate level | condition"', '`协变量水平｜情况` = "Covariate level: condition"')
src <- rep1(src, 'tr_lines(u29c[-1], base = 4), "",', paste0('tr_lines(u29c[-1], base = 4), "",\n  H3("S9.3", "Direct count of ASA physical status 4–5 among VitalDB complete cases"), "", rd(file.path(PP, "U25c_vdb_asa_exact.md")), "",'))
src <- rep1(src, 'Draft v4 (U25b, 23 October 2026).', 'Draft v4 (U25c, 24 October 2026).')
src <- rep1(src, "All entries of the project's deviation log (`deviations.md`), including", "All entries of the project's deviation log (`deviations.md`, translated into English; see S3.6), including")
S36_OLD <- 'Supplementary Material S1.2 (the deviation log) and S7–S9 reproduce internal reports written in Chinese. For this draft, their section headings, bold sub-headings and table headers were translated into English; the remaining text and all table contents are reproduced unchanged, and no number was altered. Numbers in S7–S9 are exact counts (the internal output convention of showing counts 1–10 as <11 is not applied), except in the two reports reproduced verbatim (S8.2 and S9.2), which keep <11.'
S36_NEW <- paste('Supplementary Material S1.2 (the deviation log), S7–S9 and the code excerpts in S12 reproduce internal records written in Chinese. For this draft they were translated into English, using a glossary that keeps terms consistent with the main text.',
                 'A scripted check confirmed that every line and every section of each translation contains exactly the same numbers as the Chinese original and that no Chinese text remains; the Chinese originals are kept unchanged in the project repository.',
                 'In the code excerpts of S12, Chinese category labels and comments were translated; the code in the repository uses the original labels.',
                 'Numbers in S7–S9 are exact counts (the internal output convention of showing counts 1–10 as <11 is not applied); the reports in S8.2 and S9.2 were regenerated with exact counts by their original scripts, and the bootstrap in S9.2 was rerun with the same seed and reproduced the registered results.')
src <- rep1(src, S36_OLD, S36_NEW)
eval(parse(text = src, encoding = "UTF-8"))
