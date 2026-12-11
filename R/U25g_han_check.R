# ============================================================
# U25g 第 5 项：汉字核对（v7）。读入 R/U25f_han_check.R 拼出的源代码（R/U25e_han_check.R + U25f 的替换；都不改），再做 U25g 的替换：
#   核对对象改为 v7 的正文、补充材料、在线档案、Table 1 与清单（STROBE v7 的 md、S1 v7），并加入 v7 的新部分文件（U34、U35 的精确数版，A8 报告与偏离记录的英译）
#   正文中汉字只允许出现在作者占位「[待…]」与 Key Points 的中文说明行（指令第 1 节：照 r11 保留）中
#   报告仍写到 output_safe/U25e_han_check.txt（99_verify 的 V8f 读这个文件）。运行：Rscript --vanilla R/U25g_han_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U25f_han_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U25f 替换之后的 src（不运行）
KPNOTE <- "[首次投稿不要求，修回稿必须放在摘要正下方；先备好]"
stopifnot(sum(readLines("manuscript/manuscript_v7.md", encoding = "UTF-8", warn = FALSE) == KPNOTE) == 1)
src <- rep1(src, 'F0 <- c("manuscript/supplement_v6.md", "manuscript/online_archive_v6.md", "manuscript/tables_v6/Table1.md",',
            'F0 <- c("manuscript/supplement_v7.md", "manuscript/online_archive_v7.md", "manuscript/tables_v7/Table1.md", "manuscript/_supp_parts/U34_results_exact.md", "manuscript/_supp_parts/U35_results_exact.md", "manuscript/_supp_parts/en/U25g_A8_reports_en.md", "manuscript/_supp_parts/U25g_S1_checklist.md", "manuscript/checklists/_build/STROBE_cohort_v7_completed.md",')
src <- gsub('"manuscript/manuscript_v6.md"', '"manuscript/manuscript_v7.md"', src, fixed = TRUE)
src <- gsub('manuscript/manuscript_v6.md：作者的「[待…]」占位', 'manuscript/manuscript_v7.md：作者的「[待…]」占位与 Key Points 的中文说明行', src, fixed = TRUE)
i <- grep('ph <- gsub("\\\\[待[^]]*\\\\]", "", ms)', src, fixed = TRUE); stopifnot(length(i) == 1)
src[i] <- sub('ph <- gsub("\\\\[待[^]]*\\\\]", "", ms)', sprintf('ph <- gsub("\\\\[待[^]]*\\\\]", "", ms); ph[ms == "%s"] <- ""', KPNOTE), src[i], fixed = TRUE)   # U25g：Key Points 的中文说明行照 r11 保留
src <- rep1(src, 'sprintf("U25f 汉字核对（%s；R/U25f_han_check.R，包装 R/U25e_han_check.R）"', 'sprintf("U25g 汉字核对（%s；R/U25g_han_check.R，包装 R/U25f_han_check.R 与 R/U25e_han_check.R）"')
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v6[.]md|tables_v6", src[!grepl("^#", src)])))
eval(parse(text = src, encoding = "UTF-8"))
