# ============================================================
# U25f 第 6 项：汉字核对（v6）。读入 R/U25e_han_check.R（不改），只替换：核对对象改为 v6 的正文、补充材料与在线档案，并加入 v6 的新部分文件
#   （S11.3、S11.4、两份内部报告的英译、Table 1 v6）；作者占位除「[待确认…]」外，r8 另有「[待作者重写全文后逐句确认]」一类，统一按「[待…]」计为作者占位
#   报告仍写到 output_safe/U25e_han_check.txt（99_verify 的 V8f 读这个文件）。运行：Rscript --vanilla R/U25f_han_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25e_han_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'F0 <- c("manuscript/supplement_v5.md", "manuscript/online_archive_v5.md",', 'F0 <- c("manuscript/supplement_v6.md", "manuscript/online_archive_v6.md", "manuscript/tables_v6/Table1.md", "manuscript/_supp_parts/U25f_S11_3.md", "manuscript/_supp_parts/U25f_S11_4.md", "manuscript/_supp_parts/en/U31_ai_use_audit_en.md", "manuscript/_supp_parts/en/U33_vitaldb_caseid_scan_review_en.md",')
src <- gsub('"manuscript/manuscript_v5.md"', '"manuscript/manuscript_v6.md"', src, fixed = TRUE)
src <- gsub('manuscript/manuscript_v5.md：作者的「[待确认…]」占位', 'manuscript/manuscript_v6.md：作者的「[待…]」占位', src, fixed = TRUE)
src <- gsub('\\\\[待确认[^]]*\\\\]', '\\\\[待[^]]*\\\\]', src, fixed = TRUE)
src <- rep1(src, 'HAN <- "[\\\\x{4e00}-\\\\x{9fff}\\\\x{3400}-\\\\x{4dbf}]"; FWP <- "[\\\\x{3000}-\\\\x{303f}\\\\x{ff00}-\\\\x{ffef}]"',
            'HAN <- paste0("[", intToUtf8(0x4e00), "-", intToUtf8(0x9fff), intToUtf8(0x3400), "-", intToUtf8(0x4dbf), "]"); FWP <- paste0("[", intToUtf8(0x3000), "-", intToUtf8(0x303f), intToUtf8(0xff00), "-", intToUtf8(0xffef), "]")   # U25f：用 UTF-8 字符构造范围（新加入的全 ASCII 文件不会触发 PCRE 的 UTF 模式）')
src <- rep1(src, 'sprintf("U25e 汉字核对（%s；R/U25e_han_check.R）"', 'sprintf("U25f 汉字核对（%s；R/U25f_han_check.R，包装 R/U25e_han_check.R）"')
stopifnot(sum(grepl("[待[^]]*", src, fixed = TRUE)) == 2, !any(grepl("(manuscript|supplement|online_archive)_v5[.]md", src[!grepl("^#", src)])))   # 清单 md（STROBE_cohort_v5_completed.md）本次没有改版，照旧核对
eval(parse(text = src, encoding = "UTF-8"))
