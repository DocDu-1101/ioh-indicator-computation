# ============================================================
# U48（R18b，补充 02 第 2–3 节）：U46 的核对按稿件 v9b 重跑。读入 U46 的脚本（不改），只换核对对象（*_v9.md / *_v9.docx → v9b）、中间目录（_v9_build → _v9b_build）、
#   Word 报告（U46_docx_word_* → U48_docx_word_*）与报告文件名（U46_* → U48_*），检查内容与判断规则不变
#   han：R/U46_han_check.R（报告照旧写到 output_safe/U25e_han_check.txt；v9 的报告先另存为 _v9）；v44：R/U46_v44_check.R → output_safe/U48_v44_check.md；
#   ref：R/U46_ref_check.R → output_safe/U48_ref_check.md；wc：R/U46_wordcount.R → manuscript/_v9b_build/wordcount.txt
#   运行：Rscript --vanilla R/U48_reuse.R han | v44 | ref | wc
# ============================================================
a <- commandArgs(TRUE); stopifnot(length(a) == 1, a %in% c("han", "v44", "ref", "wc"))
f <- c(han = "R/U46_han_check.R", v44 = "R/U46_v44_check.R", ref = "R/U46_ref_check.R", wc = "R/U46_wordcount.R")[[a]]
if (a == "han" && !file.exists("output_safe/U25e_han_check_v9.txt")) stopifnot(file.copy("output_safe/U25e_han_check.txt", "output_safe/U25e_han_check_v9.txt"))
z <- readLines(f, encoding = "UTF-8", warn = FALSE); code <- !startsWith(z, "#")
SW <- c("manuscript_v9.md" = "manuscript_v9b.md", "supplement_v9.md" = "supplement_v9b.md", "online_archive_v9.md" = "online_archive_v9b.md",
        "_v9_build" = "_v9b_build", "U46_docx_word_" = "U48_docx_word_", "_v9.txt" = "_v9b.txt", "U46_v44_check.md" = "U48_v44_check.md", "U46_ref_check.md" = "U48_ref_check.md",
        "U46_supp_record.rds" = "U48_supp_record.rds", "U46 汉字核对" = "U48 汉字核对", "R/U46_han_check.R，包装" = "R/U48_reuse.R han，包装 R/U46_han_check.R、")
if (a == "han") SW <- c(SW, '"supplement_v8c.md", "online_archive_v8c.md", "manuscript_v8c.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8c", "v9"' =
                         '"supplement_v8c.md", "online_archive_v8c.md", "manuscript_v8c.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8c", "v9b"',
                         'readLines("manuscript/manuscript_v9.md"' = 'readLines("manuscript/manuscript_v9b.md"', "_v9_" = "_v9_")
N <- integer()
for (s in names(SW)) { N[s] <- sum(lengths(regmatches(z[code], gregexpr(s, z[code], fixed = TRUE)))); z[code] <- gsub(s, SW[[s]], z[code], fixed = TRUE) }
if (a == "v44") stopifnot(N[["manuscript_v9.md"]] >= 1, N[["supplement_v9.md"]] >= 1)
eval(parse(text = z, encoding = "UTF-8"))
