# ============================================================
# U25h 第 1 项：正文 v7 由 r12 重建 → manuscript/manuscript_v7.md 与 manuscript/_v7_build/wordcount.txt
#   读入 R/U25g_manuscript.R（不改），只把输入文件名 r11 换成 r12、MD5 断言换成 r12 的（指令第 1 节：脚本只改输入文件名和 MD5 断言）；
#   其余（只填 [CC]、A&A 的排列、Box S1 移入 S11.7 的核对、四项字数的算法）与 U25g 相同。r11 时的 v7 保留在 tag ms-draft-v7-pre 中
#   运行：Rscript --vanilla R/U25h_manuscript.R
# ============================================================
x <- readLines("R/U25g_manuscript.R", encoding = "UTF-8", warn = FALSE)
n1 <- sum(grepl("manuscript_v4_draft_r11.md", x, fixed = TRUE)); n2 <- sum(grepl("f27ba519afee8d380de983d54e468b4c", x, fixed = TRUE)); stopifnot(n1 >= 1, n2 >= 1)
x <- gsub("manuscript_v4_draft_r11.md", "manuscript_v4_draft_r12.md", x, fixed = TRUE); x <- gsub("f27ba519afee8d380de983d54e468b4c", "f9a486bd337d83cf1819b2e85a75691f", x, fixed = TRUE)
stopifnot(!any(grepl("r11|f27ba519", sub("   # .*$", "", x[!grepl("^#", x)]))))   # 行尾注释中的「r11」不影响运行
eval(parse(text = x, encoding = "UTF-8"))
