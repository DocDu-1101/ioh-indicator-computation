# ============================================================
# U25f 第 6 项：manuscript_v6.md、supplement_v6.md、online_archive_v6.md → manuscript/manuscript_v6.docx、supplement_v6.docx、online_archive_v6.docx（pandoc）
#   读入 R/U25e_build_docx.R 拼出的源代码（U25b 原脚本 + U25e 的横向页与列宽；都不改），只把文件名与中间目录 v5 换成 v6（manuscript/_v6_build/）
#   只改排版，不改任何文字与数字。字号与列宽由 R/U25f_docx_format.ps1、R/U25f_docx_word.ps1 处理（由 U25e 的同名脚本只换文件名生成）
#   运行：Rscript --vanilla R/U25f_build_docx.R [manuscript_v6 supplement_v6 online_archive_v6]
# ============================================================
w <- readLines("R/U25e_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); ONLY6 <- commandArgs(TRUE)
eval(parse(text = w[-length(w)], encoding = "UTF-8"))                               # 得到 U25e 替换之后的 src（不运行）
for (a in c("_v5_build", "manuscript_v5", "supplement_v5", "online_archive_v5")) src <- gsub(a, sub("5", "6", a), src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v5|_v5_build", src)))
ONLY <- ONLY6
eval(parse(text = src, encoding = "UTF-8"))
