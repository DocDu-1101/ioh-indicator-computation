# ============================================================
# U36 第 2 项：manuscript_v8.md、supplement_v8.md、online_archive_v8.md → manuscript/manuscript_v8.docx、supplement_v8.docx、online_archive_v8.docx（pandoc）
#   读入 R/U25g_build_docx.R 拼出的源代码（U25b 原脚本 + U25e、U25f、U25g 的替换；都不改），只把文件名与中间目录 v7 换成 v8（manuscript/_v8_build/）
#   正文中「Supplementary material」一节已在参考文献之后（md 中排好）；摘要、引言、参考文献、每张表与图注各从新页开始（原脚本的分页，每张表另起一页）
#   图不嵌入正文（图文件单独提交：manuscript/figures_v8）。只改排版，不改任何文字与数字。字号、行距由 R/U36_docx_format.ps1 处理（正文不加行号）
#   运行：Rscript --vanilla R/U36_build_docx.R [manuscript_v8 supplement_v8 online_archive_v8]
# ============================================================
u <- readLines("R/U25g_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); ONLY8 <- commandArgs(TRUE)
k <- grep("ONLY7 <- commandArgs(TRUE)", u, fixed = TRUE); stopifnot(length(k) == 1); u[k] <- sub("ONLY7 <- commandArgs(TRUE)", "ONLY7 <- character()", u[k], fixed = TRUE)
eval(parse(text = u[-length(u)], encoding = "UTF-8"))                               # 得到 U25g 替换之后的 src（不运行）
for (a in c("_v7_build", "manuscript_v7", "supplement_v7", "online_archive_v7")) src <- gsub(a, sub("7", "8", a), src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7|_v7_build", src)))
dir.create(file.path("manuscript", "_v8_build"), showWarnings = FALSE)
ONLY <- ONLY8
eval(parse(text = src, encoding = "UTF-8"))
