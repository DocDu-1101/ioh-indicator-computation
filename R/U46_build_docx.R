# ============================================================
# U46（R18 指令第 6 节第 1 项）：manuscript_v9.md、supplement_v9.md、online_archive_v9.md → manuscript/*_v9.docx（pandoc）
#   同 R/U38_build_docx.R：读入 R/U25g_build_docx.R 拼出的源代码（都不改），只换文件名与中间目录（manuscript/_v9_build/）。排版规则同 v8c
#   之后：powershell -ExecutionPolicy Bypass -File R\U46_docx_format.ps1；R\U46_docx_word.ps1 -Name <名>（页码、PDF）
#   运行：Rscript --vanilla R/U46_build_docx.R manuscript_v9 supplement_v9 online_archive_v9
# ============================================================
u <- readLines("R/U25g_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); ONLY9 <- commandArgs(TRUE); stopifnot(length(ONLY9) >= 1, all(ONLY9 %in% c("manuscript_v9", "supplement_v9", "online_archive_v9")))
k <- grep("ONLY7 <- commandArgs(TRUE)", u, fixed = TRUE); stopifnot(length(k) == 1); u[k] <- sub("ONLY7 <- commandArgs(TRUE)", "ONLY7 <- character()", u[k], fixed = TRUE)
eval(parse(text = u[-length(u)], encoding = "UTF-8"))
NM <- c(`_v7_build` = "_v9_build", manuscript_v7 = "manuscript_v9", supplement_v7 = "supplement_v9", online_archive_v7 = "online_archive_v9")
for (a in names(NM)) src <- gsub(a, NM[[a]], src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7|_v7_build", src)))
dir.create(file.path("manuscript", "_v9_build"), showWarnings = FALSE)
ONLY <- ONLY9
eval(parse(text = src, encoding = "UTF-8"))
