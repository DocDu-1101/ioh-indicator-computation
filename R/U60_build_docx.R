# ============================================================
# U60（R22b；由 R/U59_build_docx.R 只换版本名得到）：manuscript_v13.md、supplement_v13.md、online_archive_v13.md → manuscript/*_v13.docx（pandoc）
#   同 R/U38_build_docx.R：读入 R/U25g_build_docx.R 拼出的源代码（都不改），只换文件名与中间目录（manuscript/_v13_build/）。排版规则同 v8c
#   之后：powershell -ExecutionPolicy Bypass -File R\U60_docx_format.ps1；R\U60_docx_word.ps1 -Name <名>（页码、PDF）
#   R22b：只用于补充材料与在线档案（流程格式）；正文 v13 用投稿格式，由 R/U60_build_submission.R 生成，所以这里不接受 manuscript_v13（以免覆盖投稿版）
#   运行：Rscript --vanilla R/U60_build_docx.R supplement_v13 online_archive_v13
# ============================================================
u <- readLines("R/U25g_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); ONLY9b <- commandArgs(TRUE); stopifnot(length(ONLY9b) >= 1, all(ONLY9b %in% c("supplement_v13", "online_archive_v13")))
k <- grep("ONLY7 <- commandArgs(TRUE)", u, fixed = TRUE); stopifnot(length(k) == 1); u[k] <- sub("ONLY7 <- commandArgs(TRUE)", "ONLY7 <- character()", u[k], fixed = TRUE)
eval(parse(text = u[-length(u)], encoding = "UTF-8"))
NM <- c(`_v7_build` = "_v13_build", manuscript_v7 = "manuscript_v13", supplement_v7 = "supplement_v13", online_archive_v7 = "online_archive_v13")
for (a in names(NM)) src <- gsub(a, NM[[a]], src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7|_v7_build", src)))
dir.create(file.path("manuscript", "_v13_build"), showWarnings = FALSE)
ONLY <- ONLY9b
eval(parse(text = src, encoding = "UTF-8"))
