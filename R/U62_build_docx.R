# ============================================================
# U62（R23；由 R/U60_build_docx.R 只换版本名得到）：supplement_v14.md、online_archive_v14.md → manuscript/*_v14.docx（pandoc）
#   同 R/U38_build_docx.R：读入 R/U25g_build_docx.R 拼出的源代码（都不改），只换文件名与中间目录（manuscript/_v14_build/）。排版规则同 v8c
#   之后：powershell -ExecutionPolicy Bypass -File R\U62_docx_format.ps1；R\U62_docx_word.ps1 -Name <名>（页码、PDF）
#   R23：只用于补充材料与在线档案（流程格式）；正文 v14 用投稿格式，由 R/U62_build_submission.R 生成，所以这里不接受 manuscript_v14（以免覆盖投稿版）
#   运行：Rscript --vanilla R/U62_build_docx.R supplement_v14 online_archive_v14
# ============================================================
u <- readLines("R/U25g_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); ONLY9b <- commandArgs(TRUE); stopifnot(length(ONLY9b) >= 1, all(ONLY9b %in% c("supplement_v14", "online_archive_v14")))
k <- grep("ONLY7 <- commandArgs(TRUE)", u, fixed = TRUE); stopifnot(length(k) == 1); u[k] <- sub("ONLY7 <- commandArgs(TRUE)", "ONLY7 <- character()", u[k], fixed = TRUE)
eval(parse(text = u[-length(u)], encoding = "UTF-8"))
NM <- c(`_v7_build` = "_v14_build", manuscript_v7 = "manuscript_v14", supplement_v7 = "supplement_v14", online_archive_v7 = "online_archive_v14")
for (a in names(NM)) src <- gsub(a, NM[[a]], src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7|_v7_build", src)))
dir.create(file.path("manuscript", "_v14_build"), showWarnings = FALSE)
ONLY <- ONLY9b
eval(parse(text = src, encoding = "UTF-8"))
