# ============================================================
# U38a：manuscript_v8c.md、supplement_v8c.md、online_archive_v8c.md → manuscript/*_v8c.docx（pandoc）；读入 R/U25g_build_docx.R 拼出的源代码（都不改），只换文件名与中间目录（manuscript/_v8c_build/）
#   读入 R/U25g_build_docx.R 拼出的源代码（都不改），只换文件名与中间目录（manuscript/_v8c_build/）。排版规则同 v8（R/U36_build_docx.R）
#   运行：Rscript --vanilla R/U38_build_docx.R manuscript_v8c supplement_v8c online_archive_v8c
# ============================================================
u <- readLines("R/U25g_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); ONLY8 <- commandArgs(TRUE); stopifnot(length(ONLY8) >= 1, all(ONLY8 %in% c("manuscript_v8c", "supplement_v8c", "online_archive_v8c")))
k <- grep("ONLY7 <- commandArgs(TRUE)", u, fixed = TRUE); stopifnot(length(k) == 1); u[k] <- sub("ONLY7 <- commandArgs(TRUE)", "ONLY7 <- character()", u[k], fixed = TRUE)
eval(parse(text = u[-length(u)], encoding = "UTF-8"))
NM <- c(`_v7_build` = "_v8c_build", manuscript_v7 = "manuscript_v8c", supplement_v7 = "supplement_v8c", online_archive_v7 = "online_archive_v8c")
for (a in names(NM)) src <- gsub(a, NM[[a]], src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7|_v7_build", src)))
dir.create(file.path("manuscript", "_v8c_build"), showWarnings = FALSE)
ONLY <- ONLY8
eval(parse(text = src, encoding = "UTF-8"))
