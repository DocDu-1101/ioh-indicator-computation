# ============================================================
# U37：supplement_v8b.md、online_archive_v8b.md → manuscript/supplement_v8b.docx、online_archive_v8b.docx（pandoc）；正文 docx 不重建（正文不改，仍为 manuscript_v8.docx）
#   读入 R/U25g_build_docx.R 拼出的源代码（都不改），只换文件名与中间目录（manuscript/_v8b_build/）。排版规则同 v8（R/U36_build_docx.R）
#   运行：Rscript --vanilla R/U37_build_docx.R supplement_v8b online_archive_v8b
# ============================================================
u <- readLines("R/U25g_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); ONLY8 <- commandArgs(TRUE); stopifnot(length(ONLY8) >= 1, all(ONLY8 %in% c("supplement_v8b", "online_archive_v8b")))
k <- grep("ONLY7 <- commandArgs(TRUE)", u, fixed = TRUE); stopifnot(length(k) == 1); u[k] <- sub("ONLY7 <- commandArgs(TRUE)", "ONLY7 <- character()", u[k], fixed = TRUE)
eval(parse(text = u[-length(u)], encoding = "UTF-8"))
NM <- c(`_v7_build` = "_v8b_build", manuscript_v7 = "manuscript_v8", supplement_v7 = "supplement_v8b", online_archive_v7 = "online_archive_v8b")
for (a in names(NM)) src <- gsub(a, NM[[a]], src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7|_v7_build", src)))
dir.create(file.path("manuscript", "_v8b_build"), showWarnings = FALSE)
ONLY <- ONLY8
eval(parse(text = src, encoding = "UTF-8"))
