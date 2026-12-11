# ============================================================
# U66（R25；由 R/U64_build_docx.R 只换版本名得到）：supplement_v16.md、online_archive_v16.md → manuscript/*_v16.docx（pandoc）
#   同 R/U38_build_docx.R：读入 R/U25g_build_docx.R 拼出的源代码（都不改），只换文件名与中间目录（manuscript/_v16_build/）。排版规则同 v8c
#   之后：powershell -ExecutionPolicy Bypass -File R\U66_docx_format.ps1；R\U66_docx_word.ps1 -Name <名>（页码、PDF）
#   R25：只用于补充材料与在线档案（流程格式）；正文 v16 用投稿格式，由 R/U66_build_submission.R 生成，所以这里不接受 manuscript_v16（以免覆盖投稿版）
#   运行：Rscript --vanilla R/U66_build_docx.R supplement_v16 online_archive_v16
# ============================================================
u <- readLines("R/U25g_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)])); ONLY9b <- commandArgs(TRUE); stopifnot(length(ONLY9b) >= 1, all(ONLY9b %in% c("supplement_v16", "online_archive_v16")))
k <- grep("ONLY7 <- commandArgs(TRUE)", u, fixed = TRUE); stopifnot(length(k) == 1); u[k] <- sub("ONLY7 <- commandArgs(TRUE)", "ONLY7 <- character()", u[k], fixed = TRUE)
eval(parse(text = u[-length(u)], encoding = "UTF-8"))
NM <- c(`_v7_build` = "_v16_build", manuscript_v7 = "manuscript_v16", supplement_v7 = "supplement_v16", online_archive_v7 = "online_archive_v16")
for (a in names(NM)) src <- gsub(a, NM[[a]], src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v7|_v7_build", src)))
dir.create(file.path("manuscript", "_v16_build"), showWarnings = FALSE)
ONLY <- ONLY9b
# R25（U66）：补充材料 v16 多了 S11.9、S12.0 的 13 张表，宽表列宽函数（R/U25e_build_docx.R 拼出的 fix_widths）中 base::trimws 的 match.arg 在本机连续 4 次报 locked binding（R 的随机错误，
#   见 output_safe/U44_runs/logs/rand_errors.txt）。只在这里用一个不调用 match.arg 的同义函数代替（与 base::trimws 相同：sub(…, perl = TRUE) 去掉首尾的 [ \t\r\n]）；输出由两次生成的读回比较核对
trimws <- function(x, which = "both", whitespace = "[ \t\r\n]") { which <- which[1]; l <- function(s) sub(paste0("^", whitespace, "+"), "", s, perl = TRUE); r <- function(s) sub(paste0(whitespace, "+$"), "", s, perl = TRUE)
  if (which == "left") l(x) else if (which == "right") r(x) else r(l(x)) }
stopifnot(identical(trimws(c(" a b\t", "\n x ", "y")), base::trimws(c(" a b\t", "\n x ", "y"))))
eval(parse(text = src, encoding = "UTF-8"))
