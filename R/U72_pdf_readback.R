# ============================================================
# U72（v18 试组装第 4、5 步「每个生成的 docx、PDF 都读回核对」）：补充材料与在线档案的 docx、PDF 读回 → output_safe/U72_pdf_readback.md
#   PDF：页数与 Word 量得的页数（output_safe/U72_docx_pages.txt 或链日志）相同；md 的每个标题（# 开头的行，去掉 Markdown 记号）按顺序出现在 PDF 文字中（去掉所有空白后比较）
#   docx：表格数（w:tbl）与 md 中的表格数相同；PDF 与 docx 的生成时间都晚于 md 的修改时间
#   只读稿件。运行：Rscript --vanilla R/U72_pdf_readback.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
MS <- "manuscript"; B <- file.path(MS, "_v18_build")
# 今晚（补充 04）：补充材料的 docx 与 PDF 沿用第 3 轮（b03），在线档案来自 b04，同一份链日志中取不全两者的页数；改为读各自的 Word 量度报告 output_safe/U72_docx_word_<名>.txt（断言报告晚于该 docx）
WF <- c(supplement_v18pre = file.path("output_safe", "U72_docx_word_supplement_v18pre.txt"), online_archive_v18pre = file.path("output_safe", "U72_docx_word_online_archive_v18pre.txt"))
WP <- vapply(names(WF), function(n) { x <- rd(WF[[n]]); l <- x[startsWith(x, paste0(n, ": pages="))]; stopifnot(length(l) == 1, file.mtime(WF[[n]]) > file.mtime(file.path(MS, paste0(n, ".docx")))); as.integer(sub("^[^=]*=([0-9]+);.*$", "\\1", l)) }, 0L)
LOGF <- paste(sprintf("`%s`", WF), collapse = "、")
nz <- function(s) gsub("[[:space:]]+", "", s)
clean <- function(h) { h <- sub("^#+ +", "", h); h <- gsub("\\*\\*|`|\\*", "", h); h <- gsub("\\[([^]]*)\\]\\([^)]*\\)", "\\1", h); h <- gsub("<[^>]+>", "", h); h }
R <- list(); OK <- TRUE
for (n in names(WP)) {
  md <- rd(file.path(MS, paste0(n, ".md"))); dx <- file.path(MS, paste0(n, ".docx")); pf <- file.path(B, paste0(n, ".pdf"))
  t <- pdftools::pdf_text(pf); np <- length(t); P <- nz(paste(t, collapse = ""))
  inf <- !grepl("^```", md); fence <- cumsum(!inf) %% 2 == 1; H <- md[grepl("^#{1,6} ", md) & !fence]; HC <- nz(clean(H))
  pos <- 1L; miss <- character()
  for (k in seq_along(HC)) { m <- regexpr(HC[k], substring(P, pos), fixed = TRUE); if (m < 0) miss <- c(miss, H[k]) else pos <- pos + as.integer(m) + nchar(HC[k]) - 1L }
  tdir <- tempfile("u72p_"); dir.create(tdir); utils::unzip(dx, files = "word/document.xml", exdir = tdir); X <- rdx(file.path(tdir, "word", "document.xml"))
  ntd <- length(gregexpr("<w:tbl>", X, fixed = TRUE)[[1]]) * (regexpr("<w:tbl>", X, fixed = TRUE) > 0)
  st <- which(startsWith(md, "|") & !startsWith(c("", md[-length(md)]), "|") & !fence); ntm <- length(st)
  tm <- file.mtime(c(file.path(MS, paste0(n, ".md")), dx, pf))
  ok <- np == WP[[n]] && !length(miss) && ntd == ntm && tm[2] > tm[1] && tm[3] > tm[1]; OK <- OK && ok
  R[[n]] <- c(sprintf("| `%s` | %s | %d / %d | %d / %d（未找到 %d） | %d / %d | %s | %s |", n, md5(pf), np, WP[[n]], length(HC) - length(miss), length(HC), length(miss), ntd, ntm,
    if (tm[2] > tm[1] && tm[3] > tm[1]) "是" else "**否**", if (ok) "PASS" else "**FAIL**"), if (length(miss)) paste0("  - 未按顺序找到的标题：", miss)) }
writeLines(c("# U72：补充材料与在线档案的 docx、PDF 读回核对（R/U72_pdf_readback.R 自动生成）", "",
  sprintf("生成：%s。结论：%s（Word 量得的页数取自 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), if (OK) "PASS" else "FAIL", LOGF), "",
  "| 文件 | PDF 的 MD5 | PDF 页数 / Word 量得 | md 标题在 PDF 中按顺序出现 | docx 表数 / md 表数 | docx 与 PDF 晚于 md | 结果 |", "|---|---|---|---|---|---|---|", unlist(R), "",
  sprintf("docx 的 MD5：%s", paste(sprintf("`%s.docx` %s", names(WP), md5(file.path(MS, paste0(names(WP), ".docx")))), collapse = "；"))), file.path("output_safe", "U72_pdf_readback.md"), useBytes = TRUE)
cat(sprintf("pdf readback %s\n", if (OK) "PASS" else "FAIL"))
