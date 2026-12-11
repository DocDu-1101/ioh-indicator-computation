# ============================================================
# U72（v18 试组装第 8 步）：汉字检查 → output_safe/U72_han_check.md
#   规则（v18 指令第 8 步）：试组装中汉字只许出现在 [待确认…]、[待定：…]、[v18：…] 之内；写明处数
#   对象：正文、补充材料、在线档案的 md、docx 与 PDF；STROBE、RECORD 清单 docx；图 1–3 的 PDF（图中文字）。投稿文件夹中的内部记录（图的来源与MD5.md、MD5.txt、summary）不算试组装的稿件
#   做法：md 逐行；docx 逐段（word/document.xml 各段的 w:t 相连）；PDF 每页文字去掉换行后相连。先找出允许的方括号（不跨段），再看其外有没有汉字
#   运行：Rscript --vanilla R/U72_han_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), intToUtf8(0xF900), "-", intToUtf8(0xFAFF), "]"); OK <- "\\[(?:待确认|待定：|v18：)[^\\]]*\\]"
unent <- function(t) { t <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
  m <- gregexpr("&#[0-9]+;", t); regmatches(t, m) <- lapply(regmatches(t, m), function(v) vapply(v, function(e) intToUtf8(as.integer(gsub("[&#;]", "", e))), "")); t }
docx_paras <- function(f) { td <- tempfile("u72h_"); dir.create(td); utils::unzip(f, files = "word/document.xml", exdir = td); x <- rdx(file.path(td, "word", "document.xml"))
  st <- as.integer(gregexpr("<w:p(?:>| (?![^>]*/>))", x, perl = TRUE)[[1]]); en <- as.integer(gregexpr("</w:p>", x, fixed = TRUE)[[1]]) + 5L; stopifnot(length(st) == length(en))
  P <- substring(x, st, en); vapply(P, function(p) unent(paste(gsub("<[^>]+>", "", regmatches(p, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", p, perl = TRUE))[[1]]), collapse = "")), "", USE.NAMES = FALSE) }
pdf_units <- function(f) { t <- pdftools::pdf_text(f); gsub("\\s*\n\\s*", "", paste(t, collapse = "\n")) }   # 各页相连（占位可能跨页）
KPNOTE <- "[首次投稿不要求，修回稿必须放在摘要正下方；先备好]"   # r30b 中 Key Points 的说明行：正文 md 须与 r30b 相同；投稿版 docx 与 PDF 不含 Key Points（另存为 KeyPoints_v18.md）
chk <- function(u) { okb <- unlist(regmatches(u, gregexpr(OK, u, perl = TRUE))); rest <- gsub(OK, "", u, perl = TRUE)
  c(allowed = length(okb), allowed_han = sum(grepl(HANX, okb)), han_chars_in = sum(lengths(regmatches(okb, gregexpr(HANX, okb)))), han_out = sum(lengths(regmatches(rest, gregexpr(HANX, rest))))) }
MS <- "manuscript"; B <- file.path(MS, "_v18_build")
F <- c(
  md_main = file.path(MS, "manuscript_v18pre.md"), md_supp = file.path(MS, "supplement_v18pre.md"), md_arch = file.path(MS, "online_archive_v18pre.md"),
  docx_main = file.path(MS, "manuscript_v18pre.docx"), docx_supp = file.path(MS, "supplement_v18pre.docx"), docx_arch = file.path(MS, "online_archive_v18pre.docx"),
  docx_strobe = file.path(MS, "checklists", "STROBE_cohort_v18_completed.docx"), docx_record = file.path(MS, "checklists", "RECORD_v18_completed.docx"),
  pdf_main = file.path(B, "manuscript_v18pre.pdf"), pdf_supp = file.path(B, "supplement_v18pre.pdf"), pdf_arch = file.path(B, "online_archive_v18pre.pdf"),
  pdf_fig1 = file.path(MS, "figures_v17", "Figure1.pdf"), pdf_fig2 = file.path(MS, "figures_v10", "Figure2.pdf"), pdf_fig3 = file.path(MS, "figures_v16", "Figure3.pdf"))
stopifnot(all(file.exists(F)))
NKP <- 0L
R <- t(vapply(names(F), function(k) { f <- F[[k]]; u <- if (startsWith(k, "md_")) rd(f) else if (startsWith(k, "docx_")) docx_paras(f) else pdf_units(f)
  if (k == "md_main") { NKP <<- sum(u == KPNOTE); u <- u[u != KPNOTE] }; chk(u) }, c(allowed = 0, allowed_han = 0, han_chars_in = 0, han_out = 0)))
stopifnot(NKP == 1)
okall <- all(R[, "han_out"] == 0)
writeLines(c("# U72：试组装的汉字检查（R/U72_han_check.R 自动生成）", "", sprintf("生成：%s。规则：汉字只许出现在 [待确认…]、[待定：…]、[v18：…] 之内（v18 指令第 8 步）。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("结论：%s", if (okall) "PASS（所有文件中，方括号之外没有汉字）" else "FAIL"), "",
  sprintf("例外（单独列出）：正文 md 中 Key Points 的说明行「%s」%d 行（r30b 原有；正文 md 须与 r30b 相同；投稿版 docx 与 PDF 不含 Key Points，Key Points 另存为 manuscript/KeyPoints_v18.md）", KPNOTE, NKP), "",
  "| 文件 | MD5 | 允许的方括号（处） | 其中含汉字的（处） | 方括号内的汉字（个） | 方括号之外的汉字（个） |", "|---|---|---|---|---|---|",
  sprintf("| `%s` | %s | %d | %d | %d | %s |", F, md5(F), R[, "allowed"], R[, "allowed_han"], R[, "han_chars_in"], ifelse(R[, "han_out"] == 0, "0", paste0("**", R[, "han_out"], "**")))),
  file.path("output_safe", "U72_han_check.md"), useBytes = TRUE)
cat(sprintf("han check %s; files %d; outside %d\n", if (okall) "PASS" else "FAIL", length(F), sum(R[, "han_out"])))
