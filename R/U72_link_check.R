# ============================================================
# U72（v18 试组装补充 03 第二节 2、第三节 3）：网址的核对 → output_safe/U72_link_check.md
#   1. 投稿版正文的 docx 与 PDF（以及补充材料、在线档案的 docx 与 PDF）中的外部链接：docx 读 word/_rels/document.xml.rels 的外部链接与 document.xml 中的 HYPERLINK 域；
#      PDF 读未压缩部分与 FlateDecode 流（含对象流）中的 /URI。凡指向 measures.mpog.org 的链接，目标必须恰好是 https://measures.mpog.org/Spec/Public/34（补充 03 第二节 2）
#   2. 正文 md 中文献 5：网址只到 /34 为止，其后是句点与说明句
#   3. 补充材料与在线档案 md 中出现 measures.mpog.org 的每一处：所在的节、句子的开头几个词、网址的写法（只列，不改）
#   只读稿件。运行：Rscript --vanilla R/U72_link_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
MS <- "manuscript"; B <- file.path(MS, "_v18_build"); WANT <- "https://measures.mpog.org/Spec/Public/34"
docx_links <- function(f) { td <- tempfile("u72l_"); dir.create(td); utils::unzip(f, exdir = td)
  rl <- file.path(td, "word", "_rels", "document.xml.rels"); R <- if (file.exists(rl)) rdx(rl) else ""
  rels <- regmatches(R, gregexpr("<Relationship [^>]*>", R))[[1]]; ext <- rels[grepl("TargetMode=\"External\"", rels) & grepl("/hyperlink\"", rels)]
  t1 <- sub("^.*Target=\"([^\"]*)\".*$", "\\1", ext); X <- rdx(file.path(td, "word", "document.xml"))
  t2 <- sub("^.*HYPERLINK +\"([^\"]*)\".*$", "\\1", unlist(regmatches(X, gregexpr("HYPERLINK +\"[^\"]*\"", X)))); gsub("&amp;", "&", c(t1, t2), fixed = TRUE) }
pdf_links <- function(f) { r <- readBin(f, "raw", file.size(f)); out <- character()
  grab <- function(z) { p <- grepRaw("/URI", z, all = TRUE, fixed = TRUE); vapply(p, function(i) { s <- rawToChar(z[i:min(length(z), i + 400)][z[i:min(length(z), i + 400)] != as.raw(0)]); sub("^/URI *\\(([^)]*)\\).*$", "\\1", s) }, "") }
  out <- c(out, grab(r)); ps <- grepRaw("stream", r, all = TRUE, fixed = TRUE); nflate <- 0L
  for (i in ps) { if (i > 3 && identical(rawToChar(r[(i - 3):(i - 1)]), "end")) next; j <- i + 6L; if (r[j] == as.raw(13)) j <- j + 1L; if (r[j] == as.raw(10)) j <- j + 1L
    e <- grepRaw("endstream", r, offset = j, fixed = TRUE); if (!length(e)) next; d <- tryCatch(memDecompress(r[j:(e - 1L)], type = "gzip"), error = function(err) NULL)
    if (!is.null(d)) { nflate <- nflate + 1L; out <- c(out, grab(d)) } }
  attr(out, "nflate") <- nflate; out }
F <- c(docx_main = file.path(MS, "manuscript_v18pre.docx"), pdf_main = file.path(B, "manuscript_v18pre.pdf"), docx_supp = file.path(MS, "supplement_v18pre.docx"), pdf_supp = file.path(B, "supplement_v18pre.pdf"),
  docx_arch = file.path(MS, "online_archive_v18pre.docx"), pdf_arch = file.path(B, "online_archive_v18pre.pdf")); stopifnot(all(file.exists(F)))
LK <- lapply(names(F), function(k) if (startsWith(k, "docx_")) docx_links(F[[k]]) else pdf_links(F[[k]])); names(LK) <- names(F)
mp <- lapply(LK, function(v) unique(v[grepl("measures.mpog.org", v, fixed = TRUE)])); ok_link <- all(vapply(mp, function(v) all(v == WANT), TRUE))
# 正文 md：文献 5
M <- rd(file.path(MS, "manuscript_v18pre.md")); k5 <- which(startsWith(M, "5. Multicenter Perioperative Outcomes Group. BP-03:")); stopifnot(length(k5) == 1)
ok5 <- endsWith(M[k5], paste0(WANT, ". Sign-in required when checked on November 15, 2026.")) && sum(lengths(regmatches(M, gregexpr("measures.mpog.org", M, fixed = TRUE)))) == 1
# 补充材料与在线档案：每一处
occ <- function(f, lab) { x <- rd(f); h <- ""; r <- list(); for (i in seq_along(x)) { if (grepl("^#+ ", x[i])) h <- sub("^#+ ", "", x[i])
    if (grepl("measures.mpog.org", x[i], fixed = TRUE)) { ss <- unlist(strsplit(x[i], "(?<=[.;]) (?=[A-Z(*\\[])|\\s\\|\\s", perl = TRUE)); ss <- ss[grepl("measures.mpog.org", ss, fixed = TRUE)]
      for (s in ss) { u <- sub("[.,;:]+$", "", regmatches(s, gregexpr("(?:https?://)?measures\\.mpog\\.org[^ )\"`|,;]*", s, perl = TRUE))[[1]]); w <- unlist(strsplit(trimws(gsub("[*`]", "", s)), " +"))   # u：网址末尾的标点属于句子，去掉
        r[[length(r) + 1]] <- sprintf("| %s | %d | %s | %s | %s |", lab, i, substr(h, 1, 70), paste(head(w, 8), collapse = " "), if (length(u)) paste(sprintf("`%s`", u), collapse = "、") else "（只写域名）") } } }; unlist(r) }
OC <- c(occ(file.path(MS, "supplement_v18pre.md"), "补充材料"), occ(file.path(MS, "online_archive_v18pre.md"), "在线档案"))
okall <- ok_link && ok5
writeLines(c("# U72：网址的核对（R/U72_link_check.R 自动生成；补充 03 第二节 2、第三节 3）", "", sprintf("生成：%s。结论：%s", format(Sys.time(), "%Y-%m-%d %H:%M"), if (okall) "PASS" else "FAIL"), "",
  sprintf("- 正文 md 文献 5：网址只到 `/34` 为止，其后是「. Sign-in required when checked on November 15, 2026.」；正文中 measures.mpog.org 只此 1 处：%s", if (ok5) "是" else "**否**"),
  "- Word 与 PDF 中的外部链接（凡指向 measures.mpog.org 的，目标必须恰好是 `https://measures.mpog.org/Spec/Public/34`）：", "",
  "| 文件 | MD5 | 外部链接数 | 指向 measures.mpog.org 的链接目标 | 结果 |", "|---|---|---|---|---|",
  sprintf("| `%s` | %s | %d%s | %s | %s |", F, md5(F), lengths(LK), vapply(names(LK), function(k) if (startsWith(k, "pdf_")) sprintf("（另解压 FlateDecode 流 %d 个）", attr(LK[[k]], "nflate")) else "", ""),
    vapply(mp, function(v) if (length(v)) paste(sprintf("`%s`", v), collapse = "、") else "没有", ""), ifelse(vapply(mp, function(v) all(v == WANT), TRUE), "PASS", "**FAIL**")), "",
  sprintf("## 补充材料与在线档案中 measures.mpog.org 的每一处（%d 处；只列，不改，由 Claude 定）", length(OC)), "", "| 文件 | md 行 | 所在的节 | 句子的开头几个词 | 网址的写法 |", "|---|---|---|---|---|", OC),
  file.path("output_safe", "U72_link_check.md"), useBytes = TRUE)
cat(sprintf("link check %s; links %s; mpog occurrences %d\n", if (okall) "PASS" else "FAIL", paste(lengths(LK), collapse = "/"), length(OC)))
