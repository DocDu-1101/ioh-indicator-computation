# ============================================================
# U25e 第 5 项：manuscript_v5.md、supplement_v5.md、online_archive_v5.md → manuscript/manuscript_v5.docx、supplement_v5.docx、online_archive_v5.docx（pandoc）
#   读入 R/U25b_build_docx.R（不改），把 v4 的文件名与中间目录换成 v5（manuscript/_v5_build/），补充材料的做法同样用于在线档案，并加一步：
#   宽表（超过 6 列，指令第 1 项）：所在的一段（表题、表、紧随的表注；紧挨在前面的小标题一并）放进横向页——在其前后插入分节符
#   （OOXML 段落属性 sectPr：前一节为纵向，宽表一节为横向、左右页边距 0.5 英寸）。字号与列宽由 R/U25e_docx_word.ps1 在 Word 中处理并逐格测量是否换行
#   只改排版，不改任何文字与数字。运行：Rscript --vanilla R/U25e_build_docx.R
# ============================================================
src <- readLines("R/U25b_build_docx.R", encoding = "UTF-8", warn = FALSE)
r1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- gsub("_v4_build", "_v5_build", src, fixed = TRUE); src <- gsub("manuscript_v4", "manuscript_v5", src, fixed = TRUE); src <- gsub("supplement_v4", "supplement_v5", src, fixed = TRUE)
LAND <- c(
  "# ---------- U25e：宽表放进横向页 ----------",
  "SECT_P <- '<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/><w:pgMar w:top=\"1440\" w:right=\"1800\" w:bottom=\"1440\" w:left=\"1800\" w:header=\"720\" w:footer=\"720\" w:gutter=\"0\"/><w:cols w:space=\"720\"/></w:sectPr></w:pPr></w:p>'",
  "SECT_L <- '<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"15840\" w:h=\"12240\" w:orient=\"landscape\"/><w:pgMar w:top=\"1080\" w:right=\"720\" w:bottom=\"1080\" w:left=\"720\" w:header=\"720\" w:footer=\"720\" w:gutter=\"0\"/><w:cols w:space=\"720\"/></w:sectPr></w:pPr></w:p>'",
  "WIDE <- list(); WIDTHS <- list()",
  "landscape <- function(x, nm) {",
  "  f <- fence(x); tb <- grepl(\"^[|]\", x) & !f; st <- which(tb & !c(FALSE, tb[-length(tb)])); en <- which(tb & !c(tb[-1], FALSE))",
  "  nc <- vapply(st, function(i) length(strsplit(sub(\"^[|]\", \"\", sub(\"[|] *$\", \"\", x[i])), \"|\", fixed = TRUE)[[1]]), 0L)",
  "  isH <- grepl(\"^#+ \", x) & !f; prev_ne <- function(i) { j <- i - 1; while (j >= 1 && !nzchar(x[j])) j <- j - 1; j }; next_ne <- function(i) { j <- i + 1; while (j <= length(x) && !nzchar(x[j])) j <- j + 1; j }",
  "  B <- lapply(which(nc > 6), function(k) { a <- st[k]; b <- en[k]; p <- prev_ne(a); if (p >= 1 && startsWith(x[p], \"**\") && !isH[p] && !tb[p]) a <- p",
  "    repeat { p <- prev_ne(a); if (p >= 1 && isH[p]) a <- p else break }",
  "    for (z in 1:2) { q <- next_ne(b); if (q <= length(x) && !isH[q] && !tb[q] && !startsWith(x[q], \"**\") && !startsWith(x[q], \"![\") && !f[q] && !startsWith(x[q], \"```\")) b <- q else break }",
  "    c(a = a, b = b, k = k) })",
  "  if (!length(B)) return(x)",
  "  M <- list(B[[1]]); for (bb in B[-1]) { last <- M[[length(M)]]; gap <- if (bb[[\"a\"]] > last[[\"b\"]] + 1) (last[[\"b\"]] + 1):(bb[[\"a\"]] - 1) else integer()",
  "    if (!any(isH[gap] | tb[gap] | grepl(\"^!\\\\[\", x[gap])) && sum(nzchar(x[gap])) <= 3) M[[length(M)]][[\"b\"]] <- bb[[\"b\"]] else M[[length(M) + 1]] <- bb }",
  "  WIDE[[nm]] <<- data.frame(table_index = which(nc > 6), columns = nc[nc > 6], first_line = st[nc > 6])",
  "  # 列宽所需的字符数（供 R/U25e_docx_word.ps1 固定列宽）：need = 数字格的最长长度与任一格中最长单词的较大者（这些不应断行）；pref = 任一格的全长（上限 45）",
  "  NUMC <- '^[-−–+0-9.,%()<>=/:; ×e]*[0-9][-−–+0-9.,%()<>=/:; ×e]*$|^[-−–+0-9.,%()<>=/:; ×e]*[0-9].*\\\\bto\\\\b.*[0-9][-−–+0-9.,%()<>=/:; ×e]*$'",
  "  WW <- do.call(rbind, lapply(which(nc > 6), function(k) { rows <- x[st[k]:en[k]]; rows <- rows[!grepl('^[|]( *:?-+:? *[|])+ *$', rows)]",
  "    cl <- lapply(rows, function(l) trimws(gsub('[*`]|&nbsp;', '', strsplit(sub('^[|]', '', sub('[|] *$', '', l)), '|', fixed = TRUE)[[1]])))",
  "    do.call(rbind, lapply(seq_len(nc[k]), function(j) { v <- vapply(cl, function(r) if (j <= length(r)) r[j] else '', ''); body <- v[-1]",
  "      num <- body[grepl(NUMC, body, perl = TRUE)]; wd <- unlist(strsplit(v, '[[:space:]]+'))",
  "      data.frame(table_index = k, col = j, need = max(c(nchar(num), nchar(wd), 1L)), pref = min(45L, max(nchar(v), 1L))) })) }))",
  "  attr(WW, 'nm') <- nm; WIDTHS[[nm]] <<- WW",
  "  out <- x; for (m in rev(M)) { a <- m[[\"a\"]]; b <- m[[\"b\"]]",
  "    out <- c(out[seq_len(a - 1)], \"\", \"```{=openxml}\", SECT_P, \"```\", \"\", out[a:b], \"\", \"```{=openxml}\", SECT_L, \"```\", \"\", out[seq_len(length(out) - b) + b]) }",
  "  attr(out, \"blocks\") <- length(M); out }")
src <- r1(src, "# ---------- 正文 ----------", paste(c(LAND, "# ---------- 正文 ----------"), collapse = "\n"))
i <- grep("^s <- rd[(]file.path[(]MS, \"supplement_v5.md\"[)][)]$", src); j <- grep('^writeLines[(]sup[(]fix_widths[(]s[)][)], file.path[(]B, "supplement_v5_build.md"[)], useBytes = TRUE[)]$', src); stopifnot(length(i) == 1, length(j) == 1, j > i)
blk <- src[i:j]; blk[1] <- "for (nm in c(\"supplement_v5\", \"online_archive_v5\")) {"; blk <- c(blk[1], "s <- rd(file.path(MS, paste0(nm, \".md\")))", blk[-c(1, length(blk))],
  "s <- landscape(fix_widths(s), nm); NB[[nm]] <- attr(s, \"blocks\")", "writeLines(sup(s), file.path(B, paste0(nm, \"_build.md\")), useBytes = TRUE)", "}")
src <- c(src[seq_len(i - 1)], "NB <- list()", blk, src[(j + 1):length(src)])
ONLY <- commandArgs(TRUE)                                                          # 只重建指定的文档（例如 online_archive_v5）；不给则三份都建
src <- r1(src, 'for (nm in c("manuscript_v5", "supplement_v5")) {', 'for (nm in intersect(c("manuscript_v5", "supplement_v5", "online_archive_v5"), if (length(ONLY)) ONLY else c("manuscript_v5", "supplement_v5", "online_archive_v5"))) {')
src <- c(src, "for (nm in names(WIDE)) { w <- WIDE[[nm]]; write.csv(w, file.path(B, paste0(nm, \"_wide_tables.csv\")), row.names = FALSE); write.csv(WIDTHS[[nm]], file.path(B, paste0(nm, \"_wide_widths.csv\")), row.names = FALSE); message(sprintf(\"%s: wide tables %d in %d landscape sections\", nm, nrow(w), NB[[nm]])) }")
eval(parse(text = src, encoding = "UTF-8"))
