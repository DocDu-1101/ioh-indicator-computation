# ============================================================
# U63（R23b 指令第 2 步）：manuscript_v14b.md → manuscript/manuscript_v14b.docx。由 R/U62_build_submission.R 复制，只换输入与输出名（v14b、_v14b_build、U63）；其他一律不变（表格版式、占位、页码同 v14）
#   以及占位对照表的两条（R23 第 3 步：声明一栏与作者贡献，中文是 r23 的新写法）。以下为 U60 的说明：
# U60（R22b 指令第 2 步）：manuscript_v13.md → manuscript/manuscript_v13.docx（v12 投稿格式：无行号、有页码、通讯作者在标题页左上、英文黄色占位；表在文末，每图一页）
#   照 Claude 的组装脚本 manuscript/v4_input/build_v13.py（MD5 39eb6b07a81e6549a6885ca3deb3331f）逐步移植到 R（本机没有 Python）；pandoc 用 RStudio 自带的那一个；
#   docx（zip）由 R/U60_zip.ps1 写出（本机的 R 不能写 zip），各部分的顺序同 build_v13.py（[Content_Types].xml 在前，其余照 pandoc 输出的顺序）
#   参考文档（styles、页脚页码、无行号）= manuscript/manuscript_v12.docx（v12 的正式 docx；其 styles.xml 与监督组装的 v12 投稿版相同），清空正文、去掉图片、加 Placeholder 字符样式（黄色）
#   表格（指令第 2 步，即 build_v13.py 的 table_layout）：四边页边距 1 英寸（1440 twip）；两表固定列宽 4464、1656、1656、1584；表内段落、表题、表注段前段后 0、
#     固定 24 磅行距（w:line 480、lineRule exact；这是首次投稿开放格式下的排版选择，不是 Word 的 Double）；每行不跨页；分组标题行与下一行同页；两张表都重复表头
#   运行：Rscript --vanilla R/U63_build_submission.R [输出目录，默认 manuscript]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
wrx <- function(x, f) writeBin(charToRaw(enc2utf8(x)), f)
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
tw <- function(s) gsub("^[\\h\\v]+|[\\h\\v]+$", "", s, perl = TRUE)                   # 去首尾空白（含不换行空格；同 Python 的 strip）。不用 trimws：本机多次在其中的 match.arg 报 locked binding
PANDOC <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc.exe"
MS <- "manuscript"; OB <- file.path(MS, "_v14b_build"); dir.create(OB, showWarnings = FALSE)
OUTDIR <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else MS
SRC <- file.path(MS, "manuscript_v14b.md"); REF_SRC <- file.path(MS, "manuscript_v12.docx")
stopifnot(md5(SRC) == "d32be904f49189516b633891fb900972", md5(REF_SRC) == "015244f2ffc9f64aaff5fa035025b309", md5(file.path(MS, "v4_input", "build_v13.py")) == "39eb6b07a81e6549a6885ca3deb3331f")
OPT <- list(margin = 1440L, widths = list(c(4464L, 1656L, 1656L, 1584L), c(4464L, 1656L, 1656L, 1584L)), line = "exact", rep = c("1", "1"))
LOG <- character(); lg <- function(...) LOG <<- c(LOG, sprintf(...))
d <- paste(rd(SRC), collapse = "\n"); d <- paste0(d, "\n"); stopifnot(startsWith(d, "# "))            # v13 的 md 没有 Claude 说明行（build_v13.py 先删去第 1 行）
# ---------- 英文占位（同 build_v13.py 的 PH） ----------
PH <- rbind(
 c("[待确认：姓名、完整通讯地址、电话、邮箱；只能一位]", "Name, full mailing address, telephone and email of the single corresponding author"),
 c("[待确认：名、中间名首字母、姓；每人最多两个学位；单位用阿拉伯数字上标；最多 12 位]", "First name, middle initial and last name of each author, with up to two degrees and affiliation superscripts; at most 12 authors"),
 c("[待确认：按 A&A 作者须知 8.1 版分开写经费与利益冲突；没有时分别写 \"Financial Disclosures: None.\" 和 \"Conflicts of interest: None.\"；投稿当天对照作者须知原文核对]", "Financial disclosures and conflicts of interest, stated separately as in the A&A Instructions for Authors (version 8.1); if none, \"Financial Disclosures: None.\" and \"Conflicts of interest: None.\" Check against the instructions on the day of submission"),   # R23 第 3 步
 c("[待确认：本研究二次分析的伦理判定或豁免（机构与编号）、知情同意豁免的依据，以及符合《赫尔辛基宣言》的声明。]", "Ethics statement: institution, type of determination (exempt or not human subjects research), reference number and date, basis for the waiver of consent, and conformity with the Declaration of Helsinki"),
 c("[待确认：作者审阅并批准全部分析决定后保留此句：]", "Keep the next sentence only after the authors have reviewed and approved every analytic decision:"),
 c("[待确认：按 A&A 格式逐人写 \"Author Name: This author helped …\"；如另附 CRediT，放在其后]", "Contribution of each author in the A&A form \"Author Name: This author helped …\"; a CRediT list may follow"),   # R23 第 3 步
 c("[待确认：如无则删去此行]", "Acknowledgments; delete this line if none"),
 c("[待确认：公开状态]", "confirm that the three registrations are public"),
 c("[待确认：仓库地址]", "repository URL"),
 c("[待核对：正式标题；投稿前确认最终规则是否发布、是否采纳。2026-11-01 检索仍为拟议规则]", "Check the official title; on the day of submission, confirm whether the final rule has been published and whether it adopted the measure (proposed rule only as of 3 November 2026)"))
AI_PH_START <- "[待确认：作者完成以下各项后保留此句："
span <- function(text) paste0("[\\[", gsub("([][])", "\\\\\\1", text, perl = TRUE), "\\]]{custom-style=\"Placeholder\"}")   # 同 build_v13.py：文字中的 [ ] 前加反斜杠
# ---------- 标题页：按投稿版式重排（通讯作者在左上；去掉内部说明） ----------
i0 <- regexpr("# ", d, fixed = TRUE)[[1]]; i1 <- i0 - 1L + regexpr("\n---", substring(d, i0), fixed = TRUE)[[1]]; stopifnot(i0 == 1, i1 > i0)
tp <- substr(d, i0, i1 - 1); TL <- strsplit(tp, "\n", fixed = TRUE)[[1]]; title <- tw(substring(TL[1], 3))
field <- function(name) { rx <- paste0("^\\*\\*\\Q", name, "\\E[^*]*\\*\\*(.*)$"); k <- grep(rx, TL, perl = TRUE)[1]; stopifnot(!is.na(k)); tw(sub(rx, "\\1", TL[k], perl = TRUE)) }
wc <- regmatches(tp, regexec("abstract ([0-9]+), introduction ([0-9]+), discussion ([0-9]+), body of text excluding abstract and references ([0-9,]+)", tp))[[1]]; stopifnot(length(wc) == 5)
newtp <- paste(c(paste0("**Corresponding author:** ", span(PH[1, 2])), paste0("::: {custom-style=\"Title\"}\n", title, "\n:::"), paste0("**Authors:** ", span(PH[2, 2])),
  paste0("**Affiliations:** ", span("Department, institution, city and country for each affiliation number")), paste0("**Running head:** ", field("Running head")),
  paste0("**Disclosures:** ", span(PH[3, 2])), paste0("**Registration:** ", field("Registration")),
  sprintf("**Word counts:** abstract %s, introduction %s, discussion %s, body of text excluding abstract and references %s", wc[2], wc[3], wc[4], wc[5]),
  "**Tables and figures:** 2 tables and 4 figures", paste0("**Keywords:** ", field("Keywords"))), collapse = "\n\n")
d <- paste0(substr(d, 1, i0 - 1), newtp, substring(d, i1)); lg("标题页按投稿版式重排（%d 行 → 10 段）", length(TL))
# ---------- Key Points 的中文内部说明 ----------
KPN <- "[首次投稿不要求，修回稿必须放在摘要正下方；先备好]\n\n"; lg("Key Points 的中文说明删去 %d 处", nocc(d, KPN)); d <- gsub(KPN, "", d, fixed = TRUE)
# ---------- AI 声明中的占位（含一句英文） ----------
k <- regexpr(AI_PH_START, d, fixed = TRUE)[[1]]; stopifnot(k > 0, nocc(d, AI_PH_START) == 1)
s2 <- k - 1L + regexpr("(Supplementary File 2).", substring(d, k), fixed = TRUE)[[1]]; e <- s2 - 1L + regexpr("]", substring(d, s2), fixed = TRUE)[[1]]   # e = 这个「]」的位置（含）
inner <- substr(d, k + nchar(AI_PH_START), e - 1)
d <- paste0(substr(d, 1, k - 1), span(paste0("Keep only after the authors have done all of the following: ", inner)), substring(d, e + 1)); lg("AI 声明的占位改为英文（内含句子 %d 字符）", nchar(inner))
for (j in 4:nrow(PH)) { stopifnot(nocc(d, PH[j, 1]) == 1); d <- sub(PH[j, 1], span(PH[j, 2]), d, fixed = TRUE) }
stopifnot(!grepl("待", d, fixed = TRUE), !grepl(paste0("[", intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), "]"), d)); lg("其余 %d 处中文占位改为英文；之后全文没有汉字", nrow(PH) - 3)
# ---------- 上标 <sup>x</sup> → ^x^ ----------
m <- gregexpr("<sup>(.*?)</sup>", d, perl = TRUE); ns <- length(regmatches(d, m)[[1]])
regmatches(d, m) <- list(vapply(regmatches(d, m)[[1]], function(s) paste0("^", gsub(" ", "\\\\ ", sub("^<sup>(.*)</sup>$", "\\1", s)), "^"), "", USE.NAMES = FALSE)); lg("上标 %d 处", ns)
# ---------- 两张表的首列加宽（管道表的列宽按横线数） ----------
SEP <- "\n|---|---|---|---|\n"; stopifnot(nocc(d, SEP) == 2)
d <- gsub(SEP, paste0("\n|", strrep("-", 44), "|", strrep("-", 19), "|", strrep("-", 19), "|", strrep("-", 18), "|\n"), d, fixed = TRUE)
# ---------- 不另印 Table 1 / Table 2 小标题 ----------
for (n in 1:2) { a <- sprintf("\n## Table %d\n\n**Table %d.**", n, n); stopifnot(nocc(d, a) == 1); d <- sub(a, sprintf("\n**Table %d.**", n), d, fixed = TRUE) }
# ---------- 分隔线 → 分页 ----------
PB <- "```{=openxml}\n<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>\n```"
lg("分隔线换成分页 %d 处", nocc(d, "\n---\n")); d <- gsub("\n---\n", paste0("\n\n", PB, "\n\n"), d, fixed = TRUE)
# ---------- 图放在文末，每页一张（图注之后） ----------
FIG <- normalizePath(file.path(MS, "figures_v10", sprintf("Figure%d.png", 1:4)), winslash = "/", mustWork = TRUE)
figs <- paste(vapply(1:4, function(n) sprintf("\n\n%s\n\n**Figure %d**\n\n![](%s){width=6in}\n", PB, n, FIG[n]), ""), collapse = "")
d <- paste0(sub("\n+$", "", d), figs, "\n")
FMD <- file.path(OB, "v14b_for_docx.md"); wrx(d, FMD)
# ---------- 参考文档：v12 的正式 docx，清空正文、去掉图片，加 Placeholder 字符样式 ----------
TD <- tempfile("u60ref_"); dir.create(TD); utils::unzip(REF_SRC, exdir = TD); RL <- utils::unzip(REF_SRC, list = TRUE)$Name
st <- rdx(file.path(TD, "word", "styles.xml"))
if (!grepl("w:styleId=\"Placeholder\"", st, fixed = TRUE)) st <- sub("</w:styles>", "<w:style w:type=\"character\" w:customStyle=\"1\" w:styleId=\"Placeholder\"><w:name w:val=\"Placeholder\"/><w:rPr><w:highlight w:val=\"yellow\"/></w:rPr></w:style></w:styles>", st, fixed = TRUE)
wrx(st, file.path(TD, "word", "styles.xml"))
doc <- rdx(file.path(TD, "word", "document.xml")); b0 <- regexpr("<w:body>", doc, fixed = TRUE)[[1]] + nchar("<w:body>"); s0 <- max(gregexpr("<w:sectPr", doc, fixed = TRUE)[[1]])
doc <- paste0(substr(doc, 1, b0 - 1), "<w:p/>", substring(doc, s0)); stopifnot(!grepl("lnNumType", doc, fixed = TRUE)); wrx(doc, file.path(TD, "word", "document.xml"))
rels <- rdx(file.path(TD, "word", "_rels", "document.xml.rels")); rels <- gsub("<Relationship [^>]*Target=\"media/[^\"]*\"[^>]*/>", "", rels, perl = TRUE); wrx(rels, file.path(TD, "word", "_rels", "document.xml.rels"))
RL <- RL[!startsWith(RL, "word/media/") & !endsWith(RL, "/")]
REF_SETTINGS <- gsub("<w:endnotePr>.*?</w:endnotePr>", "", rdx(file.path(TD, "word", "settings.xml")), perl = TRUE)
zipw <- function(dir, out, names) { lst <- tempfile(fileext = ".txt"); wrx(paste(names, collapse = "\n"), lst)
  r <- system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "R\\U60_zip.ps1", "-Dir", shQuote(dir), "-Out", shQuote(out), "-Order", shQuote(lst)), stdout = TRUE); stopifnot(file.exists(out)); r }
REF <- file.path(OB, "ref_v14b.docx"); zipw(TD, REF, RL)
# ---------- pandoc ----------
PV <- system2(PANDOC, "--version", stdout = TRUE)[1]
OUT0 <- file.path(OB, "manuscript_v14b_pandoc.docx")
rc <- system2(PANDOC, c("-f", "markdown+raw_attribute+fenced_divs+bracketed_spans+pipe_tables+superscript", "-t", "docx", "--reference-doc", shQuote(REF), "-o", shQuote(OUT0), shQuote(FMD))); stopifnot(rc == 0)
# ---------- 后处理（同 build_v13.py） ----------
TO <- tempfile("u60out_"); dir.create(TO); utils::unzip(OUT0, exdir = TO); OL <- utils::unzip(OUT0, list = TRUE)$Name; OL <- OL[!endsWith(OL, "/")]
ct <- rdx(file.path(TO, "[Content_Types].xml")); if (!grepl("Extension=\"png\"", ct, fixed = TRUE)) ct <- sub("<Default Extension=\"xml\"", "<Default Extension=\"png\" ContentType=\"image/png\" /><Default Extension=\"xml\"", ct, fixed = TRUE)
wrx(ct, file.path(TO, "[Content_Types].xml"))
doc <- rdx(file.path(TO, "word", "document.xml"))
# 本机的 pandoc 3.10 把 document.xml 写成多行缩进；build_v13.py 针对的 pandoc 3.1.3 写成一行，下面的正则按一行写。只去掉标签之间的「换行 + 缩进」（文字节点中没有换行：pandoc 把换行写成 <w:br/>）
nnl <- nocc(doc, "\n"); doc <- sub("\n+$", "", gsub(">\n[ \t]*<", "><", doc, perl = TRUE)); stopifnot(!grepl("\n", doc, fixed = TRUE)); lg("document.xml：去掉标签之间的换行与缩进 %d 处（pandoc 3.10 的多行输出 → 一行，同 pandoc 3.1.3）", nnl)
n1 <-lengths(regmatches(doc, gregexpr("<w:pPr>(<w:numPr>.*?</w:numPr>)(<w:pStyle w:val=\"[^\"]*\" />)", doc, perl = TRUE))); doc <- gsub("<w:pPr>(<w:numPr>.*?</w:numPr>)(<w:pStyle w:val=\"[^\"]*\" />)", "<w:pPr>\\2\\1", doc, perl = TRUE)
n2 <- lengths(regmatches(doc, gregexpr("(<w:tblW [^>]*/>)(<w:tblLook [^>]*/>)(<w:jc w:val=\"[^\"]*\" />)", doc, perl = TRUE))); doc <- gsub("(<w:tblW [^>]*/>)(<w:tblLook [^>]*/>)(<w:jc w:val=\"[^\"]*\" />)", "\\1\\3\\2", doc, perl = TRUE)
PBX <- "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>((?:<w:bookmark(?:Start|End) [^>]*/>)*)<w:p><w:pPr>(<w:pStyle w:val=\"[^\"]*\" />)"
nbr <- lengths(regmatches(doc, gregexpr(PBX, doc, perl = TRUE))); doc <- gsub(PBX, "\\1<w:p><w:pPr>\\2<w:pageBreakBefore />", doc, perl = TRUE)
stopifnot(!grepl("<w:br w:type=\"page\"/>", doc, fixed = TRUE)); lg("pandoc 后处理：numPr/pStyle 顺序 %d 处，tblW/tblLook/jc 顺序 %d 处，分页改为 pageBreakBefore %d 处", n1, n2, nbr)
# ---------- 表格版式（build_v13.py 的 table_layout） ----------
table_layout <- function(doc, opt) {
  margin <- opt$margin; text_w <- 12240L - 2L * margin
  doc <- gsub("<w:pgMar [^>]*/>", sprintf("<w:pgMar w:top=\"1440\" w:right=\"%d\" w:bottom=\"1440\" w:left=\"%d\" w:header=\"720\" w:footer=\"720\" w:gutter=\"0\" />", margin, margin), doc, perl = TRUE)
  spacing <- sprintf("<w:spacing w:before=\"0\" w:after=\"0\" w:line=\"480\" w:lineRule=\"%s\" />", if (opt$line == "exact") "exact" else "auto")
  fix_par <- function(p, keep_next = FALSE) {                                  # 表内段落、表题或表注：段前段后 0，固定行距，保持选项
    p <- gsub("<w:spacing [^>]*/>", "", p, perl = TRUE); kn <- if (keep_next) "<w:keepNext />" else ""
    if (grepl("<w:pPr>", substr(p, 1, 12), fixed = TRUE)) {
      p <- sub("(<w:pPr>(?:<w:pStyle [^>]*/>)?)", paste0("\\1", kn), p, perl = TRUE)
      if (grepl("<w:jc ", p, fixed = TRUE)) p <- sub("(<w:jc [^>]*/>)", paste0(spacing, "\\1"), p, perl = TRUE) else p <- sub("</w:pPr>", paste0(spacing, "</w:pPr>"), p, fixed = TRUE)
    } else p <- sub("<w:p>", paste0("<w:p><w:pPr>", kn, spacing, "</w:pPr>"), p, fixed = TRUE)
    p }
  M <- gregexpr("(?s)<w:tbl>.*?</w:tbl>", doc, perl = TRUE)[[1]]; ST <- as.integer(M); LN <- attr(M, "match.length"); stopifnot(length(ST) == 2, ST[1] > 0)
  out <- character(); pos <- 1L; k <- 0L
  for (j in seq_along(ST)) {
    tbl <- substr(doc, ST[j], ST[j] + LN[j] - 1L); before <- substr(doc, pos, ST[j] - 1L)
    ci <- max(gregexpr("<w:p>", before, fixed = TRUE)[[1]]); stopifnot(ci > 0)        # 表题 = 表前最后一段
    out <- c(out, paste0(substr(before, 1, ci - 1L), fix_par(substring(before, ci), keep_next = TRUE)))
    w <- opt$widths[[j]]
    if (!is.null(w)) { stopifnot(sum(w) == text_w)
      tbl <- gsub("(?s)<w:tblGrid>.*?</w:tblGrid>", paste0("<w:tblGrid>", paste(sprintf("<w:gridCol w:w=\"%d\" />", w), collapse = ""), "</w:tblGrid>"), tbl, perl = TRUE)
      tbl <- gsub("<w:tblW [^>]*/>", sprintf("<w:tblW w:type=\"dxa\" w:w=\"%d\" />", text_w), tbl, perl = TRUE)
      tbl <- sub("<w:tblLook ", "<w:tblLayout w:type=\"fixed\" /><w:tblCellMar><w:left w:w=\"72\" w:type=\"dxa\" /><w:right w:w=\"72\" w:type=\"dxa\" /></w:tblCellMar><w:tblLook ", tbl, fixed = TRUE) }
    rows <- regmatches(tbl, gregexpr("(?s)<w:tr>.*?</w:tr>|<w:tr [^>]*>.*?</w:tr>", tbl, perl = TRUE))[[1]]
    new_rows <- character(); ng <- 0L
    for (ri in seq_along(rows)) { r <- rows[ri]
      cells <- regmatches(r, gregexpr("(?s)<w:tc>.*?</w:tc>", r, perl = TRUE))[[1]]
      texts <- vapply(cells, function(cc) tw(paste(sub("<w:t[^>]*>([^<]*)</w:t>", "\\1", regmatches(cc, gregexpr("<w:t[^>]*>([^<]*)</w:t>", cc, perl = TRUE))[[1]], perl = TRUE), collapse = "")), "", USE.NAMES = FALSE)
      group <- ri > 1 && nzchar(texts[1]) && !any(nzchar(texts[-1])); ng <- ng + group
      if (!is.null(w)) cells <- vapply(seq_along(cells), function(q) sub("<w:tc>", sprintf("<w:tc><w:tcPr><w:tcW w:w=\"%d\" w:type=\"dxa\" /></w:tcPr>", w[q]), sub("(?s)<w:tcPr ?/>|<w:tcPr>.*?</w:tcPr>", "", cells[q], perl = TRUE), fixed = TRUE), "")
      cells <- vapply(cells, function(cc) { mm <- gregexpr("(?s)<w:p>.*?</w:p>", cc, perl = TRUE); regmatches(cc, mm) <- list(vapply(regmatches(cc, mm)[[1]], fix_par, "", keep_next = group, USE.NAMES = FALSE)); cc }, "", USE.NAMES = FALSE)
      trpr <- paste0("<w:trPr>", if (ri == 1 && opt$rep[j] == "1") "<w:tblHeader />" else "", "<w:cantSplit /></w:trPr>")
      r2 <- gsub("(?s)<w:trPr>.*?</w:trPr>", "", r, perl = TRUE); head <- regmatches(r2, regexpr("<w:tr[^>]*>", r2, perl = TRUE))
      new_rows <- c(new_rows, paste0(head, trpr, paste(cells, collapse = ""), "</w:tr>")) }
    tbl <- paste0(substr(tbl, 1, regexpr(rows[1], tbl, fixed = TRUE)[[1]] - 1L), paste(new_rows, collapse = ""), "</w:tbl>"); out <- c(out, tbl)
    lg("表 %d：%d 行（其中分组标题行 %d 行，与下一行同页）；列宽 %s；表头重复 %s", j, length(rows), ng, paste(w, collapse = "、"), if (opt$rep[j] == "1") "是" else "否")
    pos <- ST[j] + LN[j]; after <- substring(doc, pos); ni <- regexpr("<w:p>", after, fixed = TRUE)[[1]]; stopifnot(ni > 0)       # 表注 = 表后第一段
    ne <- ni - 1L + regexpr("</w:p>", substring(after, ni), fixed = TRUE)[[1]] - 1L + nchar("</w:p>")
    out <- c(out, paste0(substr(after, 1, ni - 1L), fix_par(substr(after, ni, ne)))); pos <- pos + ne; k <- k + 1L }
  out <- c(out, substring(doc, pos)); stopifnot(k == 2L); paste(out, collapse = "") }
doc <- table_layout(doc, OPT)
nph <- nocc(doc, "<w:rPr><w:rStyle w:val=\"Placeholder\" /></w:rPr>"); doc <- gsub("<w:rPr><w:rStyle w:val=\"Placeholder\" /></w:rPr>", "<w:rPr><w:rStyle w:val=\"Placeholder\" /><w:highlight w:val=\"yellow\" /></w:rPr>", doc, fixed = TRUE)
lg("黄色占位（Placeholder 字符样式的文字段）%d 段", nph)
wrx(doc, file.path(TO, "word", "document.xml"))
# ---------- numbering 的 nsid 补足 8 位（同 build_v13.py 的 pad） ----------
num <- rdx(file.path(TO, "word", "numbering.xml")); mm <- gregexpr("w:nsid w:val=\"([0-9A-Fa-f]+)\"", num, perl = TRUE); vv <- sub("^w:nsid w:val=\"([0-9A-Fa-f]+)\"$", "\\1", regmatches(num, mm)[[1]]); seen <- character()
nv <- vapply(vv, function(v) { if (nchar(v) < 8) { k <- 1L; repeat { c2 <- paste0(sprintf(paste0("%0", 8 - nchar(v), "X"), k), v); if (!(c2 %in% seen)) break; k <- k + 1L }; v <- c2 }; seen <<- c(seen, v); sprintf("w:nsid w:val=\"%s\"", v) }, "", USE.NAMES = FALSE)
if (length(vv)) regmatches(num, mm) <- list(nv); wrx(num, file.path(TO, "word", "numbering.xml"))
wrx(REF_SETTINGS, file.path(TO, "word", "settings.xml"))
OUT <- file.path(OUTDIR, "manuscript_v14b.docx"); zipw(TO, OUT, c("[Content_Types].xml", setdiff(OL, "[Content_Types].xml")))
saveRDS(list(LOG = LOG, PV = PV, FMD_md5 = md5(FMD), REF_md5 = md5(REF)), file.path(OB, "U63_build_submission_record.rds"))
writeLines(c(sprintf("U63 投稿版 docx：%s（%s；%s）", OUT, PV, format(Sys.time(), "%Y-%m-%d %H:%M")), paste0("- ", LOG)), file.path(OB, "U63_build_submission_log.txt"), useBytes = TRUE)
cat(sprintf("built %s; %s\n", OUT, paste(LOG, collapse = " | ")))
