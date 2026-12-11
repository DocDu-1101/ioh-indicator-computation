# ============================================================
# U72（v18 试组装第 2 步）：manuscript_v18pre.md → manuscript_v18pre.docx（投稿版）。照 v17 的投稿版生成脚本（R/U69_build_submission.R → R/U64_build_submission.R）另存一版：
#   pandoc（RStudio 自带）、参考文档（manuscript_v12.docx：12 号 Times New Roman、正文双倍行距、页脚页码、无行号；清空正文、去掉图片、加 Placeholder 字符样式）、上标、两表列宽、分隔线 → 分页、
#   pandoc 后处理、表格版式（table_layout）、numbering 的 nsid、zip（R/U60_zip.ps1）都照 U64 的代码（逐段复制，未改）。与 U64 不同的只有下面几处（v18 指令第 2 步）：
#   1. 标题页：照 r30b 已排好的顺序（通讯作者 → 文题 → 作者 → 单位 → Disclosures → 登记 → 字数 → 短标题 → 关键词），每行一段，文字不改；文题用 Title 样式（同 U64）；不再加「Tables and figures」一行
#   2. Key Points：整节不放进投稿版，原样另存为 manuscript/KeyPoints_v18.md（首行加一行英文的来源说明）
#   3. 占位：所有 [待确认…] 与 [v18：…] 原样保留（不译成英文；试组装中汉字只许出现在占位之内），用 Placeholder 字符样式加黄色底纹；共 11 处（待确认 10、v18 1）
#   4. 图不嵌入正文（单独提交，第 3 步）：不在文末加图
#   5. 表格双倍行距：表内段落、表题、表注段前段后 0，行距为 Word 的「双倍」（w:line 480、lineRule auto；U64 是固定 24 磅）。其余表格版式（固定列宽 4464/1656/1656/1584、每行不跨页、分组标题行与下一行同页、重复表头）同 U64
#   运行：Rscript --vanilla R/U72_build_submission.R [输出目录，默认 manuscript]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
wrx <- function(x, f) writeBin(charToRaw(enc2utf8(x)), f)
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
tw <- function(s) gsub("^[\\h\\v]+|[\\h\\v]+$", "", s, perl = TRUE)
PANDOC <- file.path(Sys.getenv("ProgramFiles"), "RStudio", "resources", "app", "bin", "quarto", "bin", "tools", "pandoc.exe"); stopifnot(file.exists(PANDOC))   # RStudio 自带的 pandoc（补充 02 第六节 2：不写死绝对路径）
MS <- "manuscript"; OB <- file.path(MS, "_v18_build"); dir.create(OB, showWarnings = FALSE)
OUTDIR <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else MS
SRC <- file.path(MS, "manuscript_v18pre.md"); REF_SRC <- file.path(MS, "manuscript_v12.docx")
TR <- rd(file.path("output_safe", "U72_text.md")); M18 <- unique(sub("^.*`manuscript/manuscript_v18pre[.]md`（MD5 ([0-9a-f]{32})，.*$", "\\1", TR[grepl("`manuscript/manuscript_v18pre.md`（MD5 ", TR, fixed = TRUE)]))
stopifnot(length(M18) == 1, nchar(M18) == 32, md5(SRC) == M18, md5(REF_SRC) == "015244f2ffc9f64aaff5fa035025b309")
OPT <- list(margin = 1440L, widths = list(c(4464L, 1656L, 1656L, 1584L), c(4464L, 1656L, 1656L, 1584L)), line = "auto", rep = c("1", "1"))   # line = "auto"：Word 的双倍行距（与 U64 唯一不同的版式参数）
LOG <- character(); lg <- function(...) LOG <<- c(LOG, sprintf(...))
d <- paste(rd(SRC), collapse = "\n"); d <- paste0(d, "\n"); stopifnot(startsWith(d, "**Corresponding author:** "))
span <- function(text) paste0("[\\[", gsub("([][])", "\\\\\\1", text, perl = TRUE), "\\]]{custom-style=\"Placeholder\"}")   # 同 U64
# ---------- 1. 标题页：照 r30b 的顺序，每行一段 ----------
i1 <- regexpr("\n---\n", d, fixed = TRUE)[[1]]; stopifnot(i1 > 0)
TL <- strsplit(substr(d, 1, i1 - 1), "\n", fixed = TRUE)[[1]]; TL <- TL[nzchar(TL)]
KEY <- c("**Corresponding author:** ", "# ", "**Authors:** ", "**Affiliations:** ", "**Disclosures:** ", "**Registration:** ", "**Word counts:** ", "**Running head:** ", "**Keywords:** ")
stopifnot(length(TL) == length(KEY), all(startsWith(TL, KEY)))
TL[2] <- paste0("::: {custom-style=\"Title\"}\n", tw(substring(TL[2], 3)), "\n:::")
d <- paste0(paste(TL, collapse = "\n\n"), "\n", substring(d, i1)); lg("标题页：照 r30b 的顺序 %d 行，每行一段（文题用 Title 样式）", length(TL))
# ---------- 2. Key Points：整节移出，另存 ----------
k0 <- regexpr("\n## Key Points\n", d, fixed = TRUE)[[1]]; stopifnot(k0 > 0, nocc(d, "## Key Points") == 1)
k1 <- k0 - 1L + regexpr("\n---\n", substring(d, k0), fixed = TRUE)[[1]]; stopifnot(k1 > k0)
KP <- substr(d, k0 + 1L, k1); stopifnot(startsWith(KP, "## Key Points\n"), endsWith(KP, "\n"))
KPF <- file.path(MS, "KeyPoints_v18.md"); KPT <- paste0("<!-- Key Points of manuscript_v18pre.md, verbatim. Not part of the first submission; for the revised manuscript (directly below the abstract). -->\n\n", sub("\n+$", "\n", KP))
if (file.exists(KPF)) stopifnot(identical(rdx(KPF), KPT)) else wrx(KPT, KPF)
d <- paste0(substr(d, 1, k0), substring(d, k1 + 1L)); lg("Key Points 一节（%d 字符）移出，原样另存为 %s", nchar(KP), KPF)
stopifnot(!grepl("Key Points", d, fixed = TRUE), !grepl("先备好", d, fixed = TRUE))
# ---------- 3. 占位：原样保留，黄色 ----------
PRX <- "\\[(?:待确认|v18：)[^]]*\\]"; pm <- gregexpr(PRX, d, perl = TRUE); PHS <- regmatches(d, pm)[[1]]
stopifnot(length(PHS) == 11, sum(startsWith(PHS, "[待确认")) == 10, sum(startsWith(PHS, "[v18：")) == 1, !any(grepl("[", substring(PHS, 2), fixed = TRUE)))
regmatches(d, pm) <- list(vapply(PHS, function(s) span(substr(s, 2, nchar(s) - 1)), "", USE.NAMES = FALSE))
HANX <- paste0("[", intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), "]")
rest <- gsub("\\[\\\\\\[.*?\\\\\\]\\]\\{custom-style=\"Placeholder\"\\}", "", d, perl = TRUE); stopifnot(!grepl(HANX, rest), !grepl("[待", rest, fixed = TRUE))
lg("占位 %d 处（待确认 %d、v18 %d）原样保留，加 Placeholder 样式（黄色）；占位之外没有汉字", length(PHS), sum(startsWith(PHS, "[待确认")), sum(startsWith(PHS, "[v18：")))
# ---------- 上标 <sup>x</sup> → ^x^（同 U64） ----------
m <- gregexpr("<sup>(.*?)</sup>", d, perl = TRUE); ns <- length(regmatches(d, m)[[1]])
regmatches(d, m) <- list(vapply(regmatches(d, m)[[1]], function(s) paste0("^", gsub(" ", "\\\\ ", sub("^<sup>(.*)</sup>$", "\\1", s)), "^"), "", USE.NAMES = FALSE)); lg("上标 %d 处", ns)
# ---------- 两张表的首列加宽（同 U64） ----------
SEP <- "\n|---|---|---|---|\n"; stopifnot(nocc(d, SEP) == 2)
d <- gsub(SEP, paste0("\n|", strrep("-", 44), "|", strrep("-", 19), "|", strrep("-", 19), "|", strrep("-", 18), "|\n"), d, fixed = TRUE)
# ---------- 不另印 Table 1 / Table 2 小标题（同 U64） ----------
for (n in 1:2) { a <- sprintf("\n## Table %d\n\n**Table %d.**", n, n); stopifnot(nocc(d, a) == 1); d <- sub(a, sprintf("\n**Table %d.**", n), d, fixed = TRUE) }
# ---------- 分隔线 → 分页（同 U64） ----------
PB <- "```{=openxml}\n<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>\n```"
lg("分隔线换成分页 %d 处", nocc(d, "\n---\n")); d <- gsub("\n---\n", paste0("\n\n", PB, "\n\n"), d, fixed = TRUE)
# ---------- 4. 图不嵌入：不在文末加图 ----------
stopifnot(!grepl("![](", d, fixed = TRUE)); lg("图不嵌入正文（单独提交）")
FMD <- file.path(OB, "v18pre_for_docx.md"); wrx(d, FMD)
# ---------- 参考文档（同 U64） ----------
TD <- tempfile("u72ref_"); dir.create(TD); utils::unzip(REF_SRC, exdir = TD); RL <- utils::unzip(REF_SRC, list = TRUE)$Name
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
REF <- file.path(OB, "ref_v18pre.docx"); zipw(TD, REF, RL)
# ---------- pandoc（同 U64） ----------
PV <- system2(PANDOC, "--version", stdout = TRUE)[1]
OUT0 <- file.path(OB, "manuscript_v18pre_pandoc.docx")
rc <- system2(PANDOC, c("-f", "markdown+raw_attribute+fenced_divs+bracketed_spans+pipe_tables+superscript", "-t", "docx", "--reference-doc", shQuote(REF), "-o", shQuote(OUT0), shQuote(FMD))); stopifnot(rc == 0)
# ---------- 后处理（同 U64） ----------
TO <- tempfile("u72out_"); dir.create(TO); utils::unzip(OUT0, exdir = TO); OL <- utils::unzip(OUT0, list = TRUE)$Name; OL <- OL[!endsWith(OL, "/")]
stopifnot(!any(startsWith(OL, "word/media/")))
doc <- rdx(file.path(TO, "word", "document.xml"))
nnl <- nocc(doc, "\n"); doc <- sub("\n+$", "", gsub(">\n[ \t]*<", "><", doc, perl = TRUE)); stopifnot(!grepl("\n", doc, fixed = TRUE)); lg("document.xml：去掉标签之间的换行与缩进 %d 处", nnl)
n1 <-lengths(regmatches(doc, gregexpr("<w:pPr>(<w:numPr>.*?</w:numPr>)(<w:pStyle w:val=\"[^\"]*\" />)", doc, perl = TRUE))); doc <- gsub("<w:pPr>(<w:numPr>.*?</w:numPr>)(<w:pStyle w:val=\"[^\"]*\" />)", "<w:pPr>\\2\\1", doc, perl = TRUE)
n2 <- lengths(regmatches(doc, gregexpr("(<w:tblW [^>]*/>)(<w:tblLook [^>]*/>)(<w:jc w:val=\"[^\"]*\" />)", doc, perl = TRUE))); doc <- gsub("(<w:tblW [^>]*/>)(<w:tblLook [^>]*/>)(<w:jc w:val=\"[^\"]*\" />)", "\\1\\3\\2", doc, perl = TRUE)
PBX <- "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>((?:<w:bookmark(?:Start|End) [^>]*/>)*)<w:p><w:pPr>(<w:pStyle w:val=\"[^\"]*\" />)"
nbr <- lengths(regmatches(doc, gregexpr(PBX, doc, perl = TRUE))); doc <- gsub(PBX, "\\1<w:p><w:pPr>\\2<w:pageBreakBefore />", doc, perl = TRUE)
stopifnot(!grepl("<w:br w:type=\"page\"/>", doc, fixed = TRUE)); lg("pandoc 后处理：numPr/pStyle 顺序 %d 处，tblW/tblLook/jc 顺序 %d 处，分页改为 pageBreakBefore %d 处", n1, n2, nbr)
# ---------- 表格版式（U64 的 table_layout，逐字复制；OPT$line = "auto" 时为双倍行距） ----------
table_layout <- function(doc, opt) {
  margin <- opt$margin; text_w <- 12240L - 2L * margin
  doc <- gsub("<w:pgMar [^>]*/>", sprintf("<w:pgMar w:top=\"1440\" w:right=\"%d\" w:bottom=\"1440\" w:left=\"%d\" w:header=\"720\" w:footer=\"720\" w:gutter=\"0\" />", margin, margin), doc, perl = TRUE)
  spacing <- sprintf("<w:spacing w:before=\"0\" w:after=\"0\" w:line=\"480\" w:lineRule=\"%s\" />", if (opt$line == "exact") "exact" else "auto")
  fix_par <- function(p, keep_next = FALSE) {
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
    ci <- max(gregexpr("<w:p>", before, fixed = TRUE)[[1]]); stopifnot(ci > 0)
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
    lg("表 %d：%d 行（其中分组标题行 %d 行，与下一行同页）；列宽 %s；表头重复 %s；行距 %s", j, length(rows), ng, paste(w, collapse = "、"), if (opt$rep[j] == "1") "是" else "否", if (opt$line == "exact") "固定 24 磅" else "双倍")
    pos <- ST[j] + LN[j]; after <- substring(doc, pos); ni <- regexpr("<w:p>", after, fixed = TRUE)[[1]]; stopifnot(ni > 0)
    ne <- ni - 1L + regexpr("</w:p>", substring(after, ni), fixed = TRUE)[[1]] - 1L + nchar("</w:p>")
    out <- c(out, paste0(substr(after, 1, ni - 1L), fix_par(substr(after, ni, ne)))); pos <- pos + ne; k <- k + 1L }
  out <- c(out, substring(doc, pos)); stopifnot(k == 2L); paste(out, collapse = "") }
doc <- table_layout(doc, OPT)
nph <- nocc(doc, "<w:rPr><w:rStyle w:val=\"Placeholder\" /></w:rPr>"); doc <- gsub("<w:rPr><w:rStyle w:val=\"Placeholder\" /></w:rPr>", "<w:rPr><w:rStyle w:val=\"Placeholder\" /><w:highlight w:val=\"yellow\" /></w:rPr>", doc, fixed = TRUE)
# 中文占位：pandoc 给含汉字的文字段加 <w:rFonts w:hint="eastAsia" />（U64 的占位是英文，没有这一情形）；同样加黄色（highlight 在 rFonts 之后，合乎 rPr 的元素顺序）
PHE <- "<w:rPr><w:rStyle w:val=\"Placeholder\" /><w:rFonts w:hint=\"eastAsia\" /></w:rPr>"; nphe <- nocc(doc, PHE)
doc <- gsub(PHE, "<w:rPr><w:rStyle w:val=\"Placeholder\" /><w:rFonts w:hint=\"eastAsia\" /><w:highlight w:val=\"yellow\" /></w:rPr>", doc, fixed = TRUE)
rr <- regmatches(doc, gregexpr("<w:r>(?:(?!</w:r>).)*</w:r>", doc, perl = TRUE))[[1]]; rph <- rr[grepl("<w:rStyle w:val=\"Placeholder\" />", rr, fixed = TRUE)]
stopifnot(length(rph) == nph + nphe, all(grepl("<w:highlight w:val=\"yellow\" /></w:rPr>", rph, fixed = TRUE)))
lg("黄色占位（Placeholder 字符样式的文字段）%d 段（其中含汉字、带 eastAsia 字体提示的 %d 段）", nph + nphe, nphe); nph <- nph + nphe
wrx(doc, file.path(TO, "word", "document.xml"))
# ---------- numbering 的 nsid 补足 8 位（同 U64） ----------
num <- rdx(file.path(TO, "word", "numbering.xml")); mm <- gregexpr("w:nsid w:val=\"([0-9A-Fa-f]+)\"", num, perl = TRUE); vv <- sub("^w:nsid w:val=\"([0-9A-Fa-f]+)\"$", "\\1", regmatches(num, mm)[[1]]); seen <- character()
nv <- vapply(vv, function(v) { if (nchar(v) < 8) { k <- 1L; repeat { c2 <- paste0(sprintf(paste0("%0", 8 - nchar(v), "X"), k), v); if (!(c2 %in% seen)) break; k <- k + 1L }; v <- c2 }; seen <<- c(seen, v); sprintf("w:nsid w:val=\"%s\"", v) }, "", USE.NAMES = FALSE)
if (length(vv)) regmatches(num, mm) <- list(nv); wrx(num, file.path(TO, "word", "numbering.xml"))
wrx(REF_SETTINGS, file.path(TO, "word", "settings.xml"))
OUT <- file.path(OUTDIR, "manuscript_v18pre.docx"); zipw(TO, OUT, c("[Content_Types].xml", setdiff(OL, "[Content_Types].xml")))
saveRDS(list(LOG = LOG, PV = PV, FMD_md5 = md5(FMD), REF_md5 = md5(REF), KP_md5 = md5(KPF), PHS = PHS), file.path(OB, "U72_build_submission_record.rds"))
writeLines(c(sprintf("U72 投稿版 docx：%s（%s；%s）", OUT, PV, format(Sys.time(), "%Y-%m-%d %H:%M")), paste0("- ", LOG)), file.path(OB, "U72_build_submission_log.txt"), useBytes = TRUE)
cat(sprintf("built %s; %s\n", OUT, paste(LOG, collapse = " | ")))
