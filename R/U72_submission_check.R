# ============================================================
# U72（v18 试组装第 2 步与补充 01）：投稿版 manuscript_v18pre.docx 与 PDF 的读回核对 → output_safe/U72_submission_check.md
#   P  逐段：docx 的全部非空段落（含表格各格）与 manuscript_v18pre.md 逐段比较（引号统一为直引号后逐字相同）。md 一侧照组装的规则展开：标题页每行一段；去掉 Key Points 一节、分隔线、
#      「## Table 1/2」小标题；表格每格一段；去掉 #、**、*、<sup> 标记与列表符号
#   T1 文字：docx 全部段落的词语与数字多重集合，与送进 pandoc 的 _v18_build/v18pre_for_docx.md 相同（同 U69 的 T1）
#   F1 版式：四边页边距 1 英寸；两表固定列宽 4464/1656/1656/1584、每行不跨页、只有首行重复表头；表内段落、表题、表注段前段后 0、Word 的双倍行距（w:line 480、lineRule auto；补充 01 第 1 节）；
#      表题与下一段同页；无行号；页脚有页码；分页 7 处；不嵌入图；没有 Key Points
#   H  占位：每个 Placeholder 文字段都有黄色；各段中黄色的文字依次正好是 md 中的 11 处占位（[待确认 10、[v18： 1）；占位之外没有汉字（写明占位之内的汉字数）
#   KP Key Points：manuscript/KeyPoints_v18.md 中的一节与 md 中的原文相同
#   W  Word（R/U72_submission_word.ps1，只读打开）：XML 都格式良好；无行号、有页码；正文 12 号 Times New Roman；两表段落为双倍行距；两表连同表注的页数只记录；任一表超过 4 页才停（补充 01）
#   PDF Word 导出的 PDF（_v18_build/manuscript_v18pre.pdf）：晚于 docx；页数与 Word 量得的相同；词语与数字多重集合 = docx 的 + 每页页脚的页码 1…N
#   R  两次生成逐部分相同（output_safe/U72_readback_submission.md）
#   运行：Rscript --vanilla R/U72_submission_check.R [docx，默认 manuscript/manuscript_v18pre.docx]
# ============================================================
rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character(); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; OB <- file.path(MS, "_v18_build")
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
tw <- function(s) gsub("^[\\h\\v]+|[\\h\\v]+$", "", s, perl = TRUE)
DOCX <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else file.path(MS, "manuscript_v18pre.docx"); FMD <- file.path(OB, "v18pre_for_docx.md"); SRC <- file.path(MS, "manuscript_v18pre.md")
PDF <- file.path(OB, "manuscript_v18pre.pdf"); WF <- file.path("output_safe", "U72_docx_word_manuscript_v18pre.txt"); KPF <- file.path(MS, "KeyPoints_v18.md")
TR <- rd(file.path("output_safe", "U72_text.md")); M18 <- unique(sub("^.*`manuscript/manuscript_v18pre[.]md`（MD5 ([0-9a-f]{32})，.*$", "\\1", TR[grepl("`manuscript/manuscript_v18pre.md`（MD5 ", TR, fixed = TRUE)]))
stopifnot(length(M18) == 1, md5(SRC) == M18, file.exists(DOCX), file.exists(FMD))
L <- character(); RES <- logical()
ok <- function(id, desc, pass, detail = "") { RES[id] <<- isTRUE(pass); L <<- c(L, sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
part <- function(docx, p) { td <- tempfile("u72c_"); dir.create(td); utils::unzip(docx, files = p, exdir = td); rdx(file.path(td, p)) }
unent <- function(t) gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
ptext <- function(s) unent(paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""))
PARX <- "<w:p[ >](?:(?!</w:p>).)*</w:p>|<w:p/>"
paras <- function(x) vapply(regmatches(x, gregexpr(PARX, x, perl = TRUE))[[1]], ptext, "", USE.NAMES = FALSE)
nz <- function(s) chartr("’‘“” ", "''\"\" ", s)
toks <- function(s) unlist(regmatches(s, gregexpr("[A-Za-z]+|[0-9]+(?:[.,][0-9]+)*|_", s, perl = TRUE)))
tdiff <- function(a, b) { k <- sort(union(a, b)); d <- vapply(k, function(v) sum(b == v) - sum(a == v), 0L); d[d != 0] }
HANX <- paste0("[", intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), "]")
X <- part(DOCX, "word/document.xml"); PD <- tw(nz(paras(X))); PDn <- PD[nzchar(PD)]
# ---------- P：逐段与 manuscript_v18pre.md ----------
M <- rd(SRC); k0 <- which(M == "## Key Points"); stopifnot(length(k0) == 1); sep <- which(M == "---"); k1 <- min(sep[sep > k0])
KPL <- M[k0:(k1 - 1)]; M2 <- M[-(k0:(k1 - 1))]
M2 <- M2[nzchar(M2) & M2 != "---" & !grepl("^## Table [12]$", M2) & !grepl("^\\|[- |]+\\|$", M2)]
expand <- function(z) if (startsWith(z, "|")) tw(strsplit(sub("^\\|", "", sub("\\|$", "", z)), "|", fixed = TRUE)[[1]]) else z
EP <- unlist(lapply(M2, expand), use.names = FALSE)
EP <- gsub("<sup>|</sup>", "", EP); EP <- gsub("**", "", EP, fixed = TRUE); EP <- gsub("*", "", EP, fixed = TRUE); EP <- sub("^#+ ", "", EP); EP <- sub("^- ", "", EP); EP <- sub("^[0-9]+[.] ", "", EP)
EP <- tw(nz(EP)); EP <- EP[nzchar(EP)]
nP <- min(length(EP), length(PDn)); mis <- which(EP[seq_len(nP)] != PDn[seq_len(nP)])
okP <- length(EP) == length(PDn) && !length(mis)
ok("P", "逐段：docx 的全部非空段落（含表格各格）与 manuscript_v18pre.md（按组装规则展开：标题页每行一段，去掉 Key Points、分隔线与 Table 1/2 小标题，表格每格一段，去掉 Markdown 标记）逐段逐字相同（引号统一为直引号）", okP,
   sprintf("docx %d 段，md %d 段；不同 %d 段%s", length(PDn), length(EP), length(mis), if (length(mis)) paste0("（第一处：第 ", mis[1], " 段）") else ""))
# ---------- T1：docx 与送进 pandoc 的 md ----------
F <- rdx(FMD); F <- gsub("```\\{=openxml\\}\n.*?\n```", "", F, perl = TRUE)
FL <- strsplit(F, "\n", fixed = TRUE)[[1]]; FL <- FL[!startsWith(FL, ":::") & !grepl("^\\|[- |]+\\|$", FL)]
FL <- gsub("\\[\\\\\\[(.*?)\\\\\\]\\]\\{custom-style=\"Placeholder\"\\}", "[\\1]", FL, perl = TRUE)
FL <- gsub("\\^([^^]*)\\^", "\\1", FL); FL <- gsub("\\\\(.)", "\\1", FL, perl = TRUE); FL <- gsub("**", "", FL, fixed = TRUE); FL <- sub("^[0-9]+[.] ", "", FL)
tm <- toks(nz(paste(FL, collapse = "\n"))); td <- toks(paste(PDn, collapse = "\n")); d1 <- tdiff(tm, td)
ok("T1", "文字：docx 全部段落（含表格）的词语与数字多重集合，与送进 pandoc 的 v18pre_for_docx.md 相同", !length(d1), if (length(d1)) paste(sprintf("%s %+d", names(d1), d1), collapse = "，") else sprintf("%d 个词语与数字", length(td)))
# ---------- F1：版式 ----------
pg <- unique(regmatches(X, gregexpr("<w:pgMar [^>]*/>", X, perl = TRUE))[[1]])
ok_m <- length(pg) == 1 && all(vapply(c("top", "right", "bottom", "left"), function(a) grepl(sprintf("w:%s=\"1440\"", a), pg, fixed = TRUE), TRUE))
SP2 <- "<w:spacing w:before=\"0\" w:after=\"0\" w:line=\"480\" w:lineRule=\"auto\" />"
TB <- regmatches(X, gregexpr("<w:tbl>.*?</w:tbl>", X, perl = TRUE))[[1]]
tb_ok <- vapply(TB, function(t) { gc <- as.integer(sub(".*w:w=\"([0-9]+)\".*", "\\1", regmatches(t, gregexpr("<w:gridCol [^>]*/>", t, perl = TRUE))[[1]]))
  rows <- regmatches(t, gregexpr("<w:tr[ >].*?</w:tr>", t, perl = TRUE))[[1]]; ps <- regmatches(t, gregexpr(PARX, t, perl = TRUE))[[1]]
  identical(gc, c(4464L, 1656L, 1656L, 1584L)) && grepl("<w:tblLayout w:type=\"fixed\" />", t, fixed = TRUE) && all(grepl("<w:cantSplit />", rows, fixed = TRUE)) &&
    grepl("<w:tblHeader />", rows[1], fixed = TRUE) && !any(grepl("<w:tblHeader />", rows[-1], fixed = TRUE)) && all(grepl(SP2, ps, fixed = TRUE)) && !grepl("lineRule=\"exact\"", t, fixed = TRUE) }, TRUE, USE.NAMES = FALSE)
cap_note <- vapply(seq_along(TB), function(j) { b <- regexpr(TB[j], X, fixed = TRUE)[[1]]; pre <- substr(X, 1, b - 1); cap <- tail(regmatches(pre, gregexpr(PARX, pre, perl = TRUE))[[1]], 1)
  post <- substring(X, b + nchar(TB[j])); note <- regmatches(post, regexpr(PARX, post, perl = TRUE))
  grepl(SP2, cap, fixed = TRUE) && grepl("<w:keepNext />", cap, fixed = TRUE) && grepl(SP2, note, fixed = TRUE) && startsWith(ptext(cap), sprintf("Table %d.", j)) }, TRUE)
FT <- utils::unzip(DOCX, list = TRUE)$Name; foot <- FT[grepl("^word/footer[0-9]+[.]xml$", FT)]; pagef <- any(vapply(foot, function(f) grepl("PAGE", part(DOCX, f), fixed = TRUE), TRUE))
nmedia <- sum(startsWith(FT, "word/media/")); ndraw <- nocc(X, "<w:drawing>"); npb <- nocc(X, "<w:pageBreakBefore />"); nkp <- nocc(X, "Key Points")
ok("F1", "版式：页边距 1 英寸；两表固定列宽 4464/1656/1656/1584、每行不跨页、只有首行重复表头；表内、表题、表注段前段后 0、双倍行距（line 480、auto）；表题与下一段同页；无行号；页脚有页码；分页 7 处；不嵌入图；没有 Key Points",
   ok_m && length(TB) == 2 && all(tb_ok) && all(cap_note) && !grepl("lnNumType", X, fixed = TRUE) && pagef && npb == 7 && nmedia == 0 && ndraw == 0 && nkp == 0,
   sprintf("页边距 %s；表 %d 张，版式 %s；表题与表注 %s；行号 %s；页脚 PAGE %s；分页 %d 处；图片 %d 个、drawing %d 处；Key Points %d 处", if (ok_m) "1440×4" else paste(pg, collapse = " "), length(TB), paste(ifelse(tb_ok, "是", "否"), collapse = "/"),
     paste(ifelse(cap_note, "是", "否"), collapse = "/"), if (grepl("lnNumType", X, fixed = TRUE)) "有" else "无", if (pagef) "有" else "无", npb, nmedia, ndraw, nkp))
# ---------- H：占位与汉字 ----------
PHS <- regmatches(paste(M2, collapse = "\n"), gregexpr("\\[(?:待确认|v18：)[^]]*\\]", paste(M2, collapse = "\n"), perl = TRUE))[[1]]
PX <- regmatches(X, gregexpr(PARX, X, perl = TRUE))[[1]]
runs_of <- function(p) regmatches(p, gregexpr("<w:r>(?:(?!</w:r>).)*</w:r>", p, perl = TRUE))[[1]]
rtext <- function(r) unent(paste(gsub("<[^>]+>", "", regmatches(r, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", r, perl = TRUE))[[1]]), collapse = ""))
hl_groups <- character(); outside <- character(); allhl <- TRUE
for (p in PX) { rr <- runs_of(p); if (!length(rr)) next
  isph <- grepl("<w:rStyle w:val=\"Placeholder\" />", rr, fixed = TRUE); ishl <- grepl("<w:highlight w:val=\"yellow\" />", rr, fixed = TRUE); allhl <- allhl && all(ishl[isph]) && all(isph[ishl])
  tx <- vapply(rr, rtext, "", USE.NAMES = FALSE); outside <- c(outside, tx[!ishl])
  g <- cumsum(c(TRUE, diff(ishl) != 0)); for (k in unique(g[ishl])) hl_groups <- c(hl_groups, paste(tx[g == k], collapse = "")) }
hl_groups <- nz(hl_groups); ok_ph <- allhl && identical(hl_groups, nz(PHS)) && length(PHS) == 11
han_out <- sum(lengths(regmatches(outside, gregexpr(HANX, outside)))); han_in <- sum(lengths(regmatches(hl_groups, gregexpr(HANX, hl_groups))))
ok("H", "占位：每个 Placeholder 文字段都有黄色、黄色的都是 Placeholder；各段黄色文字依次正好是 md 中的 11 处占位（[待确认 10、[v18： 1），文字不改；占位之外没有汉字", ok_ph && han_out == 0,
   sprintf("黄色段 %d 处（md 中的占位 %d 处：[待确认 %d、[v18： %d），逐字相同：%s；汉字：占位之内 %d 个（%d 处占位含汉字），占位之外 %d 个", length(hl_groups), length(PHS), sum(startsWith(PHS, "[待确认")), sum(startsWith(PHS, "[v18：")),
     if (identical(hl_groups, nz(PHS))) "是" else "否", han_in, sum(grepl(HANX, hl_groups)), han_out))
# ---------- KP：Key Points 另存 ----------
KT <- rd(KPF); okkp <- length(KT) >= 3 && startsWith(KT[1], "<!-- Key Points of manuscript_v18pre.md") && identical(KT[-(1:2)], sub("\\s+$", "", KPL[seq_len(max(which(nzchar(KPL))))]))
ok("KP", "Key Points：manuscript/KeyPoints_v18.md 在来源说明一行之后，与 manuscript_v18pre.md 中的 Key Points 一节逐行相同", okkp, sprintf("%s（MD5 %s）；%d 行", KPF, if (file.exists(KPF)) md5(KPF) else "—", length(KT)))
# ---------- W：Word ----------
WR <- rd(WF)
tp <- regmatches(WR, regexpr("pages with note=[0-9]+", WR)); tpn <- as.integer(sub("pages with note=", "", tp))
tl <- regmatches(WR, regexpr("table paragraph line spacing=[0-9.]+pt \\(rule [0-9]+\\)", WR)); pages <- as.integer(sub("^.*: pages=([0-9]+);.*$", "\\1", WR[grepl("^manuscript_v18pre: pages=", WR)]))
w_ok <- any(grepl("not well-formed=0", WR, fixed = TRUE)) && any(grepl("sections with line numbering=0;", WR, fixed = TRUE)) && !any(grepl("page-number fields=0;", WR, fixed = TRUE)) &&
  any(grepl("body font=Times New Roman 12pt; body line spacing=24pt (rule 2)", WR, fixed = TRUE)) && length(tpn) == 2 && length(tl) == 2 && all(grepl("(rule 2)", tl, fixed = TRUE)) &&
  any(grepl("inline shapes=0;", WR, fixed = TRUE)) && length(pages) == 1 && file.info(WF)$mtime > file.info(DOCX)$mtime
ok("W", "Word（只读打开）：XML 都格式良好；无行号、有页码；正文 12 号 Times New Roman、双倍行距；两表段落为双倍行距（rule 2）；无嵌入图；量得两表连同表注的页数（只记录）；报告晚于 docx", w_ok,
   paste(c(sprintf("全文 %s 页", if (length(pages)) pages else "—"), sprintf("表 %d 连同表注 %s 页", 1:2, if (length(tpn) == 2) tpn else "—")), collapse = "；"))
STOPW <- length(tpn) == 2 && any(tpn > 4)
# ---------- PDF ----------
okpdf <- FALSE; pdet <- "PDF 不在"
# PDF 中另有三类不在 document.xml 文字中的内容（第一次运行时据差别查明；报告存 _v18_build/U72_submission_check_firstrun.md）：每页页脚的页码 1…N；参考文献的编号 1…38（Word 自动编号，在 numbering.xml）；
#   表格跨页时每页重复的表头行（表 j 的表头行重复次数 = Word 量得的表结束页 − 表题所在页）
nref <- { r0 <- which(M == "## References"); r1 <- min(sep[sep > r0]); sum(grepl("^[0-9]+[.] ", M[r0:r1])) }
cpg <- as.integer(sub("^.* on page ([0-9]+); table ends.*$", "\\1", grep("^table [12]:", WR, value = TRUE))); epg <- as.integer(sub("^.*; table ends on page ([0-9]+);.*$", "\\1", grep("^table [12]:", WR, value = TRUE)))
hdr <- lapply(TB, function(t) { r1 <- regmatches(t, regexpr("<w:tr[ >].*?</w:tr>", t, perl = TRUE)); toks(nz(paste(vapply(regmatches(r1, gregexpr("<w:tc>.*?</w:tc>", r1, perl = TRUE))[[1]], ptext, ""), collapse = " "))) })   # 各格之间加空格
rep_hdr <- if (length(cpg) == 2 && length(epg) == 2) unlist(lapply(1:2, function(j) rep(hdr[[j]], epg[j] - cpg[j])), use.names = FALSE) else character()
if (file.exists(PDF)) { pt <- pdftools::pdf_text(PDF); np <- length(pt); tp2 <- toks(nz(paste(pt, collapse = "\n"))); d3 <- tdiff(c(td, as.character(seq_len(np)), as.character(seq_len(nref)), rep_hdr), tp2)
  okpdf <- file.info(PDF)$mtime > file.info(DOCX)$mtime && length(pages) == 1 && np == pages && length(cpg) == 2 && nref == 38 && !length(d3)
  pdet <- sprintf("%s（MD5 %s）%d 页（Word %s 页）；词语与数字 %d 个，与「docx 的 + 页码 1…%d + 参考文献编号 1…%d + 跨页重复的表头行（表 1 %s 次、表 2 %s 次）」相比的差别：%s", PDF, md5(PDF), np, if (length(pages)) pages else "—", length(tp2), np, nref,
    if (length(cpg) == 2) epg[1] - cpg[1] else "—", if (length(cpg) == 2) epg[2] - cpg[2] else "—", if (length(d3)) paste(sprintf("%s %+d", names(d3), d3), collapse = "，") else "无") }
ok("PDF", "PDF（Word 导出）：晚于 docx；页数与 Word 量得的相同；词语与数字多重集合 = docx 的 + 每页页码 + 参考文献编号 + 跨页重复的表头行", okpdf, pdet)
# ---------- R：两次生成 ----------
RB <- rd(file.path("output_safe", "U72_readback_submission.md")); ok("R", "两次生成逐部分相同（docProps 除外）", any(grepl("^结论：PASS", RB)), paste(grep("^结论", RB, value = TRUE), collapse = ""))
okall <- all(RES)
writeLines(c("# U72：投稿版 manuscript_v18pre.docx 与 PDF 的读回核对（R/U72_submission_check.R 自动生成）", "",
  sprintf("生成：%s。manuscript_v18pre.docx（MD5 %s）；v18pre_for_docx.md（MD5 %s）；manuscript_v18pre.md（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(DOCX), md5(FMD), md5(SRC)), "",
  sprintf("结论：%s", if (okall) "PASS" else "FAIL"),
  sprintf("Word 量得的表页数（只记录）：表 1 %s 页、表 2 %s 页（连同表注）；全文 %s 页；停下条件（补充 01：任一表连同表注超过 4 页）：%s", if (length(tpn) == 2) tpn[1] else "—", if (length(tpn) == 2) tpn[2] else "—", if (length(pages)) pages else "—", if (STOPW) "**触发**" else "未触发"), "", L, "",
  if (length(mis)) c("逐段不同之处（前 5 处；本稿的段号｜md 一侧｜docx 一侧，各前 120 个字符）：", "", sprintf("- 第 %d 段｜%s｜%s", head(mis, 5), substr(EP[head(mis, 5)], 1, 120), substr(PDn[head(mis, 5)], 1, 120)), "") else character()),
  file.path("output_safe", "U72_submission_check.md"), useBytes = TRUE)
cat(sprintf("submission check %s: %s; table pages %s; stop %s\n", if (okall) "PASS" else "FAIL", paste(names(RES), ifelse(RES, "ok", "FAIL"), collapse = " "), paste(tpn, collapse = "/"), STOPW))
