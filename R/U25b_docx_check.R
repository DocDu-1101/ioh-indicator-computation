# ============================================================
# U25b 第 7 步：Word 文档核对（R15 的方法，R15_docx_check.R 为 R0 已跟踪文件，不修改）→ output_safe/U25b_docx_check.txt
#   只读 manuscript/manuscript_v4.docx、supplement_v4.docx 与对应的 .md、Word 步骤的报告（output_safe/U25b_docx_word_*.txt）；不读患者数据
#   正文：不嵌入图（图另附）；顺序 References → Table 1 → Table 2 → Figure legends；图注 1–4 与 md 逐字一致；两张表逐格与 md 相同；
#         全文数字与词语的多重集合与 md 相同（文字未被改动）；图、表、补充编号的引用都有对应；Times New Roman 12 pt、双倍行距、行号、页码、黑色标题
#   补充材料：12 张图各在图注之后、图注与 md 一致；S1–S14 各节存在；表数与 md 相同；全文数字与词语与 md 相同；1.5 倍行距、行号、页码、黑色标题
#   for_review 中带日期的副本与 manuscript/ 中的文件逐字节相同
#   运行：Rscript --vanilla R/U25b_docx_check.R（只用 base R；本机载包时常出现环境错误）
# ============================================================
OUT <- "output_safe"; FR <- file.path("manuscript", "for_review"); DT <- "20261023"
DOC <- c(manuscript_v4 = "manuscript/manuscript_v4.docx", supplement_v4 = "manuscript/supplement_v4.docx")
CP <- c(manuscript_v4 = file.path(FR, sprintf("manuscript_v4_%s.docx", DT)), supplement_v4 = file.path(FR, sprintf("supplement_v4_%s.docx", DT)))
L <- character(); RES <- logical()
ok <- function(id, desc, pass, detail = "") { RES[id] <<- isTRUE(pass); L <<- c(L, sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
xml_of <- function(docx, part) { td <- tempfile(); dir.create(td); unzip(docx, files = part, exdir = td); paste(readLines(file.path(td, part), warn = FALSE, encoding = "UTF-8"), collapse = "") }
parts <- function(docx) unzip(docx, list = TRUE)$Name
unent <- function(t) gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t)))))
ptext <- function(s) { t <- regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]; unent(paste(gsub("<[^>]+>", "", t), collapse = "")) }
paras <- function(x) { p <- regmatches(x, gregexpr("<w:p[ >].*?</w:p>", x, perl = TRUE))[[1]]
  data.frame(txt = vapply(p, ptext, "", USE.NAMES = FALSE), img = grepl("<a:blip ", p), sty = vapply(p, function(s) { m <- regmatches(s, regexpr('<w:pStyle w:val="[^"]+"', s)); if (length(m)) sub('.*w:val="', "", sub('"$', "", m)) else "" }, "", USE.NAMES = FALSE),
             stringsAsFactors = FALSE) }
tables <- function(x) lapply(regmatches(x, gregexpr("<w:tbl>.*?</w:tbl>", x, perl = TRUE))[[1]], function(tb) lapply(regmatches(tb, gregexpr("<w:tr[ >].*?</w:tr>", tb, perl = TRUE))[[1]], function(tr)
  vapply(regmatches(tr, gregexpr("<w:tc>.*?</w:tc>", tr, perl = TRUE))[[1]], function(tc) nb(paste(vapply(regmatches(tc, gregexpr("<w:p[ >].*?</w:p>", tc, perl = TRUE))[[1]], ptext, ""), collapse = " ")), "", USE.NAMES = FALSE)))
NBSP <- intToUtf8(160)
nb <- function(s) gsub("^ +| +$", "", gsub(paste0("[", NBSP, "[:space:]]+"), " ", s))         # 空白（含不换行空格）合并、去首尾；不用 trimws（本机多次在其中的 match.arg 报 locked binding）
cells_norm <- function(r) { r <- gsub("`", "", r, fixed = TRUE); while (length(r) && r[length(r)] == "") r <- r[-length(r)]; r }   # 行内代码的反引号；pandoc 为不齐的行补的空格子
heading_ids <- function(docx) { st <- xml_of(docx, "word/styles.xml"); s <- regmatches(st, gregexpr("<w:style [^>]*>.*?</w:style>", st, perl = TRUE))[[1]]   # Word 重存后标题样式的 ID 为 1、2…（中文版），按样式名判断
  s <- s[grepl('<w:name w:val="(heading [1-6]|Title)"', s)]; sub('^.*w:styleId="([^"]+)".*$', "\\1", regmatches(s, regexpr('w:styleId="[^"]+"', s))) }
fence <- function(x) cumsum(grepl("^```", x)) %% 2 == 1 | grepl("^```", x)
md_plain <- function(s) { s <- gsub("<sup>([^<]+)</sup>", "\\1", s); s <- gsub("\\*\\*", "", s); s <- gsub("&nbsp;", " ", s, fixed = TRUE); s }
# 词语与数字的多重集合：英文词、数字（含千分位与小数）、汉字逐字
toks <- function(s) { s <- gsub("[ ]", " ", s); unlist(regmatches(s, gregexpr("[A-Za-z]+|[0-9]+(?:[.,][0-9]+)*|[一-鿿]|_", s, perl = TRUE))) }   # 含下划线（防止被当作斜体标记丢失）
md_toks <- function(md, code_ok = TRUE) { f <- fence(md); keep <- !grepl("^<!--", md) & md != "---" & !grepl("^!\\[", md) & !grepl("^\\|( *:?-+:? *\\|)+ *$", md) & !grepl("^```", md)
  x <- md[keep]; fx <- f[keep]; x[!fx] <- sub("^[0-9]+[.] ", "", x[!fx]); x[!fx] <- md_plain(x[!fx]); x[!fx] <- gsub("\\\\([[:punct:]])", "\\1", x[!fx]); toks(paste(x, collapse = "\n")) }
# 字面星号：md 中代码块与行内代码里的「*」全部保留；其余文字中去掉「**」与成对的斜体标记（规则同 R/U25b_build_docx.R 的 EMPH）后剩下的「*」应原样出现在 docx 中
EMPH <- "(?<![^\\s(])\\*(?=[^\\s*])[^*]*?(?<=[^\\s*])\\*(?![^\\s.,;:)\\]])"
nstar <- function(s) nchar(gsub("[^*]", "", s))
star_expected <- function(md) { f <- fence(md); tot <- 0L
  for (i in seq_along(md)) { l <- md[i]; if (grepl("^```", l) || grepl("^!\\[", l) || grepl("^<!--", l)) next
    if (f[i]) { tot <- tot + nstar(l); next }
    p <- strsplit(l, "`", fixed = TRUE)[[1]]
    for (j in seq_along(p)) tot <- tot + if (j %% 2 == 0) nstar(p[j]) else { n4 <- lengths(regmatches(p[j], gregexpr("****", p[j], fixed = TRUE)))   # 连续 4 个星号（v3a 起原文两处标题的嵌套粗体）pandoc 输出为文字
      4L * n4 + nstar(gsub(EMPH, "", gsub("**", "", gsub("****", "", p[j], fixed = TRUE), fixed = TRUE), perl = TRUE)) } }
  tot }
cmp <- function(a, b) { ta <- table(a); tb <- table(b); k <- union(names(ta), names(tb)); d <- as.integer(ta[k]); d[is.na(d)] <- 0L; e <- as.integer(tb[k]); e[is.na(e)] <- 0L
  list(same = all(d == e), diff = if (any(d != e)) paste(head(sprintf("%s md %d / docx %d", k[d != e], d[d != e], e[d != e]), 12), collapse = "；") else "") }
md_tables <- function(md) { f <- fence(md); is_t <- grepl("^[|]", md) & !f; is_sep <- grepl("^\\|( *:?-+:? *\\|)+ *$", md); r <- rle(is_t); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  lapply(which(r$values), function(i) { rows <- md[starts[i]:ends[i]]; rows <- rows[!is_sep[starts[i]:ends[i]]]
    lapply(rows, function(l) nb(md_plain(gsub("\\|", "|", strsplit(sub("^[|]", "", sub("(?<!\\\\)[|] *$", "", l, perl = TRUE)), "(?<!\\\\)[|]", perl = TRUE)[[1]], fixed = TRUE)))) }) }   # 单元格中的「\|」是文字
style_ok <- function(docx, line) { st <- xml_of(docx, "word/styles.xml"); dd <- regmatches(st, regexpr("<w:docDefaults>.*?</w:docDefaults>", st, perl = TRUE))
  hs <- regmatches(st, gregexpr('<w:style [^>]*>(?:(?!</w:style>).)*?<w:name w:val="(heading [1-6]|Title)"/?>.*?</w:style>', st, perl = TRUE))[[1]]
  c(font = grepl('w:ascii="Times New Roman"', dd), size = grepl('<w:sz w:val="24"', dd), spacing = grepl(sprintf('w:line="%s"', line), dd), black = length(hs) > 0 && all(grepl('<w:color w:val="000000"', hs))) }
foot_page <- function(docx) { f <- grep("^word/footer[0-9]*[.]xml$", parts(docx), value = TRUE); length(f) > 0 && any(vapply(f, function(p) grepl("PAGE", xml_of(docx, p), fixed = TRUE), TRUE)) }
word_rep <- function(nm) { f <- file.path(OUT, sprintf("U25b_docx_word_%s.txt", nm)); if (file.exists(f)) readLines(f, warn = FALSE) else character() }
L <- c(sprintf("Word 文档核对（U25b，R15 的方法）    生成时间：%s", format(Sys.time(), "%Y-%m-%d %H:%M")), "")
# ============================================================
# 正文
# ============================================================
nm <- "manuscript_v4"; x <- xml_of(DOC[[nm]], "word/document.xml"); P <- paras(x); md <- readLines("manuscript/manuscript_v4.md", encoding = "UTF-8", warn = FALSE)
ok("m.noimg", "正文：不嵌入图（图另附 manuscript/figures_v4/Figure1–4）", sum(P$img) == 0 && all(file.exists(file.path("manuscript/figures_v4", paste0("Figure", rep(1:4, each = 2), c(".png", ".pdf"))))), sprintf("图片 %d 张", sum(P$img)))
HID <- list(m = heading_ids(DOC[["manuscript_v4"]]), s = heading_ids(DOC[["supplement_v4"]]))
hd <- which(P$sty %in% HID$m); H <- P$txt[hd]; pos <- function(h) { i <- which(H == h); if (length(i) == 1) i else NA }
ord <- vapply(c("Declarations", "References", "Table 1", "Table 2", "Figure legends"), pos, 0)
ok("m.order", "正文：Declarations → References → Table 1 → Table 2 → Figure legends（表在参考文献之后）", !anyNA(ord) && !is.unsorted(ord) && ord[["Figure legends"]] == length(H), paste(names(ord), collapse = " → "))
for (k in 1:4) { i <- which(startsWith(P$txt, sprintf("Figure %d.", k))); src <- md_plain(md[startsWith(md, sprintf("**Figure %d.**", k))])
  ok(sprintf("m.fig%d.txt", k), sprintf("正文：Figure %d 的图注与 md 逐字一致", k), length(i) == 1 && length(src) == 1 && nb(P$txt[i]) == nb(src)) }
TW <- tables(x); TM <- md_tables(md)
same_tab <- function(a, b) length(a) == length(b) && all(mapply(function(r, s) { r <- cells_norm(r); s <- cells_norm(s); length(r) == length(s) && all(r == s) }, a, b))
ok("m.tables", "正文：两张表逐格与 md 相同（Table 1：表头与 42 行；Table 2：表头与 18 行）", length(TW) == 2 && length(TM) == 2 && same_tab(TW[[1]], TM[[1]]) && same_tab(TW[[2]], TM[[2]]),
   sprintf("Word 表 %d 张（%s 行）；md 表 %d 张（%s 行）", length(TW), paste(lengths(TW), collapse = "、"), length(TM), paste(lengths(TM), collapse = "、")))
c1 <- cmp(md_toks(md), toks(paste(c(P$txt), collapse = "\n")))
ok("m.text", "正文：全文的数字与词语（多重集合）与 manuscript_v4.md 相同（文字与数字未被改动）", c1$same, if (c1$same) sprintf("%d 个词语与数字", length(md_toks(md))) else c1$diff)
se <- star_expected(md); sd <- nstar(paste(P$txt, collapse = ""))
ok("m.star", "正文：字面星号（非斜体标记的「*」）都保留", se == sd, sprintf("md 应有 %d 个；docx %d 个", se, sd))
SX <- paras(xml_of(DOC[["supplement_v4"]], "word/document.xml"))
alltxt <- paste(P$txt, collapse = "\n"); refs <- function(t, pat) unique(regmatches(t, gregexpr(pat, t, perl = TRUE))[[1]])
fr <- unique(unlist(lapply(refs(alltxt, "Figs?[.] [0-9]+(?:[–-][0-9]+)?"), function(r) { n <- as.integer(strsplit(sub("^Figs?[.] ", "", r), "[–-]")[[1]]); if (length(n) == 2) n[1]:n[2] else n })))
tr <- as.integer(sub("Table ", "", refs(alltxt, "Table [0-9]+"))); sr <- sub("Supplementary Material ", "", refs(alltxt, "Supplementary Material S[0-9]+"))
ok("m.xref", "正文：引用的图（Fig.）都有图注，表都有表，补充编号都在 supplement_v4.docx 中有节",
   all(vapply(fr, function(k) any(startsWith(P$txt, sprintf("Figure %d.", k))), TRUE)) && all(vapply(tr, function(k) any(startsWith(P$txt, sprintf("Table %d.", k))), TRUE)) &&
     all(vapply(sr, function(s) any(startsWith(SX$txt, paste0(s, ". ")) & SX$sty %in% HID$s), TRUE)),
   sprintf("图 %s；表 %s；补充 %s", paste(sort(fr), collapse = ","), paste(sort(tr), collapse = ","), paste(sort(sr), collapse = ",")))
so <- style_ok(DOC[[nm]], "480"); wr <- word_rep(nm)
ok("m.format", "正文：Times New Roman 12 pt、双倍行距（line 480）、连续行号、页码、标题黑色（styles.xml、document.xml、页脚）",
   all(so) && grepl("<w:lnNumType", x, fixed = TRUE) && foot_page(DOC[[nm]]), paste(sprintf("%s=%s", names(so), so), collapse = "；"))
ok("m.word", "正文：Word 中测得双倍行距（24 pt）、行号开启、Times New Roman 12 pt、无图片、有页码，两张表不超过版心宽度；报告晚于 docx",
   length(wr) > 0 && any(grepl("line numbering=-1; body font=Times New Roman 12pt; line spacing=24pt (rule 2); tables=2; inline shapes=0; page numbers=1", wr, fixed = TRUE)) &&
     sum(grepl("^table [12]: 9 pt;.*fits=True$", wr)) == 2 && file.info(file.path(OUT, sprintf("U25b_docx_word_%s.txt", nm)))$mtime >= file.info(DOC[[nm]])$mtime, paste(wr, collapse = " ｜ "))
# ============================================================
# 补充材料
# ============================================================
nm <- "supplement_v4"; x <- xml_of(DOC[[nm]], "word/document.xml"); P <- SX; md <- readLines("manuscript/supplement_v4.md", encoding = "UTF-8", warn = FALSE)
caps <- sub("^\\*\\*(Figure S[0-9.]+[a-z]?)[.]\\*\\*.*$", "\\1", md[grepl("^\\*\\*Figure S[0-9.]+[a-z]?[.]\\*\\*", md) & !fence(md)])
ok("s.nimg", "补充材料：图片 12 张", sum(P$img) == 12 && length(caps) == 12, sprintf("图片 %d 张；md 图注 %d 条", sum(P$img), length(caps)))
fig_ok <- vapply(caps, function(k) { i <- which(startsWith(P$txt, paste0(k, "."))); if (length(i) != 1) return(FALSE)
  j <- i + 1; while (j <= nrow(P) && !P$img[j] && !nzchar(nb(P$txt[j]))) j <- j + 1
  src <- md_plain(md[startsWith(md, paste0("**", k, ".**"))]); j <= nrow(P) && P$img[j] && length(src) == 1 && nb(P$txt[i]) == nb(src) }, TRUE)
ok("s.figs", "补充材料：每条图注之后紧接图片，图注与 md 逐字一致（Figure S4.8a–i、S5.6a–c）", all(fig_ok), sprintf("%d / %d", sum(fig_ok), length(fig_ok)))
hs <- P$txt[P$sty %in% HID$s]
ok("s.sections", "补充材料：S1–S14 各节与新旧编号对照表都在", all(vapply(paste0("S", 1:14, ". "), function(s) sum(startsWith(hs, s)) == 1, TRUE)) && any(hs == "Numbering map: draft v3a to draft v4"))
TW <- tables(x); TM <- md_tables(md)
ok("s.tables", "补充材料：表数与 md 相同，每张表的行数与单元格文字与 md 相同", length(TW) == length(TM) && all(mapply(same_tab, TW, TM)), sprintf("Word 表 %d 张；md 表 %d 张", length(TW), length(TM)))
c2 <- cmp(md_toks(md), toks(paste(P$txt, collapse = "\n")))
ok("s.text", "补充材料：全文的数字与词语（多重集合）与 supplement_v4.md 相同（文字与数字未被改动）", c2$same, if (c2$same) sprintf("%d 个词语与数字", length(md_toks(md))) else c2$diff)
se <- star_expected(md); sd <- nstar(paste(P$txt, collapse = ""))
ok("s.star", "补充材料：字面星号（非斜体标记的「*」）都保留（如 U24_*、*.R、1.090*）", se == sd, sprintf("md 应有 %d 个；docx %d 个", se, sd))
so <- style_ok(DOC[[nm]], "360"); wr <- word_rep(nm)
ok("s.format", "补充材料：Times New Roman 12 pt、1.5 倍行距（line 360）、连续行号、页码、标题黑色", all(so) && grepl("<w:lnNumType", x, fixed = TRUE) && foot_page(DOC[[nm]]), paste(sprintf("%s=%s", names(so), so), collapse = "；"))
ok("s.word", "补充材料：Word 中测得 1.5 倍行距（18 pt）、行号开启、Times New Roman 12 pt、有页码；报告晚于 docx",
   length(wr) > 0 && any(grepl("line numbering=-1; body font=Times New Roman 12pt; line spacing=18pt (rule 1)", wr, fixed = TRUE)) && any(grepl("page numbers=1", wr, fixed = TRUE)) &&
     file.info(file.path(OUT, sprintf("U25b_docx_word_%s.txt", nm)))$mtime >= file.info(DOC[[nm]])$mtime, paste(wr, collapse = " ｜ "))
# ============================================================
# 副本与汇总
# ============================================================
md5 <- function(f) unname(tools::md5sum(f))
ok("copies", "for_review 中带日期的副本与 manuscript/ 中的 docx 逐字节相同", all(file.exists(CP)) && all(md5(CP) == md5(DOC)), paste(basename(CP), collapse = "、"))
pg <- vapply(names(DOC), function(n) { w <- word_rep(n); m <- regmatches(w, regexpr("pages=[0-9]+", w)); if (length(m)) sub("pages=", "", m[1]) else "?" }, "")
L <- c(L, "", sprintf("页数（Word）：正文 %s 页；补充材料 %s 页", pg[["manuscript_v4"]], pg[["supplement_v4"]]),
       sprintf("合计：%d 项；PASS %d；FAIL %d", length(RES), sum(RES), sum(!RES)), "", sprintf("结论：%s", if (all(RES)) "PASS" else "FAIL"), "",
       "被核对文件：", sprintf("MD5 %s %s", md5(c(DOC, CP, "manuscript/manuscript_v4.md", "manuscript/supplement_v4.md")), c(DOC, CP, "manuscript/manuscript_v4.md", "manuscript/supplement_v4.md")))
writeLines(enc2utf8(L), file.path(OUT, "U25b_docx_check.txt"), useBytes = TRUE)
cat(sprintf("docx check: %d items, %d FAIL\n", length(RES), sum(!RES)))
