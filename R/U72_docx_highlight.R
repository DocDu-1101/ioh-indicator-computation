# ============================================================
# U72（v18 试组装第 4、5 步）：补充材料与在线档案 docx 中的占位与标记加黄色底纹（pandoc 之后、R/U72_docx_format.ps1 之前）
#   标记：[待定：…]、[待确认…]、[v18：…]（中文，试组装中汉字只许出现在其中）与在线档案 A14 中作者还没确认的 P 编号方括号（[P01: …] 等与 [P11]）
#   做法：逐段把各文字段（只含一个 w:t 的 w:r）的文字连起来，找出标记；标记所在的文字段在标记的边界处切开，标记部分的 rPr 加 <w:highlight w:val="yellow" />（放在 rPr 中规定的位置），其余文字与格式不变
#   断言：md 中的标记都被找到，且每处的文字都在一段之内、都由普通文字段组成；docx 中黄色文字连起来与 md 中的标记逐个相同
#   docx（zip）由 R/U60_zip.ps1 按原来的条目顺序写回
#   运行：Rscript --vanilla R/U72_docx_highlight.R <名>（manuscript/<名>.docx 与 manuscript/<名>.md）
# ============================================================
NAME <- commandArgs(TRUE)[1]; stopifnot(NAME %in% c("supplement_v18pre", "online_archive_v18pre"))
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }; wrx <- function(x, f) writeBin(charToRaw(enc2utf8(x)), f)
unent <- function(t) { t <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
  m <- gregexpr("&#[0-9]+;", t); regmatches(t, m) <- lapply(regmatches(t, m), function(v) vapply(v, function(e) intToUtf8(as.integer(gsub("[&#;]", "", e))), "")); t }   # 数字实体（pandoc 把 ' 写成 &#39;）
ent <- function(t) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", t, fixed = TRUE), fixed = TRUE), fixed = TRUE)
RX <- "\\[(?:待定|待确认|v18)[^\\]]*\\]|\\[P[0-9]{2}(?::[^\\]]*)?\\]"   # 补充 02：P 编号含 A14.5 末句的 [P11]（两位数字，可不带冒号与说明）
DOCX <- file.path("manuscript", paste0(NAME, ".docx")); MD <- file.path("manuscript", paste0(NAME, ".md"))
mdl <- readLines(MD, encoding = "UTF-8", warn = FALSE); PHM <- unlist(regmatches(mdl, gregexpr(RX, mdl, perl = TRUE)))
TD <- tempfile("u72hl_"); dir.create(TD); utils::unzip(DOCX, exdir = TD); OL <- utils::unzip(DOCX, list = TRUE)$Name; OL <- OL[!endsWith(OL, "/")]
doc <- rdx(file.path(TD, "word", "document.xml"))
AFTER <- "<w:(?:u|effect|bdr|shd|fitText|vertAlign|rtl|cs|em|lang|eastAsianLayout|specVanish|oMath)[ />]"
add_hl <- function(rpr) { if (!nzchar(rpr)) return("<w:rPr><w:highlight w:val=\"yellow\" /></w:rPr>"); k <- regexpr(AFTER, rpr, perl = TRUE)[[1]]
  if (k > 0) paste0(substr(rpr, 1, k - 1), "<w:highlight w:val=\"yellow\" />", substring(rpr, k)) else sub("</w:rPr>$", "<w:highlight w:val=\"yellow\" /></w:rPr>", rpr) }
SIMPLE <- "^<w:r>((?:<w:rPr>(?:(?!</w:rPr>).)*</w:rPr>)?)<w:t(?: [^>]*)?>([^<]*)</w:t></w:r>$"
FOUND <- character(); NSPLIT <- 0L
hl_par <- function(p) {
  rm <- gregexpr("<w:r>(?:(?!</w:r>).)*</w:r>", p, perl = TRUE); R <- regmatches(p, rm)[[1]]; if (!length(R)) return(p)
  simple <- grepl(SIMPLE, R, perl = TRUE); txt <- ifelse(simple, unent(sub(SIMPLE, "\\2", R, perl = TRUE)), "")
  full <- paste(txt, collapse = ""); m <- gregexpr(RX, full, perl = TRUE)[[1]]; if (m[1] == -1) return(p)
  st <- as.integer(m); en <- st + attr(m, "match.length") - 1L; FOUND <<- c(FOUND, substring(full, st, en))
  len <- nchar(txt); cum <- cumsum(len); beg <- cum - len + 1L
  # 标记中的每个字符都须落在普通文字段中（不在复杂段、不跨过复杂段）
  for (k in seq_along(st)) { cover <- which(len > 0 & beg <= en[k] & cum >= st[k]); stopifnot(sum(len[cover] - pmax(0, st[k] - beg[cover]) - pmax(0, cum[cover] - en[k])) == en[k] - st[k] + 1L) }
  newR <- R
  for (i in which(len > 0)) {
    ins <- logical(len[i]); for (k in seq_along(st)) { a <- max(st[k], beg[i]); b <- min(en[k], cum[i]); if (a <= b) ins[(a - beg[i] + 1L):(b - beg[i] + 1L)] <- TRUE }
    if (!any(ins)) next
    rpr <- sub(SIMPLE, "\\1", R[i], perl = TRUE); rr <- rle(ins); pos <- 1L; out <- character()
    for (s in seq_along(rr$lengths)) { t <- substr(txt[i], pos, pos + rr$lengths[s] - 1L); pos <- pos + rr$lengths[s]
      out <- c(out, sprintf("<w:r>%s<w:t xml:space=\"preserve\">%s</w:t></w:r>", if (rr$values[s]) add_hl(rpr) else rpr, ent(t))) }
    NSPLIT <<- NSPLIT + (length(out) > 1L); newR[i] <- paste(out, collapse = "") }
  regmatches(p, rm) <- list(newR); p }
# 段落按标签位置切分（不对整个 document.xml 用带前瞻的正则：补充材料的 XML 很大，PCRE 会崩溃）；段落不嵌套，<w:p/> 不计
segs <- function(x) { st <- as.integer(gregexpr("<w:p(?:>| (?![^>]*/>))", x, perl = TRUE)[[1]]); en <- as.integer(gregexpr("</w:p>", x, fixed = TRUE)[[1]]) + 5L   # 起点不含自闭合的 <w:p />
  stopifnot(length(st) == length(en), all(st < en), all(st[-1] > en[-length(en)])); list(st = st, en = en) }
S <- segs(doc); PS <- substring(doc, S$st, S$en); has <- grepl("[", PS, fixed = TRUE)
PS[has] <- vapply(PS[has], hl_par, "", USE.NAMES = FALSE)
doc <- paste0(paste0(substring(doc, c(1L, S$en[-length(S$en)] + 1L), S$st - 1L), PS, collapse = ""), substring(doc, S$en[length(S$en)] + 1L))
if (!identical(FOUND, PHM)) { cat(sprintf("md %d, docx %d\n", length(PHM), length(FOUND))); cat("md only:", substr(setdiff(PHM, FOUND), 1, 90), sep = "\n  "); cat("docx only:", substr(setdiff(FOUND, PHM), 1, 90), sep = "\n  ") }
stopifnot(identical(FOUND, PHM))                                                                         # 每处标记都找到，顺序相同
# 读回：黄色文字连起来与 md 中的标记逐个相同
S2 <- segs(doc); PX <- substring(doc, S2$st, S2$en); PX <- PX[grepl("w:highlight", PX, fixed = TRUE)]; G <- character()
for (p in PX) { R <- regmatches(p, gregexpr("<w:r>(?:(?!</w:r>).)*</w:r>", p, perl = TRUE))[[1]]; if (!length(R)) next
  h <- grepl("<w:highlight w:val=\"yellow\" />", R, fixed = TRUE); if (!any(h)) next; tx <- unent(gsub("<[^>]+>", "", vapply(R, function(r) paste(regmatches(r, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", r, perl = TRUE))[[1]], collapse = ""), "")))
  g <- cumsum(c(TRUE, diff(h) != 0)); for (k in unique(g[h])) G <- c(G, paste(tx[g == k], collapse = "")) }
stopifnot(identical(G, PHM))
wrx(doc, file.path(TD, "word", "document.xml"))
lst <- tempfile(fileext = ".txt"); wrx(paste(c("[Content_Types].xml", setdiff(OL, "[Content_Types].xml")), collapse = "\n"), lst)
TMP <- file.path("manuscript", "_v18_build", paste0(NAME, "_hl_out.docx"))                              # 相对路径（R/U60_zip.ps1 按当前目录拼接）；每次覆盖
r <- system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "R\\U60_zip.ps1", "-Dir", shQuote(TD), "-Out", shQuote(TMP), "-Order", shQuote(lst)), stdout = TRUE); stopifnot(file.exists(TMP))
stopifnot(file.copy(TMP, DOCX, overwrite = TRUE))
cat(sprintf("highlight %s: %d markers (md %d), runs split %d\n", NAME, length(G), length(PHM), NSPLIT))
