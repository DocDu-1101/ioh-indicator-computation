# ============================================================
# v2.1 第一批：读取 manuscript.docx 的文字（只读，不修改稿件）；供 U9_0b_ms_matrix.R 使用
#   docx_body()：正文段落（不含表格），去掉上标（引用编号），标注所属一级标题
#   docx_tables()：全部表格，每张为字符矩阵（行 × 单元格）
#   num_tokens()：段落中的数字记号及其位置
# ============================================================
suppressPackageStartupMessages(library(data.table))
docx_xml <- function(docx, part = "word/document.xml") {
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE))
  unzip(docx, files = part, exdir = td)
  paste(readLines(file.path(td, part), warn = FALSE, encoding = "UTF-8"), collapse = "")
}
unesc <- function(t) gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t)))))
# 一个段落的文字：逐个 run 取 w:t；上标 run（引用编号）去掉，另计数
para_text <- function(p) {
  runs <- regmatches(p, gregexpr("<w:r[ >].*?</w:r>", p, perl = TRUE))[[1]]
  sup <- grepl('<w:vertAlign w:val="superscript"/>', runs, fixed = TRUE)
  txt <- vapply(runs, function(r) paste(unesc(gsub("<[^>]+>", "", regmatches(r, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", r, perl = TRUE))[[1]])), collapse = ""), "")
  list(text = paste(txt[!sup], collapse = ""), sup = paste(txt[sup], collapse = " "))
}
docx_tables <- function(x) {
  tb <- regmatches(x, gregexpr("<w:tbl>.*?</w:tbl>", x, perl = TRUE))[[1]]
  lapply(tb, function(t) { rows <- regmatches(t, gregexpr("<w:tr[ >].*?</w:tr>", t, perl = TRUE))[[1]]
    cells <- lapply(rows, function(r) { cs <- regmatches(r, gregexpr("<w:tc>.*?</w:tc>", r, perl = TRUE))[[1]]
      vapply(cs, function(c) { ps <- regmatches(c, gregexpr("<w:p[ >].*?</w:p>", c, perl = TRUE))[[1]]
        trimws(paste(vapply(ps, function(p) para_text(p)$text, ""), collapse = " ")) }, "", USE.NAMES = FALSE) })
    k <- max(lengths(cells)); do.call(rbind, lapply(cells, function(z) c(z, rep("", k - length(z))))) })
}
# 样式 ID（本稿件经后处理后为数字，如 "2"）：从 styles.xml 中按样式名找出 heading 2 / heading 3 的 ID
heading_ids <- function(docx) {
  st <- docx_xml(docx, "word/styles.xml")
  ss <- regmatches(st, gregexpr("<w:style [^>]*>.*?</w:style>", st, perl = TRUE))[[1]]
  id <- sub('.*w:styleId="([^"]+)".*', "\\1", regmatches(ss, regexpr('w:styleId="[^"]+"', ss)))
  nm <- sub('.*w:val="([^"]+)".*', "\\1", regmatches(ss, regexpr('<w:name w:val="[^"]+"', ss)))
  list(h2 = id[tolower(nm) == "heading 2"], h3 = id[tolower(nm) == "heading 3"])
}
docx_body <- function(x, hid = list(h2 = "Heading2", h3 = "Heading3")) {
  body <- gsub("<w:tbl>.*?</w:tbl>", "<w:p><w:r><w:t>[TABLE]</w:t></w:r></w:p>", x, perl = TRUE)
  ps <- regmatches(body, gregexpr("<w:p[ >].*?</w:p>", body, perl = TRUE))[[1]]
  st <- vapply(ps, function(p) { m <- regmatches(p, regexpr('<w:pStyle w:val="[^"]+"', p)); if (length(m)) sub('.*"([^"]+)"$', "\\1", m) else "" }, "", USE.NAMES = FALSE)
  pt <- lapply(ps, para_text)
  d <- data.table(i = seq_along(ps), style = st, text = vapply(pt, `[[`, "", "text"), sup = vapply(pt, `[[`, "", "sup"))
  # 一级区块：按「## 」级标题（heading 2）划分；二级按 heading 3
  d[, `:=`(section = NA_character_, subsection = NA_character_)]
  cur <- "标题页"; cur2 <- ""
  for (k in seq_len(nrow(d))) {
    if (d$style[k] %in% hid$h2) { cur <- d$text[k]; cur2 <- "" }
    if (d$style[k] %in% hid$h3) cur2 <- d$text[k]
    d$section[k] <- cur; d$subsection[k] <- cur2 }
  d[nzchar(trimws(text))]
}
# 数字模板 → 正则：模板中 {} 标出的数字成为捕获组，其余文字按字面匹配
esc <- function(s) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", s)
tpl_re <- function(tpl) { parts <- regmatches(tpl, gregexpr("\\{[^}]*\\}", tpl), invert = TRUE)[[1]]; nums <- regmatches(tpl, gregexpr("\\{[^}]*\\}", tpl))[[1]]
  nums <- substr(nums, 2, nchar(nums) - 1)
  re <- esc(parts[1]); for (k in seq_along(nums)) re <- paste0(re, "(", esc(nums[k]), ")", esc(parts[k + 1])); list(re = re, nums = nums) }
# 数字记号：千分位逗号只按「,ddd」识别（「159,」中的逗号不算）；「-」只在前面不是数字或 % 时才算负号（「0.82-1.29」中的「-」是区间号）
NUM_RE <- "(?<![A-Za-z0-9.])(?:(?<![0-9%])[-−])?(?:[0-9]{1,3}(?:,[0-9]{3})+|[0-9]+)(?:\\.[0-9]+)?"
num_tokens <- function(s) { m <- gregexpr(NUM_RE, s, perl = TRUE)[[1]]
  if (m[1] == -1) return(data.table(start = integer(), end = integer(), tok = character()))
  data.table(start = as.integer(m), end = as.integer(m) + attr(m, "match.length") - 1L, tok = regmatches(s, list(m))[[1]]) }
