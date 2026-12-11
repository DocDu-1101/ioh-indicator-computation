# ============================================================
# U36 第 3 项：美式拼写的词表与替换函数（R/U36_supplement.R、R/U36_consistency.R 共用；由 source() 读入，不单独运行）
#   词表 = 指令第 0 节第 6 条（正文用的词表）：anesthesia、anesthetic(s)、artifact(s)、standardized、randomized、center、program(s)、summarized、analyzed、labeled，
#     以及「return to theatre」→「return to the operating room」；同一词的其他词形（anaesthetist、standardisation、centres 等）按同一规则改，按词表的词分别计数
#   不改（指令第 3 节第 3 条）：代码块；反引号中的代码、文件路径与字段名；图片行；引号中的原文（直引号与弯引号）；参考文献著录（含 doi 的括号）；
#     另：标明「Historical record … retained verbatim」的节与「Reproduced from Appendix … of the registered protocol」的节（登记或当时文件的逐字原文）、在线档案 A10（许可原文）
# ============================================================
US_RULES <- list(
  anesthesia     = c("\\b([Aa])naesth(esia|esias)\\b", "\\1nesth\\2"),
  `anesthetic(s)` = c("\\b([Aa])naesth(etic|etics|etist|etists|etised|etized|esiologist|esiologists|esiology)\\b", "\\1nesth\\2"),
  `artifact(s)`  = c("\\b([Aa])rtefact(s?)\\b", "\\1rtifact\\2"),
  standardized   = c("\\b([Ss])tandardis(e|ed|es|ing|ation)\\b", "\\1tandardiz\\2"),
  randomized     = c("\\b([Rr])andomis(e|ed|es|ing|ation)\\b", "\\1andomiz\\2"),
  center         = c("\\b([Cc])entre(s?)\\b", "\\1enter\\2"),
  `program(s)`   = c("\\b([Pp])rogramme(s?)\\b", "\\1rogram\\2"),
  summarized     = c("\\b([Ss])ummaris(e|ed|es|ing)\\b", "\\1ummariz\\2"),
  analyzed       = c("\\b([Aa])nalys(ed|ing)\\b", "\\1nalyz\\2"),
  labeled        = c("\\b([Ll])abell(ed|ing)\\b", "\\1abel\\2"),
  `return to the operating room` = c("\\b([Rr])eturn(s|ed|ing)? to theatre\\b", "\\1eturn\\2 to the operating room"))
# 词表之外的英式拼写（只报告，不改）
US_OTHER <- "\\b([Gg]ynaecolog[a-z]*|[Gg]rey|[Tt]umour[a-z]*|[Aa]naemi[a-z]*|[Hh]aem[a-z]+|[Oo]esophag[a-z]*|[Bb]ehaviour[a-z]*|[Cc]olour[a-z]*|[Ff]avour[a-z]*|[Ll]icence[s]?|[Aa]cknowledgement[s]?|[Jj]udgement[s]?|[Tt]heatre[s]?|[Aa]ge?ing|[Mm]odell(ed|ing)|[Pp]aediatric[a-z]*|[Oo]edema|[Ii]schaem[a-z]*|[Aa]etiolog[a-z]*|[Cc]atalogue[s]?|[Ww]hilst|[Gg]eneralis[a-z]+|[Oo]rganis(e|ed|es|ing|ation|ations)|[Rr]ecognis(e|ed|es|ing)|[Cc]haracteris(e|ed|es|ing)|[Mm]inimis(e|ed|es|ing)|[Mm]aximis(e|ed|es|ing)|[Oo]ptimis(e|ed|es|ing|ation)|[Cc]ategoris(e|ed|es|ing|ation)|[Uu]tilis(e|ed|es|ing|ation)|[Nn]ormalis(e|ed|es|ing|ation)|[Ee]mphasis(e|ed|es|ing))\\b"
# 一行中不改的部分：反引号、引号、doi 括号、图片与 markdown 链接的地址 → 用等长的占位遮住
us_mask <- function(l) {
  pats <- c("`[^`]*`", "\"[^\"]*\"", "“[^”]*”", "\\([^()]*doi:[^()]*\\)", "\\]\\([^)]*\\)", "https?://[^ )|]+")
  m <- l; for (p in pats) { g <- gregexpr(p, m, perl = TRUE)[[1]]; if (g[1] > 0) for (k in seq_along(g)) substr(m, g[k], g[k] + attr(g, "match.length")[k] - 1) <- strrep("\u0001", attr(g, "match.length")[k]) }
  m }
# 逐字原文的节：标记行之前最近的标题，到下一个同级或更高级的标题之前
us_zones <- function(x, extra_heads = character()) {
  fence <- cumsum(grepl("^```", x)) %% 2 == 1; hd <- which(!fence & grepl("^#{1,6} ", x)); lev <- nchar(sub("^(#+) .*$", "\\1", x[hd]))
  mk <- which(!fence & (grepl("^\\*Historical record, .*retained verbatim[.]\\*$", x) | grepl("^\\*Reproduced from Appendix [A-Z] of the registered protocol", x)))
  mk <- c(mk, which(x %in% extra_heads))
  z <- logical(length(x))
  for (m in mk) { h <- max(hd[hd <= m]); L <- lev[hd == h]; nx <- hd[hd > h & lev <= L]; e <- if (length(nx)) nx[1] - 1 else length(x); z[m:e] <- TRUE }
  z }
# 替换：返回改后的文本、每个词的替换数、未改的（遮住的或逐字区内的）出现数、词表外的英式拼写
us_apply <- function(x, extra_heads = character()) {
  fence <- cumsum(grepl("^```", x)) %% 2 == 1; fence <- fence | grepl("^```", x); zone <- us_zones(x, extra_heads); img <- grepl("^!\\[", x)
  n_done <- setNames(integer(length(US_RULES)), names(US_RULES)); n_kept <- n_done; other <- character()
  for (i in seq_along(x)) {
    l <- x[i]
    if (fence[i] || zone[i] || img[i]) { for (w in names(US_RULES)) n_kept[w] <- n_kept[w] + max(0, lengths(regmatches(l, gregexpr(US_RULES[[w]][1], l, perl = TRUE)))); next }
    m <- us_mask(l)
    for (w in names(US_RULES)) {
      p <- US_RULES[[w]][1]; g <- gregexpr(p, m, perl = TRUE)[[1]]; ga <- gregexpr(p, l, perl = TRUE)[[1]]
      nm <- if (g[1] > 0) length(g) else 0L; na <- if (ga[1] > 0) length(ga) else 0L; n_kept[w] <- n_kept[w] + (na - nm)
      if (nm > 0) for (k in rev(seq_along(g))) { s <- g[k]; e <- s + attr(g, "match.length")[k] - 1
        rep <- sub(p, US_RULES[[w]][2], substr(l, s, e), perl = TRUE); l <- paste0(substr(l, 1, s - 1), rep, substr(l, e + 1, nchar(l))); m <- paste0(substr(m, 1, s - 1), rep, substr(m, e + 1, nchar(m))) }
      n_done[w] <- n_done[w] + nm }
    o <- regmatches(m, gregexpr(US_OTHER, m, perl = TRUE))[[1]]; if (length(o)) other <- c(other, sprintf("%d: %s", i, o))
    x[i] <- l }
  list(x = x, done = n_done, kept = n_kept, other = other, zone_lines = sum(zone)) }
# 一段文字中词表内的英式拼写（V8g 用；不遮引号）
us_hits <- function(x) unlist(lapply(names(US_RULES), function(w) { h <- regmatches(x, gregexpr(US_RULES[[w]][1], x, perl = TRUE)); unlist(h) }))
