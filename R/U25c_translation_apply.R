# ============================================================
# U25c 第 3 项：补充材料中文部分的英文译本 → manuscript/_supp_parts/en/<文档>_en.md；术语表 manuscript/_supp_parts/glossary_zh_en.csv
#   中文原文不改、不删（deviations.md、manuscript/_supp_parts/U29*_exact.md、manuscript/supplement_S7_codes.md 原样保留）
#   译文来源：
#     1. 逐行译文 manuscript/_supp_parts/en/<前缀>*.tsv（每行「源文件行号<TAB>译文」；由 Claude Code 逐行翻译）
#     2. 表格中的固定用语：术语表 glossary_zh_en.tsv（type = cell 为整格对照，regex 为整格正则）
#   保留中文、交给 R/U25b_supplement.R 的 TR / TRH 翻译的行：标题（#）、表头行（分隔行的上一行）、只有加粗标签的行
#   其余含汉字而没有译文的行，列入 output_safe/U25c_translation_untranslated.txt（不得有）
#   核对（数字不变、没有残留汉字）见 R/U25c_translation_check.R
#   运行：Rscript --vanilla R/U25c_translation_apply.R（只用 base R）
# ============================================================
PP <- file.path("manuscript", "_supp_parts"); EN <- file.path(PP, "en"); dir.create(EN, showWarnings = FALSE)
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x4DBF), intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), intToUtf8(0xF900), "-", intToUtf8(0xFAFF), "]")
han <- function(s) grepl(HAN, s, perl = TRUE)            # CJK 统一汉字（\p{Han} 在本机的 PCRE 中也匹配中点 U+00B7）
DOCS <- list(
  deviations = list(src = "deviations.md", tsv = "^dev_[0-9]+[.]tsv$"),
  U29 = list(src = file.path(PP, "U29_results_exact.md"), tsv = "^U29_results_exact[.]tsv$"),
  U29b = list(src = file.path(PP, "U29b_checks_exact.md"), tsv = "^U29b_checks_exact[.]tsv$"),
  U29c = list(src = file.path(PP, "U29c_lboot_diag_exact.md"), tsv = "^U29c_lboot_diag_exact[.]tsv$"),
  S12codes = list(src = file.path("manuscript", "supplement_S7_codes.md"), tsv = "^supplement_S7_codes[.]tsv$"))
# ---------- 术语表 ----------
G <- read.delim(file.path(PP, "glossary_zh_en.tsv"), sep = "\t", quote = "", encoding = "UTF-8", stringsAsFactors = FALSE, colClasses = "character")
stopifnot(identical(names(G), c("zh", "en", "type", "note")), !anyDuplicated(G$zh[G$type != "term"]))
write.csv(G, file.path(PP, "glossary_zh_en.csv"), row.names = FALSE, fileEncoding = "UTF-8")
GC <- G[G$type == "cell", ]; GR <- G[G$type == "regex", ]
tr_cell <- function(c) { if (!han(c)) return(c); i <- match(c, GC$zh); if (!is.na(i)) return(GC$en[i])
  for (k in seq_len(nrow(GR))) if (grepl(GR$zh[k], c, perl = TRUE)) return(sub(GR$zh[k], GR$en[k], c, perl = TRUE)); NA_character_ }
# ---------- 逐个文档 ----------
UNT <- character(); SUM <- character()
for (nm in names(DOCS)) { d <- DOCS[[nm]]; if (!file.exists(d$src)) { SUM <- c(SUM, sprintf("%s：缺少原文 %s", nm, d$src)); next }
  x <- rd(d$src); out <- x
  tf <- list.files(EN, d$tsv, full.names = TRUE); T <- character()
  for (f in tf) { y <- rd(f); y <- y[nzchar(y)]; k <- regexpr("\t", y, fixed = TRUE); stopifnot(all(k > 1))
    ln <- as.integer(substr(y, 1, k - 1)); tx <- substring(y, k + 1); stopifnot(!anyNA(ln), !any(ln %in% as.integer(names(T)))); T <- c(T, setNames(tx, ln)) }
  bad_ln <- setdiff(as.integer(names(T)), which(han(x))); if (length(bad_ln)) stop(sprintf("%s：译文行号不是含汉字的行：%s", nm, paste(head(bad_ln, 10), collapse = ",")))
  fence <- cumsum(grepl("^```", x)) %% 2 == 1
  sep <- grepl("^[|] *:?-", x) & !fence; hdr <- c(which(sep) - 1L)
  n_tsv <- 0L; n_cell <- 0L; n_keep <- 0L
  for (i in which(han(x))) { l <- x[i]
    if (as.character(i) %in% names(T)) { out[i] <- T[[as.character(i)]]; n_tsv <- n_tsv + 1L; next }
    if (!fence[i] && (grepl("^#", l) || i %in% hdr || grepl("^\\*\\*[^*]+\\*\\*$", l))) { n_keep <- n_keep + 1L; next }        # 交给 TR / TRH
    if (!fence[i] && startsWith(l, "|")) { cs <- strsplit(sub("^[|]", "", sub("[|] *$", "", l)), "|", fixed = TRUE)[[1]]; cs <- trimws(cs)
      tc <- vapply(cs, tr_cell, "", USE.NAMES = FALSE)
      if (!anyNA(tc)) { out[i] <- paste0("| ", paste(tc, collapse = " | "), " |"); n_cell <- n_cell + 1L; next }
      UNT <- c(UNT, sprintf("%s:%d [格] %s", nm, i, paste(cs[is.na(tc)], collapse = " ¦ "))); next }
    UNT <- c(UNT, sprintf("%s:%d [行] %s", nm, i, substr(l, 1, 160))) }
  writeLines(out, file.path(EN, sprintf("%s_en.md", tools::file_path_sans_ext(basename(d$src)))), useBytes = TRUE)
  SUM <- c(SUM, sprintf("%s：含汉字 %d 行；逐行译文 %d 行；按术语表译的表格行 %d 行；留给 TR/TRH 的标题、表头与加粗标签 %d 行；未译 %d 行", nm, sum(han(x)), n_tsv, n_cell, n_keep,
                        sum(startsWith(UNT, paste0(nm, ":"))))) }
writeLines(c(sprintf("U25c 译文应用（%s）", format(Sys.time(), "%Y-%m-%d %H:%M")), SUM, "", sprintf("未译（不得有）：%d 行", length(UNT)), UNT), file.path("output_safe", "U25c_translation_untranslated.txt"), useBytes = TRUE)
cat(SUM, sep = "\n"); cat("untranslated:", length(UNT), "\n")
