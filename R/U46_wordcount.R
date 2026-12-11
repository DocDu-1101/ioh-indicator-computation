# ============================================================
# U46（R18 指令第 6 节第 3 项）：稿件 v9 的字数 → manuscript/_v9_build/wordcount.txt（格式同 v8c 的 _v8c_build/wordcount.txt；99_verify 的 V46c 读它）
#   算法同 R/U25b_manuscript.R 的 clean() 与 words()，范围同 R/U36_manuscript.R：摘要 = Background 至 Conclusions；引言、讨论 = 该节的段落；
#   正文主体 = Introduction 至 Declarations 之前（不含标题与分隔线）；作者的「[待…]」占位不计。另报参考文献数与页数（Word 测得，output_safe/U46_docx_word_*.txt）
#   运行：Rscript --vanilla R/U46_wordcount.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
drop_ph <- function(s) gsub("\\[待[^]]*\\]", "", s)
F <- file.path("manuscript", "manuscript_v9.md"); y <- rd(F); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
para <- function(h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); body <- y[a:(b - 1)]; body <- body[nzchar(body) & !grepl("^#+ |^---$", body)]
ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]
W <- c(abs = words(ab), intro = words(drop_ph(para("## Introduction"))), disc = words(drop_ph(para("## Discussion"))), body = words(drop_ph(body)))
r0 <- one(y == "## References"); nref <- sum(grepl("^[0-9]+\\. ", y[(r0 + 1):length(y)]) & cumsum(grepl("^## ", y[(r0 + 1):length(y)])) == 0)
lim <- c(abs = 400, intro = 400, disc = 1000, body = 4000); okw <- ifelse(W <= lim, "OK", "OVER")
pg <- vapply(c("manuscript", "supplement", "online_archive"), function(n) { w <- rd(file.path("output_safe", sprintf("U46_docx_word_%s_v9.txt", n))); m <- regmatches(w, regexpr("pages=[0-9]+", w)); if (length(m)) sub("pages=", "", m[1]) else "NA" }, "")
wl <- y[grepl("^\\*\\*Word counts:\\*\\*", y)]; stopifnot(length(wl) == 1, grepl(sprintf("abstract %d, introduction %d, discussion %d, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], W[["disc"]], format(W[["body"]], big.mark = ",")), wl, fixed = TRUE))
writeLines(c(sprintf("source: %s (MD5 %s); text of manuscript/v4_input/manuscript_v4_draft_r18.md from the title line on", F, unname(tools::md5sum(F))),
  sprintf("abstract (four paragraphs incl. labels): %d (limit 400) %s", W[["abs"]], okw[["abs"]]), sprintf("introduction (paragraphs under Introduction): %d (limit 400) %s", W[["intro"]], okw[["intro"]]),
  sprintf("discussion (paragraphs under Discussion): %d (limit 1,000) %s", W[["disc"]], okw[["disc"]]),
  sprintf("body of text (Introduction to end of Discussion; no headings, tables, figure legends, title page, abstract, Key Points, declarations or references): %d (limit 4,000) %s", W[["body"]], okw[["body"]]),
  sprintf("references: %d (limit 40) %s", nref, if (nref <= 40) "OK" else "OVER"), sprintf("word-count line of the title page agrees with these counts: TRUE"),
  sprintf("pages (Word): manuscript %s, supplement %s, online archive %s", pg[[1]], pg[[2]], pg[[3]]),
  "Chinese author placeholders ([待…]) are not counted; citation superscripts and bold markers are not counted (algorithm of R/U25b_manuscript.R)"), file.path("manuscript", "_v9_build", "wordcount.txt"), useBytes = TRUE)
cat(sprintf("words %s; references %d; pages %s\n", paste(names(W), W, collapse = " "), nref, paste(pg, collapse = "/")))
