# ============================================================
# U25a 第 4 步（2026-10-21）：补全三条参考文献（PubMed E-utilities esummary，2026-10-21 查询；只发送了检索词与 PMID）
#   Biagi 2011（PMID 21642686）：全部作者与 DOI；Christensen 2021（PMID 33264120）：DOI；Chen 2026（PMID 42772411）：PubMed 中仍为在线先发、没有卷号与期号，只有文章号 101913
# 每处替换断言原文恰好出现一次；保持 CRLF
# ============================================================
f <- "manuscript/manuscript.md"
rd <- function(f) { s <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(s) <- "UTF-8"; gsub("\r\n", "\n", s, fixed = TRUE) }
wr <- function(s, f) { con <- file(f, "wb"); writeBin(charToRaw(enc2utf8(gsub("\n", "\r\n", s, fixed = TRUE))), con); close(con) }
rep1 <- function(s, old, new) { n <- lengths(regmatches(s, gregexpr(old, s, fixed = TRUE))); if (n != 1) stop("原文出现 ", n, " 次：", substr(old, 1, 90)); sub(old, new, s, fixed = TRUE) }
s <- rd(f)
s <- rep1(s, "12. Biagi JJ, et al. Association between time to initiation of adjuvant chemotherapy and survival in colorectal cancer: a systematic review and meta-analysis. JAMA. 2011;305(22):2335-42. [full author list and DOI to be completed]",
             "12. Biagi JJ, Raphael MJ, Mackillop WJ, Kong W, King WD, Booth CM. Association between time to initiation of adjuvant chemotherapy and survival in colorectal cancer: a systematic review and meta-analysis. JAMA. 2011;305(22):2335-42. doi:10.1001/jama.2011.749")
s <- rep1(s, "Anesth Analg. 2021;133(2):445-54. [DOI to be completed]", "Anesth Analg. 2021;133(2):445-54. doi:10.1213/ANE.0000000000005287")
s <- rep1(s, "Anaesth Crit Care Pain Med. 2026:101913. doi:10.1016/j.accpm.2026.101913 [volume and pages to be completed]",
             "Anaesth Crit Care Pain Med. 2026:101913. doi:10.1016/j.accpm.2026.101913. Epub 2026 Sep 22 [volume not yet assigned in PubMed on 21 October 2026]")
wr(s, f)
refs <- sub("^.*\n## References\n", "", s)
m <- regmatches(refs, gregexpr("(?m)^(\\d+)\\. ", refs, perl = TRUE))[[1]]; ids <- as.integer(sub("\\. $", "", m))
body <- sub("\n## References\n.*$", "", s)
cited <- integer(); for (g in gsub("</?sup>", "", regmatches(body, gregexpr("<sup>[0-9,\\-–\\s]+</sup>", body, perl = TRUE))[[1]]))
  for (p in strsplit(g, ",", fixed = TRUE)[[1]]) { b <- as.integer(strsplit(trimws(p), "[-–]", perl = TRUE)[[1]]); cited <- c(cited, seq(b[1], b[length(b)])) }
stopifnot(identical(ids, 1:38), setequal(unique(cited), 1:38))
cat("完成：参考文献 38 条，编号 1–38；正文上标引用的编号集合 = 1–38；剩余方括号：", lengths(regmatches(refs, gregexpr("\\[[^]]*\\]", refs))), "\n")
