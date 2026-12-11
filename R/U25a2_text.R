# ============================================================
# U25a2（2026-10-21 22:35 作者指令）：按 U25a 回报改三处措辞（出血记录时间窗、S23 把握度、Direct Admit），不改数字
# 每处断言原文恰好出现一次；保持 CRLF、无 BOM
# ============================================================
rd <- function(f) { s <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(s) <- "UTF-8"; gsub("\r\n", "\n", s, fixed = TRUE) }
wr <- function(s, f) { con <- file(f, "wb"); writeBin(charToRaw(enc2utf8(gsub("\n", "\r\n", s, fixed = TRUE))), con); close(con) }
rep1 <- function(s, old, new) { n <- lengths(regmatches(s, gregexpr(old, s, fixed = TRUE))); if (n != 1) stop("原文出现 ", n, " 次（应为 1）：", substr(old, 1, 90)); sub(old, new, s, fixed = TRUE) }
ms <- rd("manuscript/manuscript.md")
ms <- rep1(ms, "blood loss (records within the operating-room times, available for 493 surgeries, whereas the 579 above counted records without this time restriction)",
               "blood loss (records within the operating-room times, available for 493 surgeries, whereas the 579 above also counted records up to 1 hour after leaving the operating room)")
sp <- rd("manuscript/supplement.md")
sp <- rep1(sp, "(power 23%–72% under the assumed effects)",
               "(power about 22%–75% under the assumed effects: 21.8%–75.0% analytically and 23.7%–70.9% by simulation)")
sp <- rep1(sp, "\"Direct Admit to OR\" appeared to mark the elective same-day-admission pathway and was not used.",
               "\"Direct Admit to OR\" was not used; the data suggest that it marks the elective same-day-admission pathway, which remains to be confirmed clinically.")
wr(ms, "manuscript/manuscript.md"); wr(sp, "manuscript/supplement.md")
cat("完成：三处替换\n")
