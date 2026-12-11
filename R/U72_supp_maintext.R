# ============================================================
# U72（v18 试组装第 4 步「补充材料中引用正文的地方」）：补充材料 v18-pre 中写到正文（main text）的句子与 r30c 对照 → output_safe/U72_supp_maintext.md（只列出，不改）
#   1. 「reference N of the main text」「(reference N)」：r30c 参考文献 N 的第一作者与题目开头，供核对是否仍是同一篇
#   2. 写到正文的句子（含 main text、Table 1/2、Fig./Figure 1–3、正文的节名）：句中的每个数是否在 r30c 中出现；不出现的列出
#   3. 写到正文图 4 的地方（v18 中图 4 已移入 S10.2）
#   运行：Rscript --vanilla R/U72_supp_maintext.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); MS <- "manuscript"
S <- rd(file.path(MS, "supplement_v18pre.md")); R <- rd(file.path(MS, "v18_input", "main_text_r30c_s03.md"));   # 补充 03：对照 r30c（与 r30b 只差文献 5 末尾一句）
 RT <- paste(R, collapse = "\n")
b <- which(R == "## References"); REFS <- R[b:length(R)]; REFS <- REFS[grepl("^[0-9]+[.] ", REFS)]; refn <- as.integer(sub("^([0-9]+)[.] .*$", "\\1", REFS))
num <- function(s) unique(regmatches(s, gregexpr("(?<![A-Za-z0-9.])[0-9]+(?:[.,][0-9]+)*", s, perl = TRUE))[[1]])
# 1
m1 <- regmatches(S, gregexpr("reference[s]? [0-9]+(?: and [0-9]+)? of the main text|\\(reference [0-9]+\\)", S))
L1 <- unlist(lapply(seq_along(S), function(i) if (length(m1[[i]])) sprintf("- 第 %d 行：「%s」→ r30c 文献 %s", i, m1[[i]], vapply(m1[[i]], function(z) { n <- as.integer(regmatches(z, gregexpr("[0-9]+", z))[[1]]); paste(vapply(n, function(k) substr(REFS[refn == k], 1, 90), ""), collapse = "；") }, "")) else NULL))
# 2
key <- grepl("main text|Table [12]\\b|\\bFig(ure)?\\.? [1-3][AB]?\\b", S) & !startsWith(S, "|") & !startsWith(S, "#")
L2 <- unlist(lapply(which(key), function(i) { s <- S[i]; sents <- unlist(strsplit(s, "(?<=[.;])\\s+", perl = TRUE)); sents <- sents[grepl("main text|Table [12]\\b|\\bFig(ure)?\\.? [1-3][AB]?\\b", sents)]
  out <- character(); for (z in sents) { n <- num(z); miss <- n[!vapply(n, function(v) grepl(v, RT, fixed = TRUE), TRUE)]; if (length(miss)) out <- c(out, sprintf("- 第 %d 行：r30c 中没有 %s｜%s", i, paste(miss, collapse = "、"), substr(z, 1, 260))) }; out }))
# 3
L3 <- sprintf("- 第 %d 行：%s", grep("Fig(ure)?\\.? 4\\b|Figure 4 of", S), substr(S[grepl("Fig(ure)?\\.? 4\\b|Figure 4 of", S)], 1, 200))
writeLines(c("# U72：补充材料 v18-pre 中引用正文的地方与 r30c 的对照（R/U72_supp_maintext.R 自动生成；只列出，不改，交 Claude 定）", "", sprintf("生成：%s", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  "## 1. 写到正文参考文献的地方（r30c 中该编号的文献，供核对）", "", if (length(L1)) L1 else "（没有）", "",
  "## 2. 写到正文、表 1–2、图 1–3 的句子中，r30c 里没有出现的数", "", if (length(L2)) L2 else "（没有）", "",
  "## 3. 写到图 4 的地方（v18 中图 4 移入补充材料 S10.2，成为图 S10.2a）", "", if (length(L3)) L3 else "（没有）"), file.path("output_safe", "U72_supp_maintext.md"), useBytes = TRUE)
cat(sprintf("refs %d; sentences with numbers not in r30c %d; Figure 4 mentions %d\n", length(L1), length(L2), length(L3)))
