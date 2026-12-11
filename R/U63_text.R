# ============================================================
# U63（R23b 指令第 1 步）：正文 v14 → manuscript/manuscript_v14b.md：只在 Declarations 一节的五行之间各插入一个空行（共 4 个；行尾照原文件用 CRLF）；其他行一字不改
#   五行依次以 **Authors' contributions:**、**Acknowledgments:**、**Disclosures:**、**Data availability:**、**Declaration of generative AI and AI-assisted technologies:** 开头
#   核对：与 v14 逐行对照只多 4 个空行；写出的字节 = 用同一写法写 v14 的字节在 4 处各多一个 CRLF（先断言这一写法写 v14 与原文件逐字节相同）；
#         字数（R/U46_wordcount.R 的算法：R/U25b_manuscript.R 的 clean() 与 words()）不变：摘要 396、引言 378、讨论 937、正文主体 3,950
#   记录 → output_safe/U63_text.md、manuscript/_v14b_build/U63_text_record.rds
#   运行：Rscript --vanilla R/U63_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
MS <- "manuscript"; OB <- file.path(MS, "_v14b_build"); dir.create(OB, showWarnings = FALSE)
F14 <- file.path(MS, "manuscript_v14.md"); F14b <- file.path(MS, "manuscript_v14b.md")
stopifnot(md5(F14) == "d1a620756e7c9cb2cd1a76d8aac26297", system2("git", c("diff", "--quiet", "ms-draft-v14-pre", "--", "manuscript/manuscript_v14.md")) == 0)
crlf <- function(y) charToRaw(paste0(paste(enc2utf8(y), collapse = "\r\n"), "\r\n"))
B14 <- readBin(F14, "raw", file.size(F14)); X <- rd(F14)
nCR <- sum(B14 == as.raw(13)); nLF <- sum(B14 == as.raw(10)); stopifnot(nCR == nLF, nLF == length(X), identical(crlf(X), B14))   # v14 全是 CRLF，末行也以 CRLF 结尾；同一写法写 v14 与原文件逐字节相同
LAB <- c("**Authors' contributions:**", "**Acknowledgments:**", "**Disclosures:**", "**Data availability:**", "**Declaration of generative AI and AI-assisted technologies:**")
h <- one(X == "## Declarations"); k <- vapply(LAB, function(l) one(startsWith(X, l) & seq_along(X) > h), 1L)   # 只在 Declarations 标题之后定位（标题页另有一行 **Disclosures:**）
stopifnot(all(diff(k) == 1L), k[1] == h + 2L, X[h + 1] == "", X[k[5] + 1] == "")                                   # 五行相连，紧接在标题与一个空行之后，其后是空行
Y <- c(X[seq_len(k[1])], "", X[k[2]], "", X[k[3]], "", X[k[4]], "", X[k[5]:length(X)])
ins <- k[2:5] + 0:3                                                                                   # 插入的空行在 Y 中的位置
stopifnot(length(Y) == length(X) + 4L, all(Y[ins] == ""), identical(Y[-ins], X))
# 字数（同 R/U46_wordcount.R）
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { j <- grep(fn, ub); stopifnot(length(j) == 1); eval(parse(text = ub[j])) }
drop_ph <- function(s) gsub("\\[待[^]]*\\]", "", s)
wc <- function(y) { para <- function(hh) { a <- one(y == hh); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); body <- y[a:(b - 1)]; body <- body[nzchar(body) & !grepl("^#+ |^---$", body)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]
  c(abs = words(ab), intro = words(drop_ph(para("## Introduction"))), disc = words(drop_ph(para("## Discussion"))), body = words(drop_ph(body))) }
W14 <- wc(X); W <- wc(Y); stopifnot(identical(W14, W), identical(unname(W), c(396L, 378L, 937L, 3950L)) || all(unname(W) == c(396, 378, 937, 3950)))
# 写出与读回
BY <- crlf(Y); con <- file(F14b, "wb"); writeBin(BY, con); close(con)
stopifnot(identical(readBin(F14b, "raw", file.size(F14b)), BY), identical(rd(F14b), Y), file.size(F14b) == file.size(F14) + 8)        # 多 4 个 CRLF
# 独立的逐行对照：v14b 去掉 4 个空行后与 v14 逐行相同；不同之处只在 Declarations 一节
Z <- rd(F14b); dl <- which(Z == "" & seq_along(Z) %in% ins); stopifnot(identical(Z[-dl], X), length(dl) == 4)
saveRDS(list(LAB = LAB, h = h, k = k, ins = ins, W = W, W14 = W14, md5_14 = md5(F14), md5_14b = md5(F14b)), file.path(OB, "U63_text_record.rds"))
writeLines(c("# U63：正文 v14 → v14b：Declarations 五行之间各加一个空行（R23b 第 1 步；R/U63_text.R 自动生成）", "",
  sprintf("生成：%s。底稿 manuscript_v14.md（MD5 %s，与 tag ms-draft-v14-pre 相同）；写出 manuscript_v14b.md（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F14), md5(F14b)), "",
  sprintf("- Declarations 标题在 v14 第 %d 行；五行在第 %s 行（相连）。在第 %s 行之后各插入一个空行；v14b 中空行在第 %s 行", h, paste(k, collapse = "、"), paste(k[1:4], collapse = "、"), paste(ins, collapse = "、")),
  sprintf("- v14 %d 行 → v14b %d 行；去掉这 4 个空行后与 v14 逐行相同：是", length(X), length(Y)),
  sprintf("- 行尾：v14 全是 CRLF（%d 个 CR、%d 个 LF、%d 行）；v14b 同样写 CRLF，比 v14 多 8 个字节（4 个 CRLF）；同一写法写 v14 与原文件逐字节相同：是", nCR, nLF, length(X)),
  sprintf("- 字数（R/U46_wordcount.R 的算法）：v14 摘要 %d、引言 %d、讨论 %d、正文主体 %d；v14b 摘要 %d、引言 %d、讨论 %d、正文主体 %d；相同：是",
    W14[["abs"]], W14[["intro"]], W14[["disc"]], W14[["body"]], W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]),
  "- 字数只计摘要至讨论（Declarations 之前），所以加空行不会改变字数；标题页的字数行不变", "", "五行（v14b 中各自成段）：", "", paste0("- ", vapply(LAB, function(l) substr(Y[startsWith(Y, l) & seq_along(Y) > h], 1, 90), ""), "…")),
  file.path("output_safe", "U63_text.md"), useBytes = TRUE)
cat(sprintf("manuscript_v14b.md %d lines (+4 blank at %s); md5 %s; words %s\n", length(Y), paste(ins, collapse = ","), md5(F14b), paste(W, collapse = "/")))
