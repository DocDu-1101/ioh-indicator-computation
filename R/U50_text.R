# ============================================================
# U50（R20，夜间总指令 J4 第 1–3 条）：正文 r19 → manuscript/v4_input/manuscript_v4_draft_r20.md 与 manuscript/manuscript_v11.md；记录 → output_safe/U50_text.md
#   拼接：以 r19 为底稿，只把 Abstract、Introduction、Methods、Results、Discussion 五节的正文换成 R20_正文五节_替换源_20261103.md（MD5 f8636201cc1664bab40ff949f2d1989a）中的同名五节；
#     每节标题之后的空行与节末的分隔（空行、---）照 r19；标题页、Key Points、Declarations、References、Supplementary material、表 1、表 2、图注原样保留（断言逐行相同）
#   拼接后：结果 Q1 中 U44 两句与 r19 逐字相同（否则停下）；[N] 填 r19 的数；「Analyses used R.」→「Analyses used R <renv.lock 的版本>.」；Key Points 的 Findings 一句；
#     讨论第 3 段的「(Results)」与结果 Q1 第 2 段；作者占位「[待…]」与 r19 相同；正文上标：第一次出现的顺序为 1–35、Li（第 21 篇）引在遮挡一句
#   字数：同 R/U49_text.R；正文主体超过 3,950 或任一部分超限时，只删讨论第 2 段的 Downsampling 一句；仍超出就停下（不写出 r20）
#   运行：Rscript --vanilla R/U50_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
F0 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r19.md"); FS <- file.path("manuscript", "v4_input", "R20_正文五节_替换源_20261103.md")
stopifnot(md5(FS) == "f8636201cc1664bab40ff949f2d1989a", md5(F0) == "d8f4a7fdb3395f50c794c21e618630f2")
X <- rd(F0); SRC <- rd(FS); LOG <- character(); STOP <- character()
SEC <- c("## Abstract", "## Introduction", "## Methods", "## Results", "## Discussion")
blk <- function(y, h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1]; if (is.na(b)) b <- length(y) + 1L; c(a = a, b = b) }   # 标题行与下一个二级标题行（替换源的最后一节到文件末）
core <- function(z) { k <- which(nzchar(z) & z != "---"); z[min(k):max(k)] }                                                    # 去掉首尾的空行与分隔
Y <- X
for (h in rev(SEC)) { p <- blk(Y, h); z <- Y[(p[["a"]] + 1):(p[["b"]] - 1)]; k <- which(nzchar(z) & z != "---"); pre <- z[seq_len(min(k) - 1)]; post <- z[(max(k) + 1):length(z)]
  s <- blk(SRC, h); new <- core(SRC[(s[["a"]] + 1):(s[["b"]] - 1)])
  stopifnot(identical(grep("^### ", core(z), value = TRUE), grep("^### ", new, value = TRUE)))                                      # 小节标题相同
  Y <- c(Y[seq_len(p[["a"]])], pre, new, post, Y[p[["b"]]:length(Y)]); LOG <- c(LOG, sprintf("- %s：r19 %d 行 → r20 %d 行（小节标题相同）", sub("## ", "", h), length(core(z)), length(new))) }
# 五节之外逐行相同
outside <- function(y) { r <- rep(TRUE, length(y)); for (h in SEC) { p <- blk(y, h); r[(p[["a"]] + 1):(p[["b"]] - 1)] <- FALSE }; y[r] }
stopifnot(identical(outside(X), outside(Y)))
rep1 <- function(y, a, b, what) { i <- grep(a, y, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(y[i], gregexpr(a, y[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG <<- c(LOG, sprintf("- %s：「%s」→「%s」", what, a, b)); y[i] <- sub(a, b, y[i], fixed = TRUE); y }
# 2a. U44 两句与 r19 逐字相同
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U1 <- sent(X, "In the masking stress test (post hoc), ", "patients)."); U2 <- sent(X, "Extending carry-forward to 15 minutes, ", "Supplementary Material S11).")
ok_u44 <- sum(grepl(U1, Y, fixed = TRUE)) == 1 && sum(grepl(U2, Y, fixed = TRUE)) == 1 && identical(sent(Y, "In the masking stress test (post hoc), ", "patients)."), U1) && identical(sent(Y, "Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."), U2)
if (!ok_u44) STOP <- c(STOP, "结果 Q1 中 U44 的两句与 r19 不逐字相同")
LOG <- c(LOG, sprintf("- 结果 Q1 中 U44 两句与 r19 逐字相同：%s", if (ok_u44) "是" else "**否**"))
# 2b. [N]
N <- as.integer(sub("^.*[^0-9]([0-9]+) of 2,000 resamples could not be fitted.*$", "\\1", X[one(grepl(" of 2,000 resamples could not be fitted", X, fixed = TRUE))])); stopifnot(N == 745)
Y <- rep1(Y, "[N] of 2,000 resamples could not be fitted", sprintf("%d of 2,000 resamples could not be fitted", N), "结果 Q2 的 [N]（r19 已填的数）")
# 2c. R 的版本
lk <- rd("renv.lock"); kr <- which(trimws(lk) == "\"R\": {"); stopifnot(length(kr) == 1); RV <- sub("^.*\"Version\": \"([0-9.]+)\".*$", "\\1", lk[kr + 1]); stopifnot(grepl("^[0-9]+[.][0-9]+[.][0-9]+$", RV))
Y <- rep1(Y, "Analyses used R.", sprintf("Analyses used R %s.", RV), "方法末段（renv.lock）")
S2 <- rd(file.path("manuscript", "supplement_v10.md")); stopifnot(sum(grepl(sprintf("^- R version %s .*Package versions: ", RV), S2)) == 1)   # S2.5 已列出 R 与主要程序包的版本，补充材料不加
# 2d. Key Points
Y <- rep1(Y, "time without a valid reading left about a fifth of cases indeterminate", "time without a valid reading under the rules used left about a fifth of cases indeterminate", "Key Points 的 Findings")
# 2e. 讨论第 3 段的 (Results) 与结果 Q1 第 2 段
pz <- function(y, h) { p <- blk(y, h); z <- y[(p[["a"]] + 1):(p[["b"]] - 1)]; z[nzchar(z) & z != "---"] }
dq <- pz(Y, "## Discussion"); rq <- Y[(one(Y == "### Q1: is the indicator measured consistently?") + 1):(one(Y == "### Q2: do reclassified patients differ in outcome risk?") - 1)]; rq <- rq[nzchar(rq)]
ok_dr <- grepl("(Results)", dq[3], fixed = TRUE) && length(rq) >= 2 && grepl(U1, rq[2], fixed = TRUE) && grepl(U2, rq[2], fixed = TRUE)
if (!ok_dr) STOP <- c(STOP, "讨论第 3 段的 (Results) 或结果 Q1 第 2 段的遮挡两句")
LOG <- c(LOG, sprintf("- 讨论第 3 段含「(Results)」，结果 Q1 第 2 段含遮挡实验两句：%s", if (ok_dr) "是" else "**否**"))
# 2f. 作者占位与上标
ph <- function(y) unlist(regmatches(y, gregexpr("\\[待[^]]*\\]", y))); ok_ph <- identical(ph(X), ph(Y)); if (!ok_ph) STOP <- c(STOP, "作者占位「[待…]」与 r19 不同")
LOG <- c(LOG, sprintf("- 作者占位「[待…]」与 r19 相同（%d 处）：%s", length(ph(Y)), if (ok_ph) "是" else "**否**"))
body <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
sup <- function(y) { s <- unlist(regmatches(y, gregexpr("<sup>[^<]+</sup>", y))); unlist(lapply(gsub("</?sup>", "", s), function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r })))) }
fs <- unique(sup(body(Y))); ok_li <- setequal(unique(sup(body(X))), fs) && sum(grepl("as in masking of intensive-care records,<sup>21</sup>", Y, fixed = TRUE)) == 1 && startsWith(Y[one(startsWith(Y, "21. "))], "21. Li G, Freundlich RE")
ok_ord <- identical(fs, 1:35)
if (!ok_li) STOP <- c(STOP, "正文引用的文献与 r19 不同，或 Li（第 21 篇）不在遮挡一句")
if (!ok_ord) STOP <- c(STOP, sprintf("正文上标第一次出现的顺序不是 1–35：%s（文献表照 r19 不改，编号就不再按第一次引用的顺序）", paste(fs, collapse = " ")))
LOG <- c(LOG, sprintf("- 正文引用的文献与 r19 相同、Li（第 21 篇）引在遮挡一句：%s", if (ok_li) "是" else "**否**"),
  sprintf("- 正文上标第一次出现的顺序为 1–35：%s（实际：%s）", if (ok_ord) "是" else "**否**", paste(fs, collapse = " ")))
# 3. 字数
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
drop_ph <- function(s) gsub("\\[待[^]]*\\]", "", s)
cnt <- function(y) { para <- function(h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); bd <- y[a:(b - 1)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]
  c(abs = words(ab), intro = words(drop_ph(para("## Introduction"))), disc = words(drop_ph(para("## Discussion"))), body = words(drop_ph(bd))) }
over <- function(W) W[["body"]] > 3950 || W[["abs"]] > 400 || W[["intro"]] > 400 || W[["disc"]] > 1000
W <- cnt(Y); W0 <- W; DEL <- character()
if (over(W)) { ds <- " Downsampling beat-to-beat data overestimated hypotension elsewhere, under a different time scale and event rule.<sup>11</sup>"
  Y <- rep1(Y, ds, "", "字数超限：删讨论第 2 段的 Downsampling 一句（J4 第 3 条）"); DEL <- trimws(ds); W <- cnt(Y) }
if (over(W)) STOP <- c(STOP, sprintf("删去 Downsampling 一句后字数仍超限（摘要 %d、引言 %d、讨论 %d、正文主体 %d）", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]))
kw <- one(grepl("^\\*\\*Word counts:\\*\\*", Y))
old <- regmatches(Y[kw], regexpr("abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+", Y[kw]))
Y <- rep1(Y, old, sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ",")), "字数行（按改后的正文重算）")
REP <- file.path("output_safe", "U50_text.md")
hdr <- c("# U50：正文 r19 → r20（夜间总指令 J4；R/U50_text.R 自动生成）", "", sprintf("生成：%s。r19 MD5 %s；替换源 MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F0), md5(FS)), "")
wl <- c(sprintf("字数（拼接后，删句之前）：摘要 %d、引言 %d、讨论 %d、正文主体 %d", W0[["abs"]], W0[["intro"]], W0[["disc"]], W0[["body"]]),
  sprintf("字数（最终）：摘要 %d、引言 %d、讨论 %d、正文主体 %d；%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (over(W)) "**超出上限**" else "都不超过上限"),
  sprintf("删去的句子：%s", if (length(DEL)) paste0("「", DEL, "」") else "没有"))
if (length(STOP)) { FC <- file.path("manuscript", "v4_input", "R20_候选正文_未定稿_停下_20261103.md"); writeLines(Y, FC, useBytes = TRUE); stopifnot(identical(rd(FC), Y))   # 供作者决定；不是 r20
  writeLines(c(hdr, "**停下，没有写出 r20（夜间总指令 J4 第 2、3 条）：**", paste0("- ", STOP), "", sprintf("按上面各步拼好的候选稿另存为 `%s`（MD5 %s；不是 r20，没有据此生成 docx 或做核对），供作者决定。", FC, md5(FC)), "", LOG, "", wl), REP, useBytes = TRUE)
  stop("STOP: ", paste(STOP, collapse = "；")) }
F1 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r20.md"); writeLines(Y, F1, useBytes = TRUE); stopifnot(identical(rd(F1), Y))
t0 <- one(Y == rd(file.path("manuscript", "manuscript_v10.md"))[1]); M <- Y[t0:length(Y)]
writeLines(M, file.path("manuscript", "manuscript_v11.md"), useBytes = TRUE); stopifnot(identical(rd(file.path("manuscript", "manuscript_v11.md")), M))
writeLines(c(hdr, sprintf("r20 MD5 %s；manuscript_v11.md MD5 %s", md5(F1), md5(file.path("manuscript", "manuscript_v11.md"))), "", LOG, "", wl, "", "五节之外逐行与 r19 相同（断言）；写出后读回，与内存中的内容逐行相同。"), REP, useBytes = TRUE)
cat(sprintf("r20 written; words %s; deleted %d\n", paste(names(W), W, collapse = " "), length(DEL)))
