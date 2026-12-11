# ============================================================
# U50b（R20，夜间总指令 J4 第 1–3 条与 R20 补充 01 第 1、2 节）：正文 r19 → manuscript/v4_input/manuscript_v4_draft_r20.md 与 manuscript/manuscript_v11.md；记录 → output_safe/U50b_text.md
#   由 R/U50_text.R 改写（U50 在第 2–3 条停下，其记录 output_safe/U50_text.md 保留）。拼接与核对同 U50；另：
#   字数（补充 01 第 1 节）：在删去 Downsampling 一句的基础上按顺序做，每做一项重新计数，≤3,950 即停；两项都做了仍超出就停下（不写出 r20）
#   文献（补充 01 第 2 节）：按第一次引用的顺序重排编号（原 31 → 35，原 32–35 → 31–34），正文上标与文献表一并改；
#     核对：35 篇编号连续；上标第一次出现的顺序为 1–35；每处上标所指的文献与 r19 编号下的同一篇逐字相同（只换号）；Li 仍为第 21 篇
#   运行：Rscript --vanilla R/U50b_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
F0 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r19.md"); FS <- file.path("manuscript", "v4_input", "R20_正文五节_替换源_20261103.md"); FB <- file.path("manuscript", "v4_input", "R20_补充_01_20261103.md")
stopifnot(md5(FS) == "f8636201cc1664bab40ff949f2d1989a", md5(F0) == "d8f4a7fdb3395f50c794c21e618630f2", md5(FB) == "7417e0fbf476676588b33c55fce17a4c")
X <- rd(F0); SRC <- rd(FS); LOG <- character(); STOP <- character()
SEC <- c("## Abstract", "## Introduction", "## Methods", "## Results", "## Discussion")
blk <- function(y, h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1]; if (is.na(b)) b <- length(y) + 1L; c(a = a, b = b) }   # 标题行与下一个二级标题行（替换源的最后一节到文件末）
core <- function(z) { k <- which(nzchar(z) & z != "---"); z[min(k):max(k)] }                                                    # 去掉首尾的空行与分隔
Y <- X
for (h in rev(SEC)) { p <- blk(Y, h); z <- Y[(p[["a"]] + 1):(p[["b"]] - 1)]; k <- which(nzchar(z) & z != "---"); pre <- z[seq_len(min(k) - 1)]; post <- z[(max(k) + 1):length(z)]
  s <- blk(SRC, h); new <- core(SRC[(s[["a"]] + 1):(s[["b"]] - 1)])
  stopifnot(identical(grep("^### ", core(z), value = TRUE), grep("^### ", new, value = TRUE)))                                      # 小节标题相同
  Y <- c(Y[seq_len(p[["a"]])], pre, new, post, Y[p[["b"]]:length(Y)]); LOG <- c(LOG, sprintf("- %s：r19 %d 行 → r20 %d 行（小节标题相同）", sub("## ", "", h), length(core(z)), length(new))) }
outside <- function(y) { r <- rep(TRUE, length(y)); for (h in SEC) { p <- blk(y, h); r[(p[["a"]] + 1):(p[["b"]] - 1)] <- FALSE }; y[r] }
stopifnot(identical(outside(X), outside(Y)))                                                                                        # 五节之外逐行相同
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
# 2f. 作者占位
ph <- function(y) unlist(regmatches(y, gregexpr("\\[待[^]]*\\]", y))); ok_ph <- identical(ph(X), ph(Y)); if (!ok_ph) STOP <- c(STOP, "作者占位「[待…]」与 r19 不同")
LOG <- c(LOG, sprintf("- 作者占位「[待…]」与 r19 相同（%d 处）：%s", length(ph(Y)), if (ok_ph) "是" else "**否**"))
# 3. 字数：先删 Downsampling 一句（J4 第 3 条），再按补充 01 第 1 节的顺序，每做一项重新计数，≤3,950 即停
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
drop_ph <- function(s) gsub("\\[待[^]]*\\]", "", s)
cnt <- function(y) { para <- function(h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); bd <- y[a:(b - 1)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]
  c(abs = words(ab), intro = words(drop_ph(para("## Introduction"))), disc = words(drop_ph(para("## Discussion"))), body = words(drop_ph(bd))) }
over <- function(W) W[["body"]] > 3950 || W[["abs"]] > 400 || W[["intro"]] > 400 || W[["disc"]] > 1000
W <- cnt(Y); W0 <- W; DEL <- character(); WS <- sprintf("拼接后：摘要 %d、引言 %d、讨论 %d、正文主体 %d", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]])
CUT <- list(list(a = " Downsampling beat-to-beat data overestimated hypotension elsewhere, under a different time scale and event rule.<sup>11</sup>", b = "", what = "J4 第 3 条：删讨论第 2 段的 Downsampling 一句"),
  list(a = "Source order came next: carrying each source forward separately", b = "Carrying each source forward separately", what = "补充 01 第 1 节第 1 项：结果 Q1 第 1 段（−4）"),
  list(a = "patients flagged only at full resolution (n = 52, 11 events), with a similar hypotension profile, had an estimated risk", b = "patients flagged only at full resolution (n = 52, 11 events) had an estimated risk", what = "补充 01 第 1 节第 2 项：结果 Q2 第 2 段（−5）"))
for (cu in CUT) { if (!over(W)) break
  Y <- rep1(Y, cu$a, cu$b, cu$what); DEL <- c(DEL, sprintf("%s：「%s」→「%s」", cu$what, trimws(cu$a), cu$b)); W <- cnt(Y)
  WS <- c(WS, sprintf("%s 之后：摘要 %d、引言 %d、讨论 %d、正文主体 %d", cu$what, W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]])) }
if (over(W)) STOP <- c(STOP, sprintf("补充 01 第 1 节两项都做了，字数仍超限（摘要 %d、引言 %d、讨论 %d、正文主体 %d）", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]))
# 4. 文献：按第一次引用的顺序重排编号（补充 01 第 2 节）
body <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
toks <- function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))
supl <- function(y) lapply(gsub("</?sup>", "", unlist(regmatches(y, gregexpr("<sup>[0-9][0-9,-]*</sup>", y)))), toks)
r0 <- one(Y == "## References"); r1 <- r0 + which(grepl("^## ", Y[(r0 + 1):length(Y)]))[1]; RL <- which(seq_along(Y) > r0 & seq_along(Y) < r1 & grepl("^[0-9]+[.] ", Y))
stopifnot(identical(as.integer(sub("^([0-9]+)[.] .*$", "\\1", Y[RL])), 1:35))
OLDTXT <- sub("^[0-9]+[.] ", "", Y[RL]); fo <- unique(unlist(supl(body(Y))))                                                          # 第一次引用的顺序（旧编号）
stopifnot(setequal(fo, 1:35), setequal(unique(unlist(supl(body(X)))), fo))                                                           # 引用的文献与 r19 相同
MAP <- setNames(seq_along(fo), fo)                                                                                                    # 旧编号 → 新编号
if (!identical(unname(MAP[as.character(1:30)]), 1:30) || !identical(unname(MAP[as.character(31:35)]), c(35L, 31L, 32L, 33L, 34L))) STOP <- c(STOP, sprintf("按第一次引用得到的换号与补充 01 第 2 节不同：%s", paste(sprintf("%s→%d", names(MAP), MAP), collapse = " ")))
fmt <- function(v) { v <- sort(v); out <- character(); i <- 1; while (i <= length(v)) { j <- i; while (j < length(v) && v[j + 1] == v[j] + 1) j <- j + 1
  out <- c(out, if (j - i >= 2) paste0(v[i], "-", v[j]) else as.character(v[i:j])); i <- j + 1 }; paste(out, collapse = ",") }
olds <- supl(Y[seq_len(r0 - 1)])                                                                                                      # 文献表之前的全部上标（含声明）
nonbody <- setdiff(seq_len(r0 - 1), one(Y == "## Abstract"):(one(Y == "## Declarations") - 1))
stopifnot(all(unlist(supl(Y[nonbody])) <= 30))                                                                                        # 五节之外的上标（声明中的 15、17）不受换号影响
NSUP <- 0
for (i in seq_len(r0 - 1)) { m <- gregexpr("<sup>[0-9][0-9,-]*</sup>", Y[i]); if (m[[1]][1] == -1) next
  regmatches(Y[i], m) <- list(vapply(regmatches(Y[i], m)[[1]], function(s) { v <- toks(gsub("</?sup>", "", s)); nv <- unname(MAP[as.character(v)]); if (!identical(sort(nv), sort(v))) NSUP <<- NSUP + 1; paste0("<sup>", fmt(nv), "</sup>") }, "")) }
NEWTXT <- character(35); NEWTXT[unname(MAP[as.character(1:35)])] <- OLDTXT; Y[RL] <- sprintf("%d. %s", 1:35, NEWTXT)          # 新编号 MAP[旧] 处放旧编号的文献
news <- supl(Y[seq_len(r0 - 1)])
ok_map <- length(olds) == length(news) && all(mapply(function(a, b) length(a) == length(b) && setequal(NEWTXT[b], OLDTXT[a]), olds, news))   # 每处上标所指的文献逐字相同（同一上标内按新编号排序）
ok_ord <- identical(unique(unlist(supl(body(Y)))), 1:35) && identical(as.integer(sub("^([0-9]+)[.] .*$", "\\1", Y[RL])), 1:35)
ok_li <- sum(grepl("as in masking of intensive-care records,<sup>21</sup>", Y, fixed = TRUE)) == 1 && startsWith(Y[RL[21]], "21. Li G, Freundlich RE")
if (!ok_map) STOP <- c(STOP, "换号后有上标所指的文献与 r19 编号下的文献不同")
if (!ok_ord) STOP <- c(STOP, "换号后上标第一次出现的顺序或文献表编号不是 1–35")
if (!ok_li) STOP <- c(STOP, "Li（第 21 篇）不在遮挡一句或文献表第 21 条不是 Li")
CHG <- names(MAP)[as.integer(names(MAP)) != MAP]
REN <- c("| r19 编号 | r20 编号 | 文献（前 60 个字符） |", "|---|---|---|", sprintf("| %s | %d | %s |", CHG, MAP[CHG], substr(OLDTXT[as.integer(CHG)], 1, 60)))
LOG <- c(LOG, sprintf("- 文献换号（按第一次引用的顺序）：%s；改动的上标 %d 处；35 篇编号连续、上标第一次出现的顺序为 1–35：%s；每处上标所指的文献与 r19 逐字相同：%s；Li 为第 21 篇并引在遮挡一句：%s",
  paste(sprintf("%s→%d", CHG, MAP[CHG]), collapse = "、"), NSUP, if (ok_ord) "是" else "**否**", if (ok_map) "是" else "**否**", if (ok_li) "是" else "**否**"))
# 5. 字数行与写出
kw <- one(grepl("^\\*\\*Word counts:\\*\\*", Y))
old <- regmatches(Y[kw], regexpr("abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+", Y[kw]))
Y <- rep1(Y, old, sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ",")), "字数行（按改后的正文重算）")
stopifnot(identical(cnt(Y), W))
REP <- file.path("output_safe", "U50b_text.md")
hdr <- c("# U50b：正文 r19 → r20（夜间总指令 J4 与 R20 补充 01；R/U50b_text.R 自动生成）", "", sprintf("生成：%s。r19 MD5 %s；替换源 MD5 %s；补充 01 MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F0), md5(FS), md5(FB)), "")
wl <- c("字数（项目的计数方法）：", "", paste0("- ", WS), "", sprintf("最终：摘要 %d、引言 %d、讨论 %d、正文主体 %d；%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (over(W)) "**超出上限**" else "都不超过上限"), "",
  "删去的文字：", "", paste0("- ", DEL), "", "文献换号对照（只换号，文献内容不变）：", "", REN)
if (length(STOP)) { writeLines(c(hdr, "**停下，没有写出 r20：**", paste0("- ", STOP), "", LOG, "", wl), REP, useBytes = TRUE); stop("STOP: ", paste(STOP, collapse = "；")) }
F1 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r20.md"); writeLines(Y, F1, useBytes = TRUE); stopifnot(identical(rd(F1), Y))
t0 <- one(Y == rd(file.path("manuscript", "manuscript_v10.md"))[1]); M <- Y[t0:length(Y)]
writeLines(M, file.path("manuscript", "manuscript_v11.md"), useBytes = TRUE); stopifnot(identical(rd(file.path("manuscript", "manuscript_v11.md")), M))
dir.create(file.path("manuscript", "_v11_build"), showWarnings = FALSE); saveRDS(list(MAP = MAP, DEL = DEL, W = W, LOG = LOG), file.path("manuscript", "_v11_build", "U50b_text_record.rds"))
writeLines(c(hdr, sprintf("r20 MD5 %s；manuscript_v11.md MD5 %s", md5(F1), md5(file.path("manuscript", "manuscript_v11.md"))), "", LOG, "", wl, "", "拼接后五节之外逐行与 r19 相同（断言）；写出后读回，与内存中的内容逐行相同。"), REP, useBytes = TRUE)
cat(sprintf("r20 written; words %s; cuts %d; renumbered sup %d\n", paste(names(W), W, collapse = " "), length(DEL), NSUP))
