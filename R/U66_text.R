# ============================================================
# U66（R25 / v16，指令第 1 步；按补充 02 改用 r25b）：正文源稿 r25b → manuscript/manuscript_v16.md；记录 → output_safe/U66_text.md、manuscript/_v16_build/U66_text_record.rds（由 R/U64_text.R 改写）
#   输入（MD5 断言，见 R25_MD5.txt、R25_指令_MD5.txt、R25_补充_01_MD5.txt、R25_补充_02_MD5.txt）：r25b（v16 底稿，取代 r25）、R25b_replacements.json（23 条，manuscript_v15.md → r25b，取代 R25_replacements.json）、指令、补充 01、补充 02、两份修改记录
#   1. 独立核对：在 manuscript_v15.md 全文（各行以换行连接；读入时行尾 CRLF 已去掉）上按 json（23 条）逐条替换，每条 old 在 v15 中、以及做到这一条时都恰好一次；另按位置一次拼出全文，两者相同；
#      结果与 r25b 去掉第 1–2 行后逐行相同。否则停下（不写出 v16）
#   2. v16 正文 = r25b 去掉第 1–2 行，由本脚本按组装脚本的计数改写标题页字数行的四个数（r25b 的字数行已是 counted by the assembly script 的写法）；其他文字逐字不变
#   停下（R25）：替换不是恰好一次或结果与 r25b 不同；正文主体 >3,950、摘要 >400 或讨论 >1,000；正文首次引用顺序不是 1–35
#   只记录：与 v15 的数字多重集合、各节段数、U44 三句（应与 v15 逐字相同）、限定语、占位
#   运行：Rscript --vanilla R/U66_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
V4 <- file.path("manuscript", "v4_input"); OB <- file.path("manuscript", "_v16_build"); dir.create(OB, showWarnings = FALSE)
F15 <- file.path("manuscript", "manuscript_v15.md"); F25 <- file.path(V4, "manuscript_v4_draft_r25b_20261107.md"); FJ <- file.path(V4, "R25b_replacements.json")
stopifnot(md5(F15) == "13be7e7a6e37d1a084b5ac4c7ec752b5", md5(F25) == "97a2f56dc4f2e09595fd8ea601721312", md5(FJ) == "854f607f595fd24e687f8d080b6eab33", md5(file.path(V4, "R25_补充_02_20261107.md")) == "89551881b5c451d47b5d26d33707dc81", md5(file.path(V4, "R25b_修改记录_20261107.md")) == "51f3fe2563f9f6e17273267da934ae3c",
  md5(file.path(V4, "R25_v16_给ClaudeCode的指令_20261107.md")) == "61e5dd639a208990e06e5a317e7ed301", md5(file.path(V4, "R25_补充_01_20261107.md")) == "d2a0d059acae37a101880904f60b9ae7",
  md5(file.path(V4, "R25_修改记录_20261107.md")) == "9244cbb67d9ee45e8491b73878394dc7", system2("git", c("diff", "--quiet", "ms-draft-v15-pre", "--", "manuscript/manuscript_v15.md")) == 0)
X <- rd(F15); B <- rd(F25); J <- jsonlite::fromJSON(FJ, simplifyVector = TRUE)
stopifnot(nrow(J) == 23, setequal(names(J), c("id", "old", "new")), !anyDuplicated(J$id), startsWith(B[1], "> **【Claude 稿件 r25b"), B[2] == "")
STOP <- character(); nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
B0 <- B[-(1:2)]
# ---------- 1. 11 处替换（在 v15 上独立做） ----------
T0 <- paste(X, collapse = "\n"); T1 <- T0; REP <- data.frame(id = J$id, n_v15 = NA_integer_, n_at = NA_integer_, n_new_after = NA_integer_, stringsAsFactors = FALSE)
for (i in seq_len(nrow(J))) { REP$n_v15[i] <- nocc(T0, J$old[i]); REP$n_at[i] <- nocc(T1, J$old[i])
  if (REP$n_v15[i] != 1 || REP$n_at[i] != 1) { STOP <- c(STOP, sprintf("%s：原文在 v15 中出现 %d 次、做到这一条时出现 %d 次（应各为 1）", J$id[i], REP$n_v15[i], REP$n_at[i])); next }
  T1 <- sub(J$old[i], J$new[i], T1, fixed = TRUE) }
for (i in seq_len(nrow(J))) REP$n_new_after[i] <- if (nzchar(J$new[i])) nocc(T1, J$new[i]) else NA_integer_
if (!length(STOP)) { pos <- vapply(J$old, function(a) regexpr(a, T0, fixed = TRUE)[[1]], 0L); o <- order(pos); st <- pos[o]; en <- st + nchar(J$old[o]) - 1L
  ok_pos <- all(st[-1] > en[-length(en)]); T2 <- substr(T0, 1, st[1] - 1)
  for (j in seq_along(o)) T2 <- paste0(T2, J$new[o[j]], substr(T0, en[j] + 1, if (j < length(o)) st[j + 1] - 1 else nchar(T0)))
  if (!ok_pos || !identical(T2, T1)) STOP <- c(STOP, "按位置拼出的全文与逐条替换的结果不同（或原文的位置有重叠）") }
Y <- strsplit(T1, "\n", fixed = TRUE)[[1]]; if (length(Y) < length(X)) Y <- c(Y, rep("", length(X) - length(Y)))
dl <- if (length(Y) == length(B0)) which(Y != B0) else -1L
if (length(Y) != length(B0) || length(dl)) STOP <- c(STOP, sprintf("在 v15 上独立替换的结果与 r25b（去掉第 1–2 行）不同（行数 %d / %d；不同的行：%s）", length(Y), length(B0), paste(dl, collapse = "、")))
kwB <- one(startsWith(B0, "**Word counts:**"))
# ---------- 2. 字数（计数同 R/U50_text.R、R/U64_text.R） ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))   # drop_ph、cnt、over
W15 <- cnt(c("", "", X)); W <- cnt(B)                                                          # cnt 的范围以标题行定位，与前缀两行无关
if (over(W)) STOP <- c(STOP, sprintf("字数超限（摘要 %d、引言 %d、讨论 %d、正文主体 %d；上限 400、400、1,000、3,950）", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]))
okWexp <- all(unlist(W[c("abs", "intro", "disc", "body")]) == c(398, 377, 998, 3947))                                 # 补充 02 第 1 条：398、377、998、3,947（只记录是否相同；超限才停下）
Z <- B0; WRX <- "abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+"
oldw <- regmatches(Z[kwB], regexpr(WRX, Z[kwB])); stopifnot(length(oldw) == 1, nocc(Z[kwB], oldw) == 1)
neww <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
NOTE1 <- "[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"
stopifnot(nocc(Z[kwB], NOTE1) == 1)
Z[kwB] <- sub(oldw, neww, Z[kwB], fixed = TRUE)
# ---------- 3. 引用顺序（停下条件）与只记录的项 ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
cites <- function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))
sup1 <- function(y) { b <- rng(y); s <- unlist(regmatches(b, gregexpr("<sup>[^<]+</sup>", b))); unique(unlist(lapply(gsub("</?sup>", "", s), cites))) }
ok_ord <- identical(sup1(B0), 1:35); if (!ok_ord) STOP <- c(STOP, sprintf("正文首次引用顺序不是 1–35：%s", paste(sup1(B0), collapse = ",")))
r0 <- one(B0 == "## References"); nref <- sum(grepl("^[0-9]+\\. ", B0[(r0 + 1):length(B0)]) & cumsum(grepl("^## ", B0[(r0 + 1):length(B0)])) == 0)
NRX <- "[0-9]+(?:[.,][0-9]+)*"
numt <- function(y) { s <- gsub("<sup>[^<]*</sup>", " ", rng(y)); unlist(regmatches(s, gregexpr(NRX, s, perl = TRUE))) }
supt <- function(y) unlist(regmatches(rng(y), gregexpr("<sup>[^<]*</sup>", rng(y))))
tdiff <- function(a, b) { k <- sort(union(a, b)); d <- vapply(k, function(v) sum(b == v) - sum(a == v), 0L); d[d != 0] }
DN <- tdiff(numt(X), numt(B0)); DS <- tdiff(supt(X), supt(B0))
paras <- function(y) { h <- grepl("^#{2,3} ", y); g <- cumsum(h); nm <- c("（标题页）", y[h])[g + 1]
  keep <- !h & nzchar(y) & y != "---"; tapply(keep, factor(nm, levels = unique(nm)), sum) }
P15 <- paras(X); PB <- paras(B0); ok_par <- identical(names(P15), names(PB)) && all(P15 == PB)
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44 <- rbind(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
ok_u44 <- identical(apply(U44, 1, function(r) sent(X, r[1], r[2])), apply(U44, 1, function(r) sent(B0, r[1], r[2])))
qual <- vapply(c("## Abstract", "## Introduction"), function(h) { s <- paste(B0[one(B0 == h):length(B0)], collapse = " "); f <- regexpr("time without a valid reading", s, fixed = TRUE); grepl("^time without a valid reading under the ((specified )?processing rules|rules used)", substring(s, f)) }, TRUE)
ph <- function(y) unlist(regmatches(y, gregexpr("\\[待[^]]*\\]", y)))
# ---------- 报告 ----------
REPF <- file.path("output_safe", "U66_text.md")
fmtd <- function(d) if (length(d)) paste(sprintf("「%s」%+d", names(d), d), collapse = "，") else "没有"
hdr <- c("# U66：v16 正文（R25 与补充 02：r25b；R/U66_text.R 自动生成）", "", sprintf("生成：%s。r25b MD5 %s；v15 正文 MD5 %s；替换表 json MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F25), md5(F15), md5(FJ)), "")
rtab <- c("| id | v15 中原文出现次数 | 做到这一条时原文出现次数 | 替换后新句出现次数 |", "|---|---|---|---|", sprintf("| %s | %d | %d | %s |", REP$id, REP$n_v15, REP$n_at, ifelse(is.na(REP$n_new_after), "—（新文为空）", as.character(REP$n_new_after))))
pn <- function(P) paste(sprintf("%s %d", sub("^#+ ", "", names(P)), P), collapse = "；")
wl <- c(sprintf("- 在 v15 上独立做 23 处替换（每条原文恰好一次；按位置一次拼出的全文与逐条替换相同），结果与 r25b（去掉第 1–2 行）逐行相同：%s", if (!length(STOP) || !any(grepl("r25b|恰好|位置", STOP))) "是" else "**否**"),
  sprintf("- 字数（组装脚本的计数）：v15 摘要 %d、引言 %d、讨论 %d、正文主体 %d；**r25b / v16 %d、%d、%d、%d**；%s；与补充 02 所写（398、377、998、3,947）相同：%s", W15[["abs"]], W15[["intro"]], W15[["disc"]], W15[["body"]],
    W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (over(W)) "**超出上限**" else "都不超过上限（400、400、1,000、3,950）", if (okWexp) "是" else "**否**"),
  sprintf("- 字数行（第 %d 行）：「%s」→「%s」（%s）", kwB, oldw, neww, if (identical(oldw, neww)) "四个数与 r25b 原写的相同" else "**与 r25b 原写的不同**"),
  sprintf("- 正文首次引用顺序为 1–35：%s；参考文献表 %d 篇", if (ok_ord) "是" else "**否**", nref),
  sprintf("- 数字多重集合（摘要至讨论，含 Key Points；上标之外）：r25b 与 v15 的差别 %s；上标 %s（只记录）", fmtd(DN), fmtd(DS)),
  sprintf("- 各节段数与 v15 相同：%s（r25b：%s）", if (ok_par) "是" else "**否**", pn(PB)),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 v15 逐字相同：%s", if (ok_u44) "是" else "**否**"),
  sprintf("- 摘要、引言中「time without a valid reading」第一次出现时带限定：%s", paste(sprintf("%s %s", sub("## ", "", names(qual)), ifelse(qual, "是", "**否**")), collapse = "，")),
  sprintf("- 作者占位「[待…]」：v15 %d 处，r25b %d 处", length(ph(X)), length(ph(B0))))
REC <- list(J = J, REP = REP, W15 = W15, W = W, oldw = oldw, neww = neww, kw = kwB, DN = DN, P15 = P15, PB = PB, ok_u44 = ok_u44, ok_ord = ok_ord)
saveRDS(REC, file.path(OB, "U66_text_record.rds"))
if (length(STOP)) { writeLines(c(hdr, "**停下，没有写出 v16：**", paste0("- ", STOP), "", rtab, "", wl), REPF, useBytes = TRUE); stop("STOP: ", paste(STOP, collapse = "；")) }
M <- Z; F16 <- file.path("manuscript", "manuscript_v16.md"); writeLines(M, F16, useBytes = TRUE); stopifnot(identical(rd(F16), M))
dz <- which(B0 != M); stopifnot(length(dz) == 0 || identical(dz, kwB))                                # 与 r25b（去掉第 1–2 行）至多只差字数行
writeLines(c(hdr, sprintf("manuscript_v16.md MD5 %s（= r25b 去掉第 1–2 行%s）", md5(F16), if (length(dz)) "，只改字数行" else "；字数行的四个数与组装脚本的计数相同，没有改动"), "", rtab, "", wl, "", "写出后读回，与内存中的内容逐行相同。"), REPF, useBytes = TRUE)
cat(sprintf("v16 written; words %s; digits vs v15 %s\n", paste(names(W), W, collapse = " "), fmtd(DN)))
