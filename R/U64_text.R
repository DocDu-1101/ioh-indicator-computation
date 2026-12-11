# ============================================================
# U64（R24 / v15，指令第 1 步）：正文源稿 r24 → manuscript/manuscript_v15.md；记录 → output_safe/U64_text.md、manuscript/_v15_build/U64_text_record.rds（由 R/U62_text.R 改写）
#   输入（MD5 断言，见 R24_MD5.txt、R24_指令_MD5.txt）：r23b（底稿）、r24（v15 底稿）、R24_replacements.json（21 条，r23b → r24）、指令、修改记录、A14 第 4 版
#   0. 先核对底稿：r23b 去掉第 1–2 行后，除字数行外与 manuscript/manuscript_v14b.md 逐行相同（行尾 CRLF 不计）；否则停下
#   1. 独立核对：在 r23b 全文（各行以换行连接）上按 json 逐条替换，每条 old 在 r23b 中、以及做到这一条时都恰好一次；另按位置一次拼出全文，两者相同；
#      结果与 r24 逐行相同（只有第 1 行 Claude 说明除外；字数行是替换表的 W1）。否则停下（不写出 v15）
#   2. v15 正文 = r24 去掉第 1–2 行，只由本脚本改写标题页字数行（按组装脚本的计数；说明改为 counted by the assembly script，同 v13、v14）；其他文字逐字不变
#   停下（R24）：底稿与 v14b 有别的差异；替换不是恰好一次或结果与 r24 不同；正文主体 >3,950 或摘要 >400；正文首次引用顺序不是 1–35
#   只记录：与 r23b 的数字多重集合、各节段数、U44 三句（应与 r23b 逐字相同）、[20] 首次出现的句子、限定语、占位
#   运行：Rscript --vanilla R/U64_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
V4 <- file.path("manuscript", "v4_input"); OB <- file.path("manuscript", "_v15_build"); dir.create(OB, showWarnings = FALSE)
F23b <- file.path(V4, "manuscript_v4_draft_r23b_20261105.md"); F24 <- file.path(V4, "manuscript_v4_draft_r24_20261105.md"); FJ <- file.path(V4, "R24_replacements.json")
F14b <- file.path("manuscript", "manuscript_v14b.md")
stopifnot(md5(F23b) == "22f98ef115ddd189287dff52af7d4e20", md5(F24) == "99a1fff8aa21ac6e7a57ad24c36e8762", md5(FJ) == "0e5ef140f5c29a62c3a08b38eb24c11c",
  md5(file.path(V4, "R24_v15_给ClaudeCode的指令_20261105.md")) == "779bf91cfd88c88144ce42da5afe705a", md5(file.path(V4, "R24_修改记录_20261105.md")) == "55c0aa2ccb2ac9662884169f0b890db5",
  md5(file.path(V4, "R24_A14_Record_of_AI_tool_use_v4_20261105.md")) == "4327a8fa5813486c9edf1062100d10da", md5(F14b) == "d32be904f49189516b633891fb900972")
X <- rd(F23b); B <- rd(F24); V14b <- rd(F14b); J <- jsonlite::fromJSON(FJ, simplifyVector = TRUE)
stopifnot(nrow(J) == 21, setequal(names(J), c("id", "source", "old", "new")), !anyDuplicated(J$id))
STOP <- character(); nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
# ---------- 0. 底稿 r23b 与 v14b ----------
stopifnot(startsWith(X[1], "> **【Claude 稿件 r23"), X[2] == "")
X0 <- X[-(1:2)]; kw0 <- one(startsWith(X0, "**Word counts:**"))
d0 <- if (length(X0) == length(V14b)) which(X0 != V14b) else -1L
ok0 <- length(X0) == length(V14b) && identical(d0, kw0)
if (!ok0) STOP <- c(STOP, sprintf("底稿 r23b（去掉第 1–2 行）与 v14b 除字数行外还有差异（行数 %d / %d；不同的行：%s）", length(X0), length(V14b), paste(setdiff(d0, kw0), collapse = "、")))
# ---------- 1. 21 处替换（在 r23b 上独立做） ----------
T0 <- paste(X, collapse = "\n"); T1 <- T0; REP <- data.frame(id = J$id, n_r23b = NA_integer_, n_at = NA_integer_, n_new_after = NA_integer_, stringsAsFactors = FALSE)
for (i in seq_len(nrow(J))) { REP$n_r23b[i] <- nocc(T0, J$old[i]); REP$n_at[i] <- nocc(T1, J$old[i])
  if (REP$n_r23b[i] != 1 || REP$n_at[i] != 1) { STOP <- c(STOP, sprintf("%s：原文在 r23b 中出现 %d 次、做到这一条时出现 %d 次（应各为 1）", J$id[i], REP$n_r23b[i], REP$n_at[i])); next }
  T1 <- sub(J$old[i], J$new[i], T1, fixed = TRUE) }
for (i in seq_len(nrow(J))) REP$n_new_after[i] <- if (nzchar(J$new[i])) nocc(T1, J$new[i]) else NA_integer_                              # 只记录（短的新句在别处本来就有时可大于 1）
if (!length(STOP)) { pos <- vapply(J$old, function(a) regexpr(a, T0, fixed = TRUE)[[1]], 0L); o <- order(pos); st <- pos[o]; en <- st + nchar(J$old[o]) - 1L
  ok_pos <- all(st[-1] > en[-length(en)]); T2 <- substr(T0, 1, st[1] - 1)
  for (j in seq_along(o)) T2 <- paste0(T2, J$new[o[j]], substr(T0, en[j] + 1, if (j < length(o)) st[j + 1] - 1 else nchar(T0)))
  if (!ok_pos || !identical(T2, T1)) STOP <- c(STOP, "按位置拼出的全文与逐条替换的结果不同（或原文的位置有重叠）") }
Y <- strsplit(T1, "\n", fixed = TRUE)[[1]]; if (length(Y) < length(X)) Y <- c(Y, rep("", length(X) - length(Y)))
kwB <- one(startsWith(B, "**Word counts:**"))
dl <- if (length(Y) == length(B)) which(Y != B) else -1L
if (length(Y) != length(B) || !all(dl == 1L)) STOP <- c(STOP, sprintf("在 r23b 上独立替换的结果与 r24 不同（行数 %d / %d；不同的行：%s）", length(Y), length(B), paste(setdiff(dl, 1L), collapse = "、")))
stopifnot(startsWith(B[1], "> **【Claude 稿件 r24"), B[2] == "")
# ---------- 2. 字数（计数同 R/U50_text.R、R/U62_text.R） ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))   # drop_ph、cnt、over
W23b <- cnt(X); W <- cnt(B)
if (over(W)) STOP <- c(STOP, sprintf("字数超限（摘要 %d、引言 %d、讨论 %d、正文主体 %d；上限 400、400、1,000、3,950）", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]))
okWexp <- all(unlist(W[c("abs", "intro", "disc", "body")]) == c(396, 377, 938, 3950))                                  # 指令第 1 步：396、377、938、3,950（只记录是否相同；超限才停下）
Z <- B; WRX <- "abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+"
oldw <- regmatches(Z[kwB], regexpr(WRX, Z[kwB])); stopifnot(length(oldw) == 1, nocc(Z[kwB], oldw) == 1)
neww <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
NOTE0 <- "[counted by Claude with the method of the assembly script, to be recounted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"
NOTE1 <- "[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"                 # 同 v13、v14 的写法
stopifnot(nocc(Z[kwB], NOTE0) == 1)
Z[kwB] <- sub(NOTE0, NOTE1, sub(oldw, neww, Z[kwB], fixed = TRUE), fixed = TRUE)
# ---------- 3. 引用顺序（停下条件）与只记录的项 ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
sup1 <- function(y) { b <- rng(y); s <- unlist(regmatches(b, gregexpr("<sup>[^<]+</sup>", b)))
  unique(unlist(lapply(gsub("</?sup>", "", s), function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))))) }
ok_ord <- identical(sup1(B), 1:35); if (!ok_ord) STOP <- c(STOP, sprintf("正文首次引用顺序不是 1–35：%s", paste(sup1(B), collapse = ",")))
r0 <- one(B == "## References"); nref <- sum(grepl("^[0-9]+\\. ", B[(r0 + 1):length(B)]) & cumsum(grepl("^## ", B[(r0 + 1):length(B)])) == 0)
# [20] 首次出现的句子（指令：移到方法 Q1 失败界限一句，仍在 [19] 之后、[21] 之前）
cites <- function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))
first_line <- function(y, n) { b <- rng(y); off <- one(y == "## Abstract") - 1L; for (i in seq_along(b)) { s <- unlist(regmatches(b[i], gregexpr("<sup>[^<]+</sup>", b[i]))); if (any(vapply(gsub("</?sup>", "", s), function(t) n %in% cites(t), TRUE))) return(off + i) }; NA_integer_ }
l20 <- first_line(B, 20L); l19 <- first_line(B, 19L); l21 <- first_line(B, 21L)
sec_of <- function(y, i) { h <- which(grepl("^#{2,3} ", y[seq_len(i)])); sub("^#+ ", "", y[max(h)]) }
s20 <- local({ s <- B[l20]; p <- regexpr("<sup>([^<]*,)?20(,[^<]*)?</sup>", s); if (p < 0) p <- regexpr("<sup>[^<]*</sup>", s); st <- max(c(0, gregexpr("[.] ", substr(s, 1, p))[[1]])); substr(s, st + 1, p + attr(p, "match.length") - 1) })
NRX <- "[0-9]+(?:[.,][0-9]+)*"
numt <- function(y) { s <- gsub("<sup>[^<]*</sup>", " ", rng(y)); unlist(regmatches(s, gregexpr(NRX, s, perl = TRUE))) }
supt <- function(y) unlist(regmatches(rng(y), gregexpr("<sup>[^<]*</sup>", rng(y))))
tdiff <- function(a, b) { k <- sort(union(a, b)); d <- vapply(k, function(v) sum(b == v) - sum(a == v), 0L); d[d != 0] }
DN <- tdiff(numt(X), numt(B)); DS <- tdiff(supt(X), supt(B))
paras <- function(y) { h <- grepl("^#{2,3} ", y); g <- cumsum(h); nm <- c("（标题页）", y[h])[g + 1]
  keep <- !h & nzchar(y) & y != "---" & seq_along(y) > 2; tapply(keep, factor(nm, levels = unique(nm)), sum) }
P23b <- paras(X); PB <- paras(B); ok_par <- identical(names(P23b), names(PB)) && all(P23b == PB)
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44 <- rbind(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
ok_u44 <- identical(apply(U44, 1, function(r) sent(X, r[1], r[2])), apply(U44, 1, function(r) sent(B, r[1], r[2])))
qual <- vapply(c("## Abstract", "## Introduction"), function(h) { s <- paste(B[one(B == h):length(B)], collapse = " "); f <- regexpr("time without a valid reading", s, fixed = TRUE); grepl("^time without a valid reading under the ((specified )?processing rules|rules used)", substring(s, f)) }, TRUE)
ph <- function(y) unlist(regmatches(y, gregexpr("\\[待[^]]*\\]", y)))
# ---------- 报告 ----------
REPF <- file.path("output_safe", "U64_text.md")
fmtd <- function(d) if (length(d)) paste(sprintf("「%s」%+d", names(d), d), collapse = "，") else "没有"
hdr <- c("# U64：v15 正文（R24；R/U64_text.R 自动生成）", "", sprintf("生成：%s。r24 MD5 %s；r23b MD5 %s；替换表 json MD5 %s；v14b 正文 MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F24), md5(F23b), md5(FJ), md5(F14b)), "")
rtab <- c("| id | r23b 中原文出现次数 | 做到这一条时原文出现次数 | 替换后新句出现次数 |", "|---|---|---|---|", sprintf("| %s | %d | %d | %s |", REP$id, REP$n_r23b, REP$n_at, ifelse(is.na(REP$n_new_after), "—（新文为空：删去原句）", as.character(REP$n_new_after))))
pn <- function(P) paste(sprintf("%s %d", sub("^#+ ", "", names(P)), P), collapse = "；")
wl <- c(sprintf("- 底稿 r23b（去掉第 1–2 行）除字数行（第 %d 行）外与 manuscript_v14b.md 逐行相同（行尾不计）：%s", kw0, if (ok0) "是" else "**否**"),
  sprintf("- 在 r23b 上独立做 21 处替换（每条原文恰好一次；按位置一次拼出的全文与逐条替换相同），结果与 r24 逐行相同（只有第 1 行除外）：%s", if (!length(STOP) || !any(grepl("r24 不同|恰好|位置", STOP))) "是" else "**否**"),
  sprintf("- 字数（组装脚本的计数）：r23b 摘要 %d、引言 %d、讨论 %d、正文主体 %d；**r24 / v15 %d、%d、%d、%d**；%s；与指令所写（396、377、938、3,950）相同：%s", W23b[["abs"]], W23b[["intro"]], W23b[["disc"]], W23b[["body"]],
    W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (over(W)) "**超出上限**" else "都不超过上限（400、400、1,000、3,950）", if (okWexp) "是" else "**否**"),
  sprintf("- 字数行（第 %d 行）：「%s」→「%s」；说明「%s」→「%s」", kwB, oldw, neww, NOTE0, NOTE1),
  sprintf("- 正文首次引用顺序为 1–35：%s；参考文献表 %d 篇", if (ok_ord) "是" else "**否**", nref),
  sprintf("- [20] 首次出现在第 %d 行（%s）：「%s」；[19] 首次出现在第 %d 行、[21] 在第 %d 行", l20, sec_of(B, l20), s20, l19, l21),
  sprintf("- 数字多重集合（摘要至讨论，含 Key Points；上标之外）：r24 与 r23b 的差别 %s；上标 %s（只记录）", fmtd(DN), fmtd(DS)),
  sprintf("- 各节段数与 r23b 相同：%s（r24：%s）", if (ok_par) "是" else "**否**", pn(PB)),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 r23b 逐字相同：%s", if (ok_u44) "是" else "**否**"),
  sprintf("- 摘要、引言中「time without a valid reading」第一次出现时带限定：%s", paste(sprintf("%s %s", sub("## ", "", names(qual)), ifelse(qual, "是", "**否**")), collapse = "，")),
  sprintf("- 作者占位「[待…]」：r23b %d 处，r24 %d 处", length(ph(X)), length(ph(B))))
REC <- list(J = J, REP = REP, W23b = W23b, W = W, oldw = oldw, neww = neww, kw = kwB, DN = DN, P23b = P23b, PB = PB, ok_u44 = ok_u44, ok0 = ok0, ok_ord = ok_ord, l20 = l20, s20 = s20)
saveRDS(REC, file.path(OB, "U64_text_record.rds"))
if (length(STOP)) { writeLines(c(hdr, "**停下，没有写出 v15：**", paste0("- ", STOP), "", rtab, "", wl), REPF, useBytes = TRUE); stop("STOP: ", paste(STOP, collapse = "；")) }
M <- Z[-(1:2)]; F15 <- file.path("manuscript", "manuscript_v15.md"); writeLines(M, F15, useBytes = TRUE); stopifnot(identical(rd(F15), M))
dz <- which(B[-(1:2)] != M); stopifnot(identical(dz, kwB - 2L))                                     # 与 r24 只差字数行
writeLines(c(hdr, sprintf("manuscript_v15.md MD5 %s（= r24 去掉第 1–2 行，只改字数行）", md5(F15)), "", rtab, "", wl, "", "写出后读回，与内存中的内容逐行相同；与 r24（去掉第 1–2 行）只差字数行。"), REPF, useBytes = TRUE)
cat(sprintf("v15 written; words %s; digits vs r23b %s; [20] first at line %d\n", paste(names(W), W, collapse = " "), fmtd(DN), l20))
