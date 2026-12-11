# ============================================================
# U62（R23 / v14，指令第 2 步）：正文源稿 r23 → manuscript/manuscript_v14.md；记录 → output_safe/U62_text.md、manuscript/_v14_build/U62_text_record.rds（由 R/U60_text.R 改写）
#   输入（MD5 断言，见 R23_MD5.txt）：r23（v14 底稿）、R23_replacements.json（30 条，r22b → r23）、指令、修改记录；r22b 只核对 MD5 未变
#   独立核对：在 r22b 全文（各行以换行连接）上按 json 逐条替换，每条 old 在 r22b 中、以及做到这一条时都恰好一次；另按位置一次拼出全文，两者相同；
#     结果与 r23 逐行相同（只有第 1 行 Claude 说明除外；字数行是替换表的 W1）。否则停下（不写出 v14）
#   v14 正文 = r23 去掉第 1–2 行，只由本脚本改写标题页字数行（按组装脚本的计数；说明改为 counted by the assembly script，同 v13）；其他文字逐字不变
#   停下（R23）：替换不是恰好一次或结果与 r23 不同；正文主体 >3,950 或摘要 >400（另：引言 >400、讨论 >1,000，同前）
#   只记录：与 r22b 的数字多重集合、各节段数、U44 三句（结果两句应与 r21 逐字相同；方法一句按替换表 M 一条改写，记录与 r21 的差别）、上标顺序、限定语、占位
#   运行：Rscript --vanilla R/U62_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
V4 <- file.path("manuscript", "v4_input"); OB <- file.path("manuscript", "_v14_build"); dir.create(OB, showWarnings = FALSE)
F21 <- file.path(V4, "manuscript_v4_draft_r21.md"); F22b <- file.path(V4, "manuscript_v4_draft_r22b_20261104.md"); F23 <- file.path(V4, "manuscript_v4_draft_r23_20261104.md"); FJ <- file.path(V4, "R23_replacements.json")
stopifnot(md5(F21) == "f5e6161244262ca5d70c8a4a89737aec", md5(F22b) == "67770b2661d67e60d429a0d64e60f994", md5(F23) == "6b68674f1930e44adc35d9974c1b10a1", md5(FJ) == "60f10eb2b7fba37e84794d9564a7d1c0",
  md5(file.path(V4, "R23_v14_给ClaudeCode的指令_20261104.md")) == "4e10509fd651074359f28cf7b9278682", md5(file.path(V4, "R23_修改记录_20261104.md")) == "ec352b9b2e7566a81bc30c3d3dc06516")
X21 <- rd(F21); X <- rd(F22b); B <- rd(F23); J <- jsonlite::fromJSON(FJ, simplifyVector = TRUE)
stopifnot(nrow(J) == 30, identical(names(J), c("id", "cs19", "old", "new")), !anyDuplicated(J$id))
STOP <- character(); nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
# ---------- 1. 30 处替换（在 r22b 上独立做） ----------
T0 <- paste(X, collapse = "\n"); T1 <- T0; REP <- data.frame(id = J$id, cs19 = J$cs19, n_r22b = NA_integer_, n_at = NA_integer_, n_new_after = NA_integer_, stringsAsFactors = FALSE)
for (i in seq_len(nrow(J))) { REP$n_r22b[i] <- nocc(T0, J$old[i]); REP$n_at[i] <- nocc(T1, J$old[i])
  if (REP$n_r22b[i] != 1 || REP$n_at[i] != 1) { STOP <- c(STOP, sprintf("%s：原文在 r22b 中出现 %d 次、做到这一条时出现 %d 次（应各为 1）", J$id[i], REP$n_r22b[i], REP$n_at[i])); next }
  T1 <- sub(J$old[i], J$new[i], T1, fixed = TRUE) }
for (i in seq_len(nrow(J))) REP$n_new_after[i] <- if (nzchar(J$new[i])) nocc(T1, J$new[i]) else NA_integer_                              # 只记录（短的新句在别处本来就有时可大于 1）
if (!length(STOP)) { pos <- vapply(J$old, function(a) regexpr(a, T0, fixed = TRUE)[[1]], 0L); o <- order(pos); st <- pos[o]; en <- st + nchar(J$old[o]) - 1L
  ok_pos <- all(st[-1] > en[-length(en)]); T2 <- substr(T0, 1, st[1] - 1)
  for (j in seq_along(o)) T2 <- paste0(T2, J$new[o[j]], substr(T0, en[j] + 1, if (j < length(o)) st[j + 1] - 1 else nchar(T0)))
  if (!ok_pos || !identical(T2, T1)) STOP <- c(STOP, "按位置拼出的全文与逐条替换的结果不同（或原文的位置有重叠）") }
Y <- strsplit(T1, "\n", fixed = TRUE)[[1]]; if (length(Y) < length(X)) Y <- c(Y, rep("", length(X) - length(Y)))
kwB <- one(startsWith(B, "**Word counts:**"))
dl <- if (length(Y) == length(B)) which(Y != B) else -1L
if (length(Y) != length(B) || !all(dl == 1L)) STOP <- c(STOP, sprintf("在 r22b 上独立替换的结果与 r23 不同（行数 %d / %d；不同的行：%s）", length(Y), length(B), paste(setdiff(dl, 1L), collapse = "、")))
stopifnot(startsWith(B[1], "> **【Claude 稿件 r23"), B[2] == "")
# ---------- 2. 字数（计数同 R/U50_text.R、R/U60_text.R） ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))   # drop_ph、cnt、over
W22b <- cnt(X); W <- cnt(B)
if (over(W)) STOP <- c(STOP, sprintf("字数超限（摘要 %d、引言 %d、讨论 %d、正文主体 %d；上限 400、400、1,000、3,950）", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]))
Z <- B; WRX <- "abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+"
oldw <- regmatches(Z[kwB], regexpr(WRX, Z[kwB])); stopifnot(length(oldw) == 1, nocc(Z[kwB], oldw) == 1)
neww <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
NOTE0 <- "[counted by Claude with the method of the assembly script, to be recounted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"
NOTE1 <- "[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"                 # 同 v13 的写法
stopifnot(nocc(Z[kwB], NOTE0) == 1)
Z[kwB] <- sub(NOTE0, NOTE1, sub(oldw, neww, Z[kwB], fixed = TRUE), fixed = TRUE)
# ---------- 3. 只记录 ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
NRX <- "[0-9]+(?:[.,][0-9]+)*"
numt <- function(y) { s <- gsub("<sup>[^<]*</sup>", " ", rng(y)); unlist(regmatches(s, gregexpr(NRX, s, perl = TRUE))) }
supt <- function(y) unlist(regmatches(rng(y), gregexpr("<sup>[^<]*</sup>", rng(y))))
tdiff <- function(a, b) { k <- sort(union(a, b)); d <- vapply(k, function(v) sum(b == v) - sum(a == v), 0L); d[d != 0] }
DN <- tdiff(numt(X), numt(B)); DS <- tdiff(supt(X), supt(B))
paras <- function(y) { h <- grepl("^#{2,3} ", y); g <- cumsum(h); nm <- c("（标题页）", y[h])[g + 1]
  keep <- !h & nzchar(y) & y != "---" & seq_along(y) > 2; tapply(keep, factor(nm, levels = unique(nm)), sum) }
P22b <- paras(X); PB <- paras(B); ok_par <- identical(names(P22b), names(PB)) && all(P22b == PB)
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44R <- rbind(c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
ok_u44r <- identical(apply(U44R, 1, function(r) sent(X21, r[1], r[2])), apply(U44R, 1, function(r) sent(B, r[1], r[2])))
M21 <- sent(X21, "In a post hoc masking test using exposure data only, ", "compared 5- and 15-minute carry-forward.")
M23 <- sent(B, "In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward.")
ok_u44m <- identical(sub("masking test", "masking stress test", sub("15-minute carry-forward.", "15-minute arterial-only carry-forward.", M21, fixed = TRUE), fixed = TRUE), M23)   # 方法一句只差这两处（R23 第 5 步）
sup1 <- function(y) { b <- y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]; s <- unlist(regmatches(b, gregexpr("<sup>[^<]+</sup>", b)))
  unique(unlist(lapply(gsub("</?sup>", "", s), function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))))) }
ok_ord <- identical(sup1(B), 1:35)
qual <- vapply(c("## Abstract", "## Introduction"), function(h) { s <- paste(B[one(B == h):length(B)], collapse = " "); f <- regexpr("time without a valid reading", s, fixed = TRUE); grepl("^time without a valid reading under the ((specified )?processing rules|rules used)", substring(s, f)) }, TRUE)
ph <- function(y) unlist(regmatches(y, gregexpr("\\[待[^]]*\\]", y)))
# ---------- 报告 ----------
REPF <- file.path("output_safe", "U62_text.md")
fmtd <- function(d) if (length(d)) paste(sprintf("「%s」%+d", names(d), d), collapse = "，") else "没有"
hdr <- c("# U62：v14 正文（R23；R/U62_text.R 自动生成）", "", sprintf("生成：%s。r23 MD5 %s；r22b MD5 %s；替换表 json MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F23), md5(F22b), md5(FJ)), "")
rtab <- c("| id | CS19 | r22b 中原文出现次数 | 做到这一条时原文出现次数 | 替换后新句出现次数 |", "|---|---|---|---|---|", sprintf("| %s | %s | %d | %d | %s |", REP$id, REP$cs19, REP$n_r22b, REP$n_at, ifelse(is.na(REP$n_new_after), "—（新文为空：删去原句）", as.character(REP$n_new_after))))
pn <- function(P) paste(sprintf("%s %d", sub("^#+ ", "", names(P)), P), collapse = "；")
wl <- c(sprintf("- 在 r22b 上独立做 30 处替换（每条原文恰好一次；按位置一次拼出的全文与逐条替换相同），结果与 r23 逐行相同（只有第 1 行除外）：%s", if (!length(STOP) || !any(grepl("r23 不同|恰好|位置", STOP))) "是" else "**否**"),
  sprintf("- 字数（组装脚本的计数）：r22b 摘要 %d、引言 %d、讨论 %d、正文主体 %d；**r23 / v14 %d、%d、%d、%d**；%s", W22b[["abs"]], W22b[["intro"]], W22b[["disc"]], W22b[["body"]],
    W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (over(W)) "**超出上限**" else "都不超过上限（400、400、1,000、3,950）"),
  sprintf("- 字数行（第 %d 行）：「%s」→「%s」；说明「%s」→「%s」", kwB, oldw, neww, NOTE0, NOTE1),
  sprintf("- 数字多重集合（摘要至讨论，含 Key Points；上标之外）：r23 与 r22b 的差别 %s；上标 %s（只记录）", fmtd(DN), fmtd(DS)),
  sprintf("- 各节段数与 r22b 相同：%s（r23：%s）", if (ok_par) "是" else "**否**", pn(PB)),
  sprintf("- U44 结果两句与 r21 逐字相同：%s；方法一句与 r21 只差「masking test」→「masking stress test」与「carry-forward」前加「arterial-only」两处：%s", if (ok_u44r) "是" else "**否**", if (ok_u44m) "是" else "**否**"),
  sprintf("- 正文上标第一次出现的顺序为 1–35：%s", if (ok_ord) "是" else "**否**"),
  sprintf("- 摘要、引言中「time without a valid reading」第一次出现时带限定：%s", paste(sprintf("%s %s", sub("## ", "", names(qual)), ifelse(qual, "是", "**否**")), collapse = "，")),
  sprintf("- 作者占位「[待…]」：r22b %d 处，r23 %d 处", length(ph(X)), length(ph(B))))
REC <- list(J = J, REP = REP, W22b = W22b, W = W, oldw = oldw, neww = neww, kw = kwB, DN = DN, P22b = P22b, PB = PB, ok_u44r = ok_u44r, ok_u44m = ok_u44m, M21 = M21, M23 = M23)
saveRDS(REC, file.path(OB, "U62_text_record.rds"))
if (length(STOP)) { writeLines(c(hdr, "**停下，没有写出 v14：**", paste0("- ", STOP), "", rtab, "", wl), REPF, useBytes = TRUE); stop("STOP: ", paste(STOP, collapse = "；")) }
M <- Z[-(1:2)]; F14 <- file.path("manuscript", "manuscript_v14.md"); writeLines(M, F14, useBytes = TRUE); stopifnot(identical(rd(F14), M))
dz <- which(B[-(1:2)] != M); stopifnot(identical(dz, kwB - 2L))                                     # 与 r23 只差字数行
writeLines(c(hdr, sprintf("manuscript_v14.md MD5 %s（= r23 去掉第 1–2 行，只改字数行）", md5(F14)), "", rtab, "", wl, "", "写出后读回，与内存中的内容逐行相同；与 r23（去掉第 1–2 行）只差字数行。"), REPF, useBytes = TRUE)
cat(sprintf("v14 written; words %s; digits vs r22b %s\n", paste(names(W), W, collapse = " "), fmtd(DN)))
