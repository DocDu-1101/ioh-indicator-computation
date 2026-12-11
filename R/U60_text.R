# ============================================================
# U60（R22b / v13，指令第 1 步）：正文源稿 r22b → manuscript/manuscript_v13.md；记录 → output_safe/U60_text.md、manuscript/_v13_build/U60_text_record.rds
#   输入（MD5 断言，见 R22b_v13_MD5.txt）：r22b（v13 底稿）、R22b_replacements.json（11 条：审核 E01–E09，v13 计划内 V1 文献 21 期号、V2 AI 声明出处）；r21、r22 只核对 MD5 未变
#   独立核对：在 r22 全文（各行以换行连接）上按 json 逐条替换，每条 old 在 r22 中、以及做到这一条时都恰好一次；另按位置一次拼出全文，两者相同；
#     结果与 r22b 逐行相同（第 1 行 Claude 说明与标题页字数行除外）。否则停下（不写出 v13）
#   v13 正文 = r22b 去掉第 1–2 行（同 v12 与 r21 的关系），只由本脚本改写标题页字数行（按组装脚本的计数；说明改为 counted by the assembly script，同 r21）；其他文字逐字不变
#   停下：替换不是恰好一次或结果与 r22b 不同；正文主体 >3,950 或任一部分超限（R22b 停下条件）
#   只记录（不作停下条件）：与 r22、r21 的数字多重集合、各节段数、U44 三句、上标顺序、限定语、占位
#   运行：Rscript --vanilla R/U60_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
V4 <- file.path("manuscript", "v4_input"); OB <- file.path("manuscript", "_v13_build"); dir.create(OB, showWarnings = FALSE)
F21 <- file.path(V4, "manuscript_v4_draft_r21.md"); F22 <- file.path(V4, "manuscript_v4_draft_r22_rewrite_candidate_20261104.md"); F22b <- file.path(V4, "manuscript_v4_draft_r22b_20261104.md"); FJ <- file.path(V4, "R22b_replacements.json")
stopifnot(md5(F21) == "f5e6161244262ca5d70c8a4a89737aec", md5(F22) == "bbb02d2c51881dd1a7c15b18845fe4aa", md5(F22b) == "67770b2661d67e60d429a0d64e60f994", md5(FJ) == "edb9c304398ace19e9169903ea92eaec",
  md5(file.path(V4, "R22b_v13_组装同步_给ClaudeCode的指令_20261104.md")) == "cbcec219c85c9a3ad598459e9efa72d9", md5(file.path(V4, "R22b_v13_修改记录_20261104.md")) == "acba0dc2ee893ec742eb91ccaf00e444",
  md5(file.path(V4, "build_v13.py")) == "39eb6b07a81e6549a6885ca3deb3331f")
X21 <- rd(F21); X <- rd(F22); B <- rd(F22b); J <- jsonlite::fromJSON(FJ, simplifyVector = TRUE)
stopifnot(nrow(J) == 11, identical(names(J), c("id", "old", "new")), identical(J$id, c(sprintf("E%02d", 1:9), "V1", "V2")))
STOP <- character(); nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
# ---------- 1. 11 处替换（在 r22 上独立做） ----------
T0 <- paste(X, collapse = "\n"); T1 <- T0; REP <- data.frame(id = J$id, n_r22 = NA_integer_, n_at = NA_integer_, n_new_after = NA_integer_, stringsAsFactors = FALSE)
for (i in seq_len(nrow(J))) { REP$n_r22[i] <- nocc(T0, J$old[i]); REP$n_at[i] <- nocc(T1, J$old[i])
  if (REP$n_r22[i] != 1 || REP$n_at[i] != 1) { STOP <- c(STOP, sprintf("%s：原文在 r22 中出现 %d 次、做到这一条时出现 %d 次（应各为 1）", J$id[i], REP$n_r22[i], REP$n_at[i])); next }
  T1 <- sub(J$old[i], J$new[i], T1, fixed = TRUE) }
for (i in seq_len(nrow(J))) REP$n_new_after[i] <- nocc(T1, J$new[i])                              # 只记录
if (!length(STOP)) { pos <- vapply(J$old, function(a) regexpr(a, T0, fixed = TRUE)[[1]], 0L); o <- order(pos); st <- pos[o]; en <- st + nchar(J$old[o]) - 1L
  ok_pos <- all(st[-1] > en[-length(en)]); T2 <- substr(T0, 1, st[1] - 1)
  for (j in seq_along(o)) T2 <- paste0(T2, J$new[o[j]], substr(T0, en[j] + 1, if (j < length(o)) st[j + 1] - 1 else nchar(T0)))
  if (!ok_pos || !identical(T2, T1)) STOP <- c(STOP, "按位置拼出的全文与逐条替换的结果不同（或原文的位置有重叠）") }
Y <- strsplit(T1, "\n", fixed = TRUE)[[1]]; if (length(Y) < length(X)) Y <- c(Y, rep("", length(X) - length(Y)))
kwB <- one(startsWith(B, "**Word counts:**")); kwX <- one(startsWith(X, "**Word counts:**"))
cmp_ok <- length(Y) == length(B) && kwB == kwX; dl <- if (length(Y) == length(B)) which(Y != B) else integer()
if (!cmp_ok || !all(dl %in% c(1L, kwB))) STOP <- c(STOP, sprintf("在 r22 上独立替换的结果与 r22b 不同（行数 %d / %d；不同的行：%s）", length(Y), length(B), paste(setdiff(dl, c(1L, kwB)), collapse = "、")))
stopifnot(startsWith(B[1], "> **【Claude 稿件 r22b"), B[2] == "")
# ---------- 2. 字数（计数同 R/U50_text.R、R/U59_text.R） ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))   # drop_ph、cnt、over
W21 <- cnt(X21); W22 <- cnt(X); W <- cnt(B)
if (over(W)) STOP <- c(STOP, sprintf("字数超限（摘要 %d、引言 %d、讨论 %d、正文主体 %d；上限 400、400、1,000、3,950）", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]))
Z <- B; WRX <- "abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+"
oldw <- regmatches(Z[kwB], regexpr(WRX, Z[kwB])); stopifnot(length(oldw) == 1, nocc(Z[kwB], oldw) == 1)
neww <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
NOTE0 <- "[counted by Claude with the method of the assembly script, to be recounted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"
NOTE1 <- "[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"                 # 同 r21 的写法
stopifnot(nocc(Z[kwB], NOTE0) == 1, endsWith(X21[one(startsWith(X21, "**Word counts:**"))], NOTE1))
Z[kwB] <- sub(NOTE0, NOTE1, sub(oldw, neww, Z[kwB], fixed = TRUE), fixed = TRUE)
# ---------- 3. 只记录 ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
NRX <- "[0-9]+(?:[.,][0-9]+)*"
numt <- function(y) { s <- gsub("<sup>[^<]*</sup>", " ", rng(y)); unlist(regmatches(s, gregexpr(NRX, s, perl = TRUE))) }
supt <- function(y) unlist(regmatches(rng(y), gregexpr("<sup>[^<]*</sup>", rng(y))))
tdiff <- function(a, b) { k <- sort(union(a, b)); d <- vapply(k, function(v) sum(b == v) - sum(a == v), 0L); d[d != 0] }
DN22 <- tdiff(numt(X), numt(B)); DS22 <- tdiff(supt(X), supt(B)); DN21 <- tdiff(numt(X21), numt(B)); DS21 <- tdiff(supt(X21), supt(B))
paras <- function(y) { h <- grepl("^#{2,3} ", y); g <- cumsum(h); nm <- c("（标题页）", y[h])[g + 1]
  keep <- !h & nzchar(y) & y != "---" & seq_along(y) > 2; tapply(keep, factor(nm, levels = unique(nm)), sum) }
P21 <- paras(X21); P22 <- paras(X); PB <- paras(B)
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44 <- rbind(c("In a post hoc masking test using exposure data only, ", "compared 5- and 15-minute carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
US21 <- apply(U44, 1, function(r) sent(X21, r[1], r[2])); USB <- apply(U44, 1, function(r) sent(B, r[1], r[2]))
ok_u44 <- identical(US21, USB) && all(vapply(USB, function(s) nocc(paste(B, collapse = "\n"), s) == 1, TRUE))
sup1 <- function(y) { b <- y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]; s <- unlist(regmatches(b, gregexpr("<sup>[^<]+</sup>", b)))
  unique(unlist(lapply(gsub("</?sup>", "", s), function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))))) }
ok_ord <- identical(sup1(B), 1:35)
qual <- vapply(c("## Abstract", "## Introduction"), function(h) { s <- paste(B[one(B == h):length(B)], collapse = " "); f <- regexpr("time without a valid reading", s, fixed = TRUE); grepl("^time without a valid reading under the ((specified )?processing rules|rules used)", substring(s, f)) }, TRUE)
ph <- function(y) unlist(regmatches(y, gregexpr("\\[待[^]]*\\]", y)))
# ---------- 报告 ----------
REPF <- file.path("output_safe", "U60_text.md")
fmtd <- function(d) if (length(d)) paste(sprintf("「%s」%+d", names(d), d), collapse = "，") else "没有"
hdr <- c("# U60：v13 正文（R22b；R/U60_text.R 自动生成）", "", sprintf("生成：%s。r22b MD5 %s；r22 MD5 %s；r21 MD5 %s；替换表 json MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F22b), md5(F22), md5(F21), md5(FJ)), "")
rtab <- c("| id | r22 中原文出现次数 | 做到这一条时原文出现次数 | 替换后新句出现次数 |", "|---|---|---|---|", sprintf("| %s | %d | %d | %d |", REP$id, REP$n_r22, REP$n_at, REP$n_new_after))
pn <- function(P) paste(sprintf("%s %d", sub("^#+ ", "", names(P)), P), collapse = "；")
wl <- c(sprintf("- 在 r22 上独立做 11 处替换（每条原文恰好一次；按位置一次拼出的全文与逐条替换相同），结果与 r22b 逐行相同（第 1 行与字数行，即第 %d 行，除外）：%s", kwB, if (!length(STOP) || !any(grepl("r22b 不同|恰好|位置", STOP))) "是" else "**否**"),
  sprintf("- 字数（组装脚本的计数）：r21 摘要 %d、引言 %d、讨论 %d、正文主体 %d；r22 %d、%d、%d、%d；**r22b / v13 %d、%d、%d、%d**；%s", W21[["abs"]], W21[["intro"]], W21[["disc"]], W21[["body"]], W22[["abs"]], W22[["intro"]], W22[["disc"]], W22[["body"]],
    W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (over(W)) "**超出上限**" else "都不超过上限（400、400、1,000、3,950）"),
  sprintf("- 字数行（第 %d 行）：「%s」→「%s」；说明「%s」→「%s」", kwB, oldw, neww, NOTE0, NOTE1),
  sprintf("- 数字多重集合（摘要至讨论，含 Key Points；上标之外）：r22b 与 r22 的差别 %s，上标 %s；r22b 与 r21 的差别 %s，上标 %s（只记录）", fmtd(DN22), fmtd(DS22), fmtd(DN21), fmtd(DS21)),
  sprintf("- 各节段数：r21：%s", pn(P21)), sprintf("- 各节段数：r22b：%s", pn(PB)), sprintf("- r22b 与 r22 的各节段数相同：%s", if (identical(names(P22), names(PB)) && all(P22 == PB)) "是" else "**否**"),
  sprintf("- U44 三句（方法 Q1 一句，结果 Q1 两句）与 r21 逐字相同、在 r22b 中各恰好一次：%s", if (ok_u44) "是" else "**否**"),
  sprintf("- 正文上标第一次出现的顺序为 1–35：%s", if (ok_ord) "是" else "**否**"),
  sprintf("- 摘要、引言中「time without a valid reading」第一次出现时带限定：%s", paste(sprintf("%s %s", sub("## ", "", names(qual)), ifelse(qual, "是", "**否**")), collapse = "，")),
  sprintf("- 作者占位「[待…]」：r21 %d 处，r22b %d 处", length(ph(X21)), length(ph(B))))
REC <- list(J = J, REP = REP, W21 = W21, W22 = W22, W = W, oldw = oldw, neww = neww, kw = kwB, DN22 = DN22, DN21 = DN21, P21 = P21, PB = PB, U44 = USB, ok_u44 = ok_u44)
saveRDS(REC, file.path(OB, "U60_text_record.rds"))
if (length(STOP)) { writeLines(c(hdr, "**停下，没有写出 v13：**", paste0("- ", STOP), "", rtab, "", wl), REPF, useBytes = TRUE); stop("STOP: ", paste(STOP, collapse = "；")) }
M <- Z[-(1:2)]; F13 <- file.path("manuscript", "manuscript_v13.md"); writeLines(M, F13, useBytes = TRUE); stopifnot(identical(rd(F13), M))
dz <- which(B[-(1:2)] != M); stopifnot(identical(dz, kwB - 2L))                                     # 与 r22b 只差字数行
writeLines(c(hdr, sprintf("manuscript_v13.md MD5 %s（= r22b 去掉第 1–2 行，只改字数行）", md5(F13)), "", rtab, "", wl, "", "写出后读回，与内存中的内容逐行相同；与 r22b（去掉第 1–2 行）只差字数行。"), REPF, useBytes = TRUE)
cat(sprintf("v13 written; words %s; digits vs r22 %s\n", paste(names(W), W, collapse = " "), fmtd(DN22)))
