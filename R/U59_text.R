# ============================================================
# U59（R21，补充 01 第 1 节）：正文 r20 → manuscript/v4_input/manuscript_v4_draft_r21.md 与 manuscript/manuscript_v12.md；记录 → output_safe/U59_text.md、manuscript/_v12_build/U59_text_record.rds
#   替换：R21_替换表_v2_20261104.json（MD5 5ef07f9a5094cff6037b1c6eff71762d；第 1 版不用）的 20 处，在 r20 全文（各行以换行连接）上逐条做；每条 old 在 r20 中、以及做到这一条时，都必须恰好出现一次，否则停下（不自行改写）
#   第一行的 Claude 说明换成 R21 指令第 1 节第 3 条的一句（不进入 docx）；标题页的字数行按改后的正文重算（同 R/U50_text.R 的计数）
#   停下的条件（不写出 r21）：正文主体 >3,950 或任一部分超限；摘要至讨论（含 Key Points）的数字多重集合与 r20 的差别不是「15」少 1 个、「65」多 1 个；任一节的段数与 r20 不同；U44 三句与 r20 不逐字相同
#   U44 三句：方法 Q1 的遮挡实验一句（In a post hoc masking test …），结果 Q1 第 2 段的两句（In the masking stress test (post hoc), … / Extending carry-forward to 15 minutes, …；即 R/U50_text.R 的 U1、U2）
#   运行：Rscript --vanilla R/U59_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
V4 <- file.path("manuscript", "v4_input"); OB <- file.path("manuscript", "_v12_build"); dir.create(OB, showWarnings = FALSE)
F0 <- file.path(V4, "manuscript_v4_draft_r20.md"); FJ <- file.path(V4, "R21_替换表_v2_20261104.json")
stopifnot(md5(F0) == "da61b40414cf5d5ce497a22e839240bb", md5(FJ) == "5ef07f9a5094cff6037b1c6eff71762d", md5(file.path(V4, "R21_替换表_v2_20261104.md")) == "5c2b48f17dfa5b1be295b3c37743fde9",
  md5(file.path(V4, "R21_外审修订_给ClaudeCode的指令_20261104.md")) == "76e79fb42e68a0f75d65efc644376360", md5(file.path(V4, "R21_补充_01_20261104.md")) == "42456b3168748879b783c1bff7eaae16")
X <- rd(F0); J <- jsonlite::fromJSON(FJ, simplifyVector = TRUE); stopifnot(nrow(J) == 20, identical(names(J), c("id", "old", "new")), !anyDuplicated(J$id))
STOP <- character(); LOG <- character()
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
# ---------- 1. 20 处替换 ----------
T0 <- paste(X, collapse = "\n"); T1 <- T0; REP <- data.frame(id = J$id, n_r20 = NA_integer_, n_at = NA_integer_, n_new_after = NA_integer_, stringsAsFactors = FALSE)
for (i in seq_len(nrow(J))) { REP$n_r20[i] <- nocc(T0, J$old[i]); REP$n_at[i] <- nocc(T1, J$old[i])
  if (REP$n_r20[i] != 1 || REP$n_at[i] != 1) { STOP <- c(STOP, sprintf("%s：原文在 r20 中出现 %d 次、做到这一条时出现 %d 次（应各为 1）", J$id[i], REP$n_r20[i], REP$n_at[i])); next }
  T1 <- sub(J$old[i], J$new[i], T1, fixed = TRUE) }
for (i in seq_len(nrow(J))) REP$n_new_after[i] <- nocc(T1, J$new[i])                              # 只记录：短的新句（如 Q1a）在原稿别处本来就有，次数可以大于 1
# 独立核对：按 20 条原文在 r20 中的位置（互不重叠）一次拼出全文，应与逐条替换的结果相同
if (!length(STOP)) { pos <- vapply(J$old, function(a) regexpr(a, T0, fixed = TRUE)[[1]], 0L); o <- order(pos); st <- pos[o]; en <- st + nchar(J$old[o]) - 1L
  ok_pos <- all(st[-1] > en[-length(en)]); T2 <- substr(T0, 1, st[1] - 1)
  for (j in seq_along(o)) T2 <- paste0(T2, J$new[o[j]], substr(T0, en[j] + 1, if (j < length(o)) st[j + 1] - 1 else nchar(T0)))
  if (!ok_pos || !identical(T2, T1)) STOP <- c(STOP, "按位置拼出的全文与逐条替换的结果不同（或原文的位置有重叠）") }
Y <- strsplit(T1, "\n", fixed = TRUE)[[1]]; if (endsWith(T1, "\n")) Y <- c(Y, "")
stopifnot(length(Y) == length(X))                                                                    # 替换前后换行数相同（A2、Q2a 的原文与新句含同样多的换行）
# ---------- 2. 第一行 ----------
L1 <- "> **【Claude 参考全文 r21，2026-11-04，在 r20 基础上按 ChatGPT 第十七轮意见修订；改动见 R21_替换表_20261104.md】**"
stopifnot(startsWith(X[1], "> **【Claude 参考全文 r18，"), Y[1] == X[1], X[2] == ""); Y[1] <- L1
# ---------- 3. 字数（计数同 R/U50_text.R） ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))   # drop_ph、cnt、over
W0 <- cnt(X); W <- cnt(Y)
if (over(W)) STOP <- c(STOP, sprintf("字数超限（摘要 %d、引言 %d、讨论 %d、正文主体 %d；上限 400、400、1,000、3,950）", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]))
kw <- one(grepl("^\\*\\*Word counts:\\*\\*", Y)); WRX <- "abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+"
oldw <- regmatches(Y[kw], regexpr(WRX, Y[kw])); stopifnot(length(oldw) == 1, nocc(Y[kw], oldw) == 1)
neww <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
Y[kw] <- sub(oldw, neww, Y[kw], fixed = TRUE)
# ---------- 4. 数字的多重集合（摘要至讨论，含 Key Points；上标另计） ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
NRX <- "[0-9]+(?:[.,][0-9]+)*"
numt <- function(y) { s <- gsub("<sup>[^<]*</sup>", " ", rng(y)); unlist(regmatches(s, gregexpr(NRX, s, perl = TRUE))) }
supt <- function(y) unlist(regmatches(rng(y), gregexpr("<sup>[^<]*</sup>", rng(y))))
tdiff <- function(a, b) { k <- sort(union(a, b)); d <- vapply(k, function(v) sum(b == v) - sum(a == v), 0L); d[d != 0] }
DN <- tdiff(numt(X), numt(Y)); DS <- tdiff(supt(X), supt(Y))
ok_num <- identical(sort(names(DN)), c("15", "65")) && DN[["15"]] == -1L && DN[["65"]] == 1L && !length(DS)
if (!ok_num) STOP <- c(STOP, sprintf("数字多重集合的差别不是「15」−1、「65」+1：%s；上标：%s", paste(sprintf("%s %+d", names(DN), DN), collapse = "，"), if (length(DS)) paste(sprintf("%s %+d", names(DS), DS), collapse = "，") else "相同"))
# ---------- 5. 各节段数 ----------
paras <- function(y) { h <- grepl("^#{2,3} ", y); g <- cumsum(h); nm <- c("（标题页）", y[h])[g + 1]
  keep <- !h & nzchar(y) & y != "---" & seq_along(y) > 2; tapply(keep, factor(nm, levels = unique(nm)), sum) }   # 第 1–2 行（Claude 说明与空行）不算
P0 <- paras(X); P1 <- paras(Y); ok_par <- identical(names(P0), names(P1)) && all(P0 == P1)
if (!ok_par) STOP <- c(STOP, sprintf("段数与 r20 不同：%s", paste(names(P0)[P0 != P1], collapse = "、")))
# ---------- 6. U44 三句 ----------
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44 <- rbind(c("In a post hoc masking test using exposure data only, ", "compared 5- and 15-minute carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
US0 <- apply(U44, 1, function(r) sent(X, r[1], r[2])); US1 <- apply(U44, 1, function(r) sent(Y, r[1], r[2]))
ok_u44 <- identical(US0, US1) && all(vapply(US1, function(s) nocc(paste(Y, collapse = "\n"), s) == 1, TRUE))
if (!ok_u44) STOP <- c(STOP, "U44 三句与 r20 不逐字相同")
# ---------- 7. 逐行：不同的行只有第 1 行、字数行与含新句的行 ----------
dl <- which(X != Y); newparts <- unlist(strsplit(J$new, "\n", fixed = TRUE)); newparts <- newparts[nzchar(newparts)]
inrep <- vapply(dl, function(i) any(vapply(newparts, function(p) grepl(p, Y[i], fixed = TRUE), TRUE)), TRUE)
ok_ln <- all(dl == 1 | dl == kw | inrep)
if (!ok_ln) STOP <- c(STOP, sprintf("有不属于替换的行不同：第 %s 行", paste(dl[!(dl == 1 | dl == kw | inrep)], collapse = "、")))
# ---------- 8. 其他记录（不作停下条件） ----------
ph <- function(y) unlist(regmatches(y, gregexpr("\\[待[^]]*\\]", y)))
sup1 <- function(y) { b <- y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]; s <- unlist(regmatches(b, gregexpr("<sup>[^<]+</sup>", b)))
  unique(unlist(lapply(gsub("</?sup>", "", s), function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))))) }
ok_ord <- identical(sup1(Y), 1:35)
qual <- vapply(c("## Abstract", "## Introduction"), function(h) { p <- Y[one(Y == h):length(Y)]; s <- paste(p, collapse = " "); f <- regexpr("time without a valid reading", s, fixed = TRUE); grepl("^time without a valid reading under the ((specified )?processing rules|rules used)", substring(s, f)) }, TRUE)
# ---------- 报告 ----------
REPF <- file.path("output_safe", "U59_text.md")
hdr <- c("# U59：正文 r20 → r21（R21 与补充 01；R/U59_text.R 自动生成）", "", sprintf("生成：%s。r20 MD5 %s；替换表第 2 版 json MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F0), md5(FJ)), "")
rtab <- c("| id | r20 中原文出现次数 | 做到这一条时原文出现次数 | 替换后新句出现次数 | 原文字符数 | 新句字符数 |", "|---|---|---|---|---|---|",
  sprintf("| %s | %d | %d | %d | %d | %d |", REP$id, REP$n_r20, REP$n_at, REP$n_new_after, nchar(J$old), nchar(J$new)))
wl <- c(sprintf("- 字数（r20）：摘要 %d、引言 %d、讨论 %d、正文主体 %d", W0[["abs"]], W0[["intro"]], W0[["disc"]], W0[["body"]]),
  sprintf("- 字数（r21）：摘要 %d、引言 %d、讨论 %d、正文主体 %d；%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (over(W)) "**超出上限**" else "都不超过上限（400、400、1,000、3,950）"),
  sprintf("- 字数行：「%s」→「%s」", oldw, neww),
  sprintf("- 数字多重集合（摘要至讨论，含 Key Points；上标之外）与 r20 的差别：%s；上标的多重集合：%s；符合预期（「15」−1、「65」+1）：%s",
    if (length(DN)) paste(sprintf("「%s」%+d", names(DN), DN), collapse = "，") else "没有", if (length(DS)) "**不同**" else "相同", if (ok_num) "是" else "**否**"),
  sprintf("- 各节段数与 r20 相同（%d 节）：%s；结果 Q1 %d 段、Q2 %d 段，讨论 %d 段", length(P1), if (ok_par) "是" else "**否**", P1[["### Q1: is the indicator measured consistently?"]], P1[["### Q2: do reclassified patients differ in outcome risk?"]], P1[["## Discussion"]]),
  sprintf("- U44 三句（方法 Q1 一句，结果 Q1 第 2 段两句）与 r20 逐字相同、在 r21 中各恰好一次：%s", if (ok_u44) "是" else "**否**"),
  sprintf("- r20 与 r21 不同的行 %d 行：第 1 行、字数行（第 %d 行）与含新句的行（%s）；没有其他行不同：%s", length(dl), kw, paste(setdiff(dl, c(1, kw)), collapse = "、"), if (ok_ln) "是" else "**否**"),
  "- 20 条原文在 r20 中的位置互不重叠；按位置一次拼出的全文与逐条替换的结果相同（断言）。新句出现次数大于 1 的（只记录）：", sprintf("  - %s：%d 次（新句是短语，原稿别处本来就有）", REP$id[REP$n_new_after > 1], REP$n_new_after[REP$n_new_after > 1]),
  sprintf("- 正文上标第一次出现的顺序为 1–35：%s", if (ok_ord) "是" else "**否**"),
  sprintf("- 摘要、引言中「time without a valid reading」第一次出现时带限定：%s", paste(sprintf("%s %s", sub("## ", "", names(qual)), ifelse(qual, "是", "**否**")), collapse = "，")),
  sprintf("- 作者占位「[待…]」：r20 %d 处，r21 %d 处（AI 声明一条按替换表改写；只记录，不作停下条件）", length(ph(X)), length(ph(Y))))
REC <- list(J = J, REP = REP, W0 = W0, W = W, oldw = oldw, neww = neww, kw = kw, DN = DN, DS = DS, P0 = P0, P1 = P1, U44 = US1, dl = dl, L1 = L1)
saveRDS(REC, file.path(OB, "U59_text_record.rds"))
if (length(STOP)) { FC <- file.path(V4, "R21_候选正文_未定稿_停下_20261104.md"); writeLines(Y, FC, useBytes = TRUE); stopifnot(identical(rd(FC), Y))
  writeLines(c(hdr, "**停下，没有写出 r21：**", paste0("- ", STOP), "", sprintf("候选稿另存为 `%s`（MD5 %s；不是 r21），供作者决定。", FC, md5(FC)), "", rtab, "", wl), REPF, useBytes = TRUE)
  stop("STOP: ", paste(STOP, collapse = "；")) }
F1 <- file.path(V4, "manuscript_v4_draft_r21.md"); writeLines(Y, F1, useBytes = TRUE); stopifnot(identical(rd(F1), Y))
stopifnot(identical(X[-(1:2)], rd(file.path("manuscript", "manuscript_v11b.md"))))                 # v11b = r20 去掉第 1–2 行
M <- Y[-(1:2)]; F2 <- file.path("manuscript", "manuscript_v12.md"); writeLines(M, F2, useBytes = TRUE); stopifnot(identical(rd(F2), M))
writeLines(c(hdr, sprintf("r21 MD5 %s；manuscript_v12.md MD5 %s（= r21 去掉第 1–2 行，同 v11b 与 r20 的关系）", md5(F1), md5(F2)), "", rtab, "", wl, "", "写出后读回，与内存中的内容逐行相同。"), REPF, useBytes = TRUE)
cat(sprintf("r21 written; words %s; digits %s; diff lines %d\n", paste(names(W), W, collapse = " "), paste(sprintf("%s%+d", names(DN), DN), collapse = ","), length(dl)))
