# ============================================================
# U69（R26 / v17，指令第 1 步；按补充 01 第 2 节改用 r26b 与 v2 替换表）：正文源稿 r26b → manuscript/manuscript_v17.md；记录 → output_safe/U69_text.md、manuscript/_v17_build/U69_text_record.rds
#   由 R/U66_text.R 改写（U66 不改）。输入（MD5 断言，见 R26_MD5.txt、R26_指令_MD5.txt、R26_补充_01_MD5.txt）：r26b（取代 r26）、R26_replacements_v2.json（25 项，取代 v1）、指令、补充 01、修改记录
#   1. 独立核对：在 manuscript_v16.md 全文（各行以换行连接；读入时行尾 CRLF 已去掉）上按 json（25 项）逐条替换，每条 old 在 v16 中、以及做到这一条时都恰好一次；另按位置一次拼出全文，两者相同；
#      结果与 r26b 去掉第 1–2 行后逐行相同。否则停下（不写出 v17）
#   2. v17 正文 = r26b 去掉第 1–2 行；字数行的四个数由组装脚本计数核对（r26b 已写 counted by the assembly script 的数；不同则按计数改写并记录）
#   停下（R26 与补充 01）：替换不是恰好一次或结果与 r26b 不同；正文主体 >3,950、摘要 >400 或讨论 >1,000；正文首次引用顺序不是 1–35；
#     U44 三句（方法 Q1 一句、结果 Q1 两句）、讨论 "The range from H to H + U can err in both directions" 一句、方法中含两处 AI 交叉核对措辞的一句，与 v16 不逐字相同
#   只记录：字数与补充 01 所写（398、383、995、3,888）是否相同；D1、D2 各出现一次；数字多重集合；各节段数；占位
#   运行：Rscript --vanilla R/U69_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
V4 <- file.path("manuscript", "v4_input"); OB <- file.path("manuscript", "_v17_build"); dir.create(OB, showWarnings = FALSE)
F16 <- file.path("manuscript", "manuscript_v16.md"); F26 <- file.path(V4, "manuscript_v4_draft_r26b_20261107.md"); FJ <- file.path(V4, "R26_replacements_v2.json")
stopifnot(md5(F16) == "bef3243b50b5cb85bc4dcd3b83eba9bd", md5(F26) == "391421e1f63082f071ce89cc4463f226", md5(FJ) == "66e2b759fed7ed325fdf6fd39fb8779d",
  md5(file.path(V4, "R26_v17_给ClaudeCode的指令_20261107.md")) == "b945bf58211c7a1a22d4de8302a80592", md5(file.path(V4, "R26_补充_01_20261107.md")) == "28aa010e2d2cc043b854006183d51558",
  md5(file.path(V4, "R26_修改记录_20261107.md")) == "be3822923206391347cb26e143b56d4d", system2("git", c("diff", "--quiet", "ms-draft-v16-pre", "--", "manuscript/manuscript_v16.md")) == 0)
X <- rd(F16); B <- rd(F26); J <- jsonlite::fromJSON(FJ, simplifyVector = TRUE)
stopifnot(nrow(J) == 25, setequal(names(J), c("id", "old", "new")), !anyDuplicated(J$id), all(c("D1", "MD", "DD", "W1", "L1", "L3") %in% J$id), startsWith(B[1], "> **【Claude 稿件 r26b"), B[2] == "")
STOP <- character(); nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
B0 <- B[-(1:2)]
# ---------- 1. 25 处替换（在 v16 上独立做） ----------
T0 <- paste(X, collapse = "\n"); T1 <- T0; REP <- data.frame(id = J$id, n_v16 = NA_integer_, n_at = NA_integer_, n_new_after = NA_integer_, stringsAsFactors = FALSE)
for (i in seq_len(nrow(J))) { REP$n_v16[i] <- nocc(T0, J$old[i]); REP$n_at[i] <- nocc(T1, J$old[i])
  if (REP$n_v16[i] != 1 || REP$n_at[i] != 1) { STOP <- c(STOP, sprintf("%s：原文在 v16 中出现 %d 次、做到这一条时出现 %d 次（应各为 1）", J$id[i], REP$n_v16[i], REP$n_at[i])); next }
  T1 <- sub(J$old[i], J$new[i], T1, fixed = TRUE) }
for (i in seq_len(nrow(J))) REP$n_new_after[i] <- if (nzchar(J$new[i])) nocc(T1, J$new[i]) else NA_integer_
if (!length(STOP)) { pos <- vapply(J$old, function(a) regexpr(a, T0, fixed = TRUE)[[1]], 0L); o <- order(pos); st <- pos[o]; en <- st + nchar(J$old[o]) - 1L
  ok_pos <- all(st[-1] > en[-length(en)]); T2 <- substr(T0, 1, st[1] - 1)
  for (j in seq_along(o)) T2 <- paste0(T2, J$new[o[j]], substr(T0, en[j] + 1, if (j < length(o)) st[j + 1] - 1 else nchar(T0)))
  if (!ok_pos || !identical(T2, T1)) STOP <- c(STOP, "按位置拼出的全文与逐条替换的结果不同（或原文的位置有重叠）") }
Y <- strsplit(T1, "\n", fixed = TRUE)[[1]]; if (length(Y) < length(X)) Y <- c(Y, rep("", length(X) - length(Y)))
dl <- if (length(Y) == length(B0)) which(Y != B0) else -1L
if (length(Y) != length(B0) || length(dl)) STOP <- c(STOP, sprintf("在 v16 上独立替换的结果与 r26b（去掉第 1–2 行）不同（行数 %d / %d；不同的行：%s）", length(Y), length(B0), paste(dl, collapse = "、")))
kwB <- one(startsWith(B0, "**Word counts:**"))
# ---------- 2. 字数（计数同 R/U50_text.R、R/U66_text.R） ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))   # drop_ph、cnt、over
W16 <- cnt(c("", "", X)); W <- cnt(B)                                                          # cnt 的范围以标题行定位，与前缀两行无关
secw <- function(y, h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; words(drop_ph(z[nzchar(z) & !grepl("^#+ |^---$", z)])) }
WMR <- c(meth = secw(B, "## Methods"), res = secw(B, "## Results"))                             # 方法、结果的字数（只记录；补充 01：1,366、1,144）
if (over(W)) STOP <- c(STOP, sprintf("字数超限（摘要 %d、引言 %d、讨论 %d、正文主体 %d；上限 400、400、1,000、3,950）", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]))
okWexp <- all(unlist(W[c("abs", "intro", "disc", "body")]) == c(398, 383, 995, 3888))                                 # 补充 01 第 2 节：398、383、995、3,888（只记录是否相同；超限才停下）
Z <- B0; WRX <- "abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+"
oldw <- regmatches(Z[kwB], regexpr(WRX, Z[kwB])); stopifnot(length(oldw) == 1, nocc(Z[kwB], oldw) == 1)
neww <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
NOTE1 <- "[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"
stopifnot(nocc(Z[kwB], NOTE1) == 1)
Z[kwB] <- sub(oldw, neww, Z[kwB], fixed = TRUE)
# ---------- 3. 引用顺序与逐字不变的句子（停下条件），只记录的项 ----------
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
P16 <- paras(X); PB <- paras(B0)
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44 <- rbind(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
s44a <- apply(U44, 1, function(r) sent(X, r[1], r[2])); s44b <- apply(U44, 1, function(r) sent(B0, r[1], r[2])); ok_u44 <- identical(s44a, s44b)
if (!ok_u44) STOP <- c(STOP, "U44 三句（方法 Q1 一句、结果 Q1 两句）与 v16 不逐字相同")
# 句子：按「. 」后接大写字母或括号切分；取含给定短语的那一句（短语在全文中须恰好出现在一句中）
sents <- function(y) unlist(lapply(y[nzchar(y)], function(p) strsplit(p, "(?<=[.?!])\\s+(?=[A-Z(])", perl = TRUE)[[1]]))
sent_of <- function(y, ph) { s <- sents(y); k <- which(grepl(ph, s, fixed = TRUE)); if (length(k) != 1) NA_character_ else s[k] }
FIX <- c(two_dir = "The range from H to H + U can err in both directions", ai_impl = "AI implementations of the specification, developed without the original code or outputs", ai_cases = "AI-written synthetic cases")
sfa <- vapply(FIX, function(p) sent_of(X, p), ""); sfb <- vapply(FIX, function(p) sent_of(B0, p), "")
# R26 指令第 1 步：讨论中以 two directions 开头的一句整句逐字不变；方法中的两处 AI 交叉核对措辞是短语，逐字不变（在 v16、v17 的方法中各恰好一次）；所在整句随 MD 改写，只记录
#   （「AI-written synthetic cases」在 v17 讨论第 8 段的新句中另出现一次，属于 DD 的新文，不在方法中，不计）
meth <- function(y) { a <- one(y == "## Methods"); b <- one(y == "## Results"); y[a:b] }
nmeth <- function(y, p) nocc(paste(meth(y), collapse = "\n"), p)
ok_fix <- c(two_dir = !is.na(sfa[["two_dir"]]) && !is.na(sfb[["two_dir"]]) && sfa[["two_dir"]] == sfb[["two_dir"]] && startsWith(sfb[["two_dir"]], FIX[["two_dir"]]),
  ai_impl = nmeth(X, FIX[["ai_impl"]]) == 1 && nmeth(B0, FIX[["ai_impl"]]) == 1, ai_cases = nmeth(X, FIX[["ai_cases"]]) == 1 && nmeth(B0, FIX[["ai_cases"]]) == 1)
n_cases_all <- c(v16 = nocc(paste(X, collapse = "\n"), FIX[["ai_cases"]]), v17 = nocc(paste(B0, collapse = "\n"), FIX[["ai_cases"]]))
ai_same_sentence <- identical(sfa[["ai_impl"]], sfb[["ai_impl"]])
if (!all(ok_fix)) STOP <- c(STOP, sprintf("应逐字不变的句子与 v16 不同或找不到：%s", paste(names(FIX)[!ok_fix], collapse = "、")))
D1 <- "Across cohorts, 17%–21% of cases with ≥90% coverage under the engine rules were indeterminate under the specification approximation (post hoc; Supplementary Material S11.9)."
D2 <- "We then compared outputs from the frozen analysis code with expected values derived by an AI tool from written rules for synthetic cases (Supplementary Material S2.8)."
nD <- c(D1 = nocc(paste(B0, collapse = "\n"), D1), D2 = nocc(paste(B0, collapse = "\n"), D2))
kD1 <- one(grepl(D1, B0, fixed = TRUE)); kD2 <- one(grepl(D2, B0, fixed = TRUE))
okD1pos <- grepl(paste0("mostly in cuff-monitored cases. ", D1), B0[kD1], fixed = TRUE)
okD2pos <- grepl(paste0("AI-written synthetic cases"), B0[kD2], fixed = TRUE) && regexpr(D2, B0[kD2], fixed = TRUE) > regexpr("AI-written synthetic cases", B0[kD2], fixed = TRUE)
ph <- function(y) unlist(regmatches(y, gregexpr("\\[待[^]]*\\]", y)))
# ---------- 报告 ----------
REPF <- file.path("output_safe", "U69_text.md")
fmtd <- function(d) if (length(d)) paste(sprintf("「%s」%+d", names(d), d), collapse = "，") else "没有"
hdr <- c("# U69：v17 正文（R26 与补充 01：r26b；R/U69_text.R 自动生成）", "", sprintf("生成：%s。r26b MD5 %s；v16 正文 MD5 %s；替换表 v2 json MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F26), md5(F16), md5(FJ)), "")
rtab <- c("| id | v16 中原文出现次数 | 做到这一条时原文出现次数 | 替换后新文出现次数 |", "|---|---|---|---|", sprintf("| %s | %d | %d | %s |", REP$id, REP$n_v16, REP$n_at, ifelse(is.na(REP$n_new_after), "—（新文为空）", as.character(REP$n_new_after))))
pn <- function(P) paste(sprintf("%s %d", sub("^#+ ", "", names(P)), P), collapse = "；")
wl <- c(sprintf("- 在 v16 上独立做 25 处替换（每条原文恰好一次；按位置一次拼出的全文与逐条替换相同），结果与 r26b（去掉第 1–2 行）逐行相同：%s", if (!length(STOP) || !any(grepl("r26b|恰好|位置", STOP))) "是" else "**否**"),
  sprintf("- 字数（组装脚本的计数）：v16 摘要 %d、引言 %d、讨论 %d、正文主体 %d；**r26b / v17 %d、%d、%d、%d**（方法 %d、结果 %d）；%s；与补充 01 所写（398、383、995、3,888）相同：%s", W16[["abs"]], W16[["intro"]], W16[["disc"]], W16[["body"]],
    W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], WMR[["meth"]], WMR[["res"]], if (over(W)) "**超出上限**" else "都不超过上限（400、400、1,000、3,950）", if (okWexp) "是" else "**否**"),
  sprintf("- 字数行（第 %d 行）：「%s」→「%s」（%s）", kwB, oldw, neww, if (identical(oldw, neww)) "四个数与 r26b 原写的相同" else "**与 r26b 原写的不同**"),
  sprintf("- 正文首次引用顺序为 1–35：%s；参考文献表 %d 篇", if (ok_ord) "是" else "**否**", nref),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 v16 逐字相同：%s", if (ok_u44) "是" else "**否**"),
  sprintf("- 应逐字不变的句子与短语：讨论 two directions 一句与 v16 整句逐字相同：%s；方法中「%s」在 v16、v17 的方法中各恰好一次：%s；「%s」同上：%s（全文 v16 %d 次、v17 %d 次：v17 讨论第 8 段的新句另有一次）", if (ok_fix[["two_dir"]]) "是" else "**否**",
    FIX[["ai_impl"]], if (ok_fix[["ai_impl"]]) "是" else "**否**", FIX[["ai_cases"]], if (ok_fix[["ai_cases"]]) "是" else "**否**", n_cases_all[["v16"]], n_cases_all[["v17"]]),
  sprintf("  - 讨论：%s", sfb[["two_dir"]]),
  sprintf("  - 方法中含两处 AI 交叉核对措辞的一句（只记录；随 MD 整节改写，与 v16 整句相同：%s）：v16「%s」→ v17「%s」", if (ai_same_sentence) "是" else "否", sfa[["ai_impl"]], sfb[["ai_impl"]]),
  sprintf("- D1 出现 %d 次，接在「…mostly in cuff-monitored cases.」之后：%s；D2 出现 %d 次，在 U41 一句（含 AI-written synthetic cases）之后：%s", nD[["D1"]], if (okD1pos) "是" else "**否**", nD[["D2"]], if (okD2pos) "是" else "**否**"),
  sprintf("- 数字多重集合（摘要至讨论，含 Key Points；上标之外）：r26b 与 v16 的差别 %s；上标 %s（只记录）", fmtd(DN), fmtd(DS)),
  sprintf("- 各节段数（只记录）：v16 %s；r26b %s", pn(P16), pn(PB)),
  sprintf("- 作者占位「[待…]」：v16 %d 处，r26b %d 处", length(ph(X)), length(ph(B0))))
REC <- list(J = J, REP = REP, W16 = W16, W = W, WMR = WMR, ai_same_sentence = ai_same_sentence, sfa = sfa, oldw = oldw, neww = neww, kw = kwB, DN = DN, P16 = P16, PB = PB, ok_u44 = ok_u44, ok_ord = ok_ord, FIX = FIX, sfb = sfb, ok_fix = ok_fix, D1 = D1, D2 = D2, nD = nD, s44 = s44b)
saveRDS(REC, file.path(OB, "U69_text_record.rds"))
if (length(STOP)) { writeLines(c(hdr, "**停下，没有写出 v17：**", paste0("- ", STOP), "", rtab, "", wl), REPF, useBytes = TRUE); stop("STOP: ", paste(STOP, collapse = "；")) }
M <- Z; F17 <- file.path("manuscript", "manuscript_v17.md"); writeLines(M, F17, useBytes = TRUE); stopifnot(identical(rd(F17), M))
dz <- which(B0 != M); stopifnot(length(dz) == 0 || identical(dz, kwB))                                # 与 r26b（去掉第 1–2 行）至多只差字数行
writeLines(c(hdr, sprintf("manuscript_v17.md MD5 %s（= r26b 去掉第 1–2 行%s）", md5(F17), if (length(dz)) "，只改字数行" else "；字数行的四个数与组装脚本的计数相同，没有改动"), "", rtab, "", wl, "", "写出后读回，与内存中的内容逐行相同。"), REPF, useBytes = TRUE)
cat(sprintf("v17 written; words %s; digits vs v16 %s\n", paste(names(W), W, collapse = " "), fmtd(DN)))
