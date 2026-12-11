# ============================================================
# U64（R24）：r23b → r24 → v15、补充材料 v14 → v15、在线档案 v14 → v15、deviations.md 的逐行核对 → output_safe/U64_v8h_check.md（由 R/U62_v8h_check.R 改写）
#   0. 底稿：r23b 去掉第 1–2 行，除字数行外与 manuscript_v14b.md 逐行相同（独立于 R/U64_text.R 再核一次）
#   1. 正文：从 r23b 出发，独立地（不用 R/U64_text.R 的记录）按 R24_replacements.json 做 21 处替换，与 r24 逐行相同（第 1 行除外）；
#      manuscript_v15.md = r24 去掉第 1–2 行，只有字数行不同，且字数行的四个数与 R/U64_text.R 的计数相同；U44 三句与 v14b 逐字相同
#   2. 补充材料：v14 中不再逐字出现的行，都含有 R/U64_supplement.R 记录的原文，或在导读中；v15 中新出现的行，都含有记录的新文、是 S2.2 表末的行，或在导读中；
#      S1 只有 1 行不同（说明，draft v14 → draft v15）；以「*Note.* 」开头的段仍是 10 处；「rather than not flagged」「hand-calculated」0 处
#   3. 在线档案：v15 与 v14 相比只有两处差异：A14 整节（第 4 版，独立读入原文比对）、编号说明一行（目录行，draft v14 → v15）
#   4. deviations.md：与 tag ms-draft-v14b-pre 相同（R24 没有改偏离记录）
#   运行：Rscript --vanilla R/U64_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; V4 <- file.path(MS, "v4_input")
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
F23b <- file.path(V4, "manuscript_v4_draft_r23b_20261105.md"); F24 <- file.path(V4, "manuscript_v4_draft_r24_20261105.md"); FJ <- file.path(V4, "R24_replacements.json")
FA <- file.path(V4, "R24_A14_Record_of_AI_tool_use_v4_20261105.md")
stopifnot(md5(F23b) == "22f98ef115ddd189287dff52af7d4e20", md5(F24) == "99a1fff8aa21ac6e7a57ad24c36e8762", md5(FJ) == "0e5ef140f5c29a62c3a08b38eb24c11c", md5(FA) == "4327a8fa5813486c9edf1062100d10da")
X <- rd(F23b); B <- rd(F24); M15 <- rd(file.path(MS, "manuscript_v15.md")); V14b <- rd(file.path(MS, "manuscript_v14b.md")); J <- jsonlite::fromJSON(FJ); T <- paste(X, collapse = "\n")
# 0. 底稿
X0 <- X[-(1:2)]; kw0 <- which(startsWith(X0, "**Word counts:**")); ok0 <- length(kw0) == 1 && length(X0) == length(V14b) && identical(which(X0 != V14b), kw0)
# 1. 正文
once <- vapply(J$old, function(a) nocc(T, a) == 1, TRUE)
for (i in seq_len(nrow(J))) { p <- regexpr(J$old[i], T, fixed = TRUE)[[1]]; T <- paste0(substr(T, 1, p - 1), J$new[i], substr(T, p + nchar(J$old[i]), nchar(T))) }
Z <- strsplit(T, "\n", fixed = TRUE)[[1]]; if (length(Z) < length(X)) Z <- c(Z, rep("", length(X) - length(Z)))
kw <- which(startsWith(B, "**Word counts:**")); stopifnot(length(kw) == 1)
dl <- if (length(Z) == length(B)) which(Z != B) else -1L; okR <- all(once) && length(Z) == length(B) && all(dl == 1L)
d15 <- if (length(M15) == length(B) - 2L) which(B[-(1:2)] != M15) else -1L
TR <- readRDS(file.path(MS, "_v15_build", "U64_text_record.rds")); W <- TR$W
okW <- identical(d15, kw - 2L) && grepl(sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ",")), M15[kw - 2L], fixed = TRUE) &&
  grepl("[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]", M15[kw - 2L], fixed = TRUE) && W[["abs"]] <= 400 && W[["body"]] <= 3950
sent <- function(y, a, b) { s <- y[grepl(a, y, fixed = TRUE)]; stopifnot(length(s) == 1); t <- substring(s, regexpr(a, s, fixed = TRUE)); substr(t, 1, regexpr(b, t, fixed = TRUE) + nchar(b) - 1) }
U44 <- list(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
okU <- all(vapply(U44, function(u) identical(sent(V14b, u[1], u[2]), sent(M15, u[1], u[2])), TRUE))
# 2. 补充材料
REC <- readRDS(file.path(MS, "_v15_build", "U64_supp_record.rds"))
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
C0 <- rd(file.path(MS, "supplement_v14.md")); C1 <- rd(file.path(MS, "supplement_v15.md"))
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v14b-pre", "--", "manuscript/supplement_v14.md", "manuscript/online_archive_v14.md", "deviations.md")) == 0)
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !vapply(C0[gone], hit, TRUE, keys = REC$LOG$old)]
badN <- new[!(new %in% g1) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = REC$LOG$new)]
s1 <- function(x) { a <- which(grepl("^## S1[.] ", x)); b <- which(grepl("^## S2[.] ", x)); x[a:(b - 1)] }
S0 <- s1(C0); S1 <- s1(C1); dS <- which(S0 != S1)
okS1 <- length(S0) == length(S1) && length(dS) == 1 && identical(sub("draft v15 and to sections", "draft v14 and to sections", S1[dS], fixed = TRUE), S0[dS])
nn <- c(new = sum(startsWith(C1, "*Note.* ")), old = sum(nocc(C1, "[Note added in draft")))
okN <- nn[["new"]] == 10 && nn[["old"]] == 0
nr <- c(main = sum(nocc(M15, "rather than not flagged")), supp = sum(nocc(C1, "rather than not flagged")), arc = sum(nocc(rd(file.path(MS, "online_archive_v15.md")), "rather than not flagged")), hand = sum(nocc(C1, "hand-calculated")))
# 3. 在线档案：独立读入 A14 第 4 版，逐行比对
A14o <- rd(file.path(MS, "online_archive_v14.md")); A15 <- rd(file.path(MS, "online_archive_v15.md")); S <- rd(FA)
k <- which(S == "---"); stopifnot(length(k) == 1); N14 <- S[(k + 1):length(S)]; N14 <- N14[min(which(nzchar(N14))):max(which(nzchar(N14)))]
h14 <- which(A14o == "## A14. Record of AI tool use"); h15 <- which(A15 == "## A14. Record of AI tool use")
L2o <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v14."
L2n <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v15."
okA <- FALSE; dA <- "定位失败"
if (length(h14) == 1 && length(h15) == 1 && h14 == h15) {
  pre <- seq_len(h14 - 1); dp <- which(A15[pre] != A14o[pre]); kn <- which(A14o == L2o)
  okA <- length(kn) == 1 && identical(dp, kn) && A15[kn] == L2n && identical(A15[h15:length(A15)], N14)
  dA <- sprintf("A14 之前只差第 %s 行（编号说明）；A14（第 %d–%d 行）与第 4 版分隔线以下逐行相同", paste(dp, collapse = "、"), h15, length(A15))
}
# 4. deviations.md
T0 <- tempfile(fileext = ".md"); stopifnot(system2("git", c("show", "ms-draft-v14b-pre:deviations.md"), stdout = T0) == 0); okD <- identical(rd(T0), rd("deviations.md"))
ok <- ok0 && okR && okW && okU && okS1 && okN && okA && okD && !length(badG) && !length(badN) && all(nr == 0)
yn <- function(b) if (b) "是" else "**否**"
writeLines(c("# V8h（r23b → r24 → v15；v14 → v15）：逐行核对（R/U64_v8h_check.R 自动生成）", "", sprintf("生成：%s。r24 MD5 %s；v15：manuscript_v15.md（MD5 %s）、supplement_v15.md（MD5 %s）、online_archive_v15.md（MD5 %s）；deviations.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F24), md5(file.path(MS, "manuscript_v15.md")), md5(file.path(MS, "supplement_v15.md")), md5(file.path(MS, "online_archive_v15.md")), md5("deviations.md")), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 底稿 r23b（去掉第 1–2 行）除字数行外与 manuscript_v14b.md 逐行相同：%s", yn(ok0)),
  sprintf("- 正文：21 条原文在 r23b 中各恰好一次：%s；从 r23b 独立做 21 处替换，与 r24 逐行相同（第 1 行除外）：%s", yn(all(once)), yn(okR)),
  sprintf("- manuscript_v15.md = r24 去掉第 1–2 行，只有字数行不同，字数行的四个数为组装脚本的计数（%d、%d、%d、%d），不超过上限：%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], yn(okW)),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 v14b 逐字相同：%s", yn(okU)),
  sprintf("- 补充材料 S1：只有 %d 行不同（说明，draft v14 → draft v15）：%s", length(dS), yn(okS1)),
  sprintf("- 补充材料的注：以「*Note.* 」开头的段 %d 处，「[Note added in draft」%d 处：%s", nn[["new"]], nn[["old"]], yn(okN)),
  sprintf("- 补充材料：v14 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v15 中新出现的行 %d 行（导读中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于三者 %d 行）",
    length(gone), sum(gone %in% g0), sum(!(gone %in% g0)) - length(badG), length(badG), length(new), sum(new %in% g1), sum(C1[new] %in% REC$ROWS & !(new %in% g1)), sum(!(new %in% g1) & !(C1[new] %in% REC$ROWS)) - length(badN), length(badN)),
  sprintf("- 「rather than not flagged」：正文 %d 处、补充材料 %d 处、在线档案 %d 处；补充材料中「hand-calculated」%d 处（都应为 0）", nr[["main"]], nr[["supp"]], nr[["arc"]], nr[["hand"]]),
  sprintf("- 在线档案：v15 与 v14 相比只有 A14 与编号说明（目录行）两处差异：%s；%s", yn(okA), dA),
  sprintf("- deviations.md：与 tag ms-draft-v14b-pre 相同：%s", yn(okD))), file.path("output_safe", "U64_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(r23b->r24->v15, v14->v15) %s; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(gone), length(badG), length(new), length(badN)))
