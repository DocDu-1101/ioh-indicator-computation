# ============================================================
# U60（R22b）：r22 → r22b → v13、补充材料 v12 → v13、在线档案 v12 → v13 的逐行核对 → output_safe/U60_v8h_check.md
#   1. 正文：从 r22 出发，独立地（不用 R/U60_text.R 的记录）按 R22b_replacements.json 做 11 处替换，与 r22b 逐行相同（第 1 行与字数行除外）；
#      manuscript_v13.md = r22b 去掉第 1–2 行，只有字数行不同，且字数行的四个数与 R/U60_text.R 的计数相同；U44 三句与 r21 逐字相同
#   2. 补充材料：同 R/U59_v8h_check.R——v12 中不再逐字出现的行，都含有 R/U60_supplement.R 记录的原文，或在导读中；v13 中新出现的行，都含有记录的新文、是 S2.2 表末的行，或在导读中；
#      S1 只有 1 行不同（说明，draft v12 → draft v13）；「rather than not flagged」「hand-calculated」在 v13 中 0 处
#   3. 在线档案：v13 与 v12 相比只多出 A14 及其两行目录行（R22b 补充 01 第 4 步；原为「逐字节相同」）
#   运行：Rscript --vanilla R/U60_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; V4 <- file.path(MS, "v4_input")
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
F21 <- file.path(V4, "manuscript_v4_draft_r21.md"); F22 <- file.path(V4, "manuscript_v4_draft_r22_rewrite_candidate_20261104.md"); F22b <- file.path(V4, "manuscript_v4_draft_r22b_20261104.md"); FJ <- file.path(V4, "R22b_replacements.json")
stopifnot(md5(F21) == "f5e6161244262ca5d70c8a4a89737aec", md5(F22) == "bbb02d2c51881dd1a7c15b18845fe4aa", md5(F22b) == "67770b2661d67e60d429a0d64e60f994", md5(FJ) == "edb9c304398ace19e9169903ea92eaec")
X <- rd(F22); B <- rd(F22b); M13 <- rd(file.path(MS, "manuscript_v13.md")); J <- jsonlite::fromJSON(FJ); T <- paste(X, collapse = "\n")
once <- vapply(J$old, function(a) nocc(T, a) == 1, TRUE)
for (i in seq_len(nrow(J))) { p <- regexpr(J$old[i], T, fixed = TRUE)[[1]]; T <- paste0(substr(T, 1, p - 1), J$new[i], substr(T, p + nchar(J$old[i]), nchar(T))) }
Z <- strsplit(T, "\n", fixed = TRUE)[[1]]; if (length(Z) < length(X)) Z <- c(Z, rep("", length(X) - length(Z)))
kw <- which(startsWith(B, "**Word counts:**")); stopifnot(length(kw) == 1)
dl <- if (length(Z) == length(B)) which(Z != B) else -1L; okR <- all(once) && length(Z) == length(B) && all(dl %in% c(1L, kw))
d13 <- if (length(M13) == length(B) - 2L) which(B[-(1:2)] != M13) else -1L
TR <- readRDS(file.path(MS, "_v13_build", "U60_text_record.rds")); W <- TR$W
okW <- identical(d13, kw - 2L) && grepl(sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ",")), M13[kw - 2L], fixed = TRUE) &&
  grepl("[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]", M13[kw - 2L], fixed = TRUE)
sent <- function(y, a, b) { s <- y[grepl(a, y, fixed = TRUE)]; stopifnot(length(s) == 1); t <- substring(s, regexpr(a, s, fixed = TRUE)); substr(t, 1, regexpr(b, t, fixed = TRUE) + nchar(b) - 1) }
U44 <- list(c("In a post hoc masking test using exposure data only, ", "compared 5- and 15-minute carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
X21 <- rd(F21); okU <- all(vapply(U44, function(u) identical(sent(X21, u[1], u[2]), sent(M13, u[1], u[2])), TRUE))
# 2. 补充材料
REC <- readRDS(file.path(MS, "_v13_build", "U60_supp_record.rds"))
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
C0 <- rd(file.path(MS, "supplement_v12.md")); C1 <- rd(file.path(MS, "supplement_v13.md"))
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !vapply(C0[gone], hit, TRUE, keys = REC$LOG$old)]
badN <- new[!(new %in% g1) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = REC$LOG$new)]
s1 <- function(x) { a <- which(grepl("^## S1[.] ", x)); b <- which(grepl("^## S2[.] ", x)); x[a:(b - 1)] }
S0 <- s1(C0); S1 <- s1(C1); dS <- which(S0 != S1)
okS1 <- length(S0) == length(S1) && length(dS) == 1 && identical(sub("draft v13 and to sections", "draft v12 and to sections", S1[dS], fixed = TRUE), S0[dS])
nr <- c(main = sum(nocc(M13, "rather than not flagged")), supp = sum(nocc(C1, "rather than not flagged")), arc = sum(nocc(rd(file.path(MS, "online_archive_v13.md")), "rather than not flagged")), hand = sum(nocc(C1, "hand-calculated")))
# 3. 在线档案（R22b 补充 01 第 4 步：由「与 v12 逐字节相同」改为「只多出 A14 及其目录行」）：v13 去掉 R/U60_archive.R 记录的新增行后与 v12 逐行相同，新增的非空行恰好是两行目录行与 A14
AR <- readRDS(file.path(MS, "_v13_build", "U60_archive_record.rds")); A12 <- rd(file.path(MS, "online_archive_v12.md")); A13 <- rd(file.path(MS, "online_archive_v13.md"))
a14 <- which(A13 == "## A14. Record of AI tool use")
okA <- length(a14) == 1 && identical(A13[-AR$new], A12) && identical(A13[AR$new][nzchar(A13[AR$new])], c(AR$L1, AR$L2, AR$A14[nzchar(AR$A14)])) && identical(A13[a14:length(A13)], AR$A14)
dA <- sprintf("新增 %d 行（目录行：第 %s 行；A14：第 %d–%d 行；其余为分隔的空行）", length(AR$new), paste(which(A13 %in% c(AR$L1, AR$L2)), collapse = "、"), a14, length(A13))
ok <- okR && okW && okU && okS1 && okA && !length(badG) && !length(badN) && all(nr == 0)
writeLines(c("# V8h（r22 → r22b → v13；v12 → v13）：逐行核对（R/U60_v8h_check.R 自动生成）", "", sprintf("生成：%s。r22b MD5 %s；v13：manuscript_v13.md（MD5 %s）、supplement_v13.md（MD5 %s）、online_archive_v13.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F22b), md5(file.path(MS, "manuscript_v13.md")), md5(file.path(MS, "supplement_v13.md")), md5(file.path(MS, "online_archive_v13.md"))), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 正文：11 条原文在 r22 中各恰好一次：%s；从 r22 独立做 11 处替换，与 r22b 逐行相同（第 1 行、字数行除外）：%s", if (all(once)) "是" else "**否**", if (okR) "是" else "**否**"),
  sprintf("- manuscript_v13.md = r22b 去掉第 1–2 行，只有字数行不同，字数行的四个数为组装脚本的计数（%d、%d、%d、%d）：%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (okW) "是" else "**否**"),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 r21 逐字相同：%s", if (okU) "是" else "**否**"),
  sprintf("- 补充材料 S1：只有 %d 行不同（说明，draft v12 → draft v13）：%s", length(dS), if (okS1) "是" else "**否**"),
  sprintf("- 补充材料：v12 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v13 中新出现的行 %d 行（导读中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于三者 %d 行）",
    length(gone), sum(gone %in% g0), sum(!(gone %in% g0)) - length(badG), length(badG), length(new), sum(new %in% g1), sum(C1[new] %in% REC$ROWS & !(new %in% g1)), sum(!(new %in% g1) & !(C1[new] %in% REC$ROWS)) - length(badN), length(badN)),
  sprintf("- 「rather than not flagged」：正文 %d 处、补充材料 %d 处、在线档案 %d 处；补充材料中「hand-calculated」%d 处（都应为 0）", nr[["main"]], nr[["supp"]], nr[["arc"]], nr[["hand"]]),
  sprintf("- 在线档案：v13 与 v12 相比只多出 A14 及其两行目录行（v12 的每一行原样保留、顺序不变）：%s；%s", if (okA) "是" else "**否**", dA)), file.path("output_safe", "U60_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(r22->r22b->v13, v12->v13) %s; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(gone), length(badG), length(new), length(badN)))
