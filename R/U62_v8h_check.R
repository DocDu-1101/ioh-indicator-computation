# ============================================================
# U62（R23）：r22b → r23 → v14、补充材料 v13 → v14、在线档案 v13 → v14、deviations.md 的逐行核对 → output_safe/U62_v8h_check.md
#   1. 正文：从 r22b 出发，独立地（不用 R/U62_text.R 的记录）按 R23_replacements.json 做 30 处替换，与 r23 逐行相同（第 1 行除外）；
#      manuscript_v14.md = r23 去掉第 1–2 行，只有字数行不同，且字数行的四个数与 R/U62_text.R 的计数相同；
#      U44：结果 Q1 两句与 r21 逐字相同；方法 Q1 一句与 r21 只差 "masking test" → "masking stress test" 与 "carry-forward" 前加 "arterial-only"（R23 第 5 步记入偏离记录）
#   2. 补充材料：同 R/U60_v8h_check.R——v13 中不再逐字出现的行，都含有 R/U62_supplement.R 记录的原文，或在导读中；v14 中新出现的行，都含有记录的新文、是 S2.2 表末的行，或在导读中；
#      S1 只有 1 行不同（说明，draft v13 → draft v14）；「[Note added in draft」0 处、以「*Note.* 」开头的段 10 处；「rather than not flagged」「hand-calculated」0 处
#   3. 在线档案：v14 与 v13 相比只有三处差异：A14 整节（第 3 版，独立读入原文比对）、A2 的 U44 一行（加第 5 步的英文一句）、编号说明一行（目录行，draft v13 → v14）
#   4. deviations.md：与 tag ms-draft-v13-pre 相比只有 U44 一行不同，即加了第 5 步的中文一句
#   运行：Rscript --vanilla R/U62_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; V4 <- file.path(MS, "v4_input")
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
F21 <- file.path(V4, "manuscript_v4_draft_r21.md"); F22b <- file.path(V4, "manuscript_v4_draft_r22b_20261104.md"); F23 <- file.path(V4, "manuscript_v4_draft_r23_20261104.md"); FJ <- file.path(V4, "R23_replacements.json")
FA <- file.path(V4, "R23_A14_Record_of_AI_tool_use_v3_20261104.md")
stopifnot(md5(F21) == "f5e6161244262ca5d70c8a4a89737aec", md5(F22b) == "67770b2661d67e60d429a0d64e60f994", md5(F23) == "6b68674f1930e44adc35d9974c1b10a1", md5(FJ) == "60f10eb2b7fba37e84794d9564a7d1c0",
  md5(FA) == "b00f38d84e6a3f30f27aee025218d0cd")
X <- rd(F22b); B <- rd(F23); M14 <- rd(file.path(MS, "manuscript_v14.md")); J <- jsonlite::fromJSON(FJ); T <- paste(X, collapse = "\n")
once <- vapply(J$old, function(a) nocc(T, a) == 1, TRUE)
for (i in seq_len(nrow(J))) { p <- regexpr(J$old[i], T, fixed = TRUE)[[1]]; T <- paste0(substr(T, 1, p - 1), J$new[i], substr(T, p + nchar(J$old[i]), nchar(T))) }
Z <- strsplit(T, "\n", fixed = TRUE)[[1]]; if (length(Z) < length(X)) Z <- c(Z, rep("", length(X) - length(Z)))
kw <- which(startsWith(B, "**Word counts:**")); stopifnot(length(kw) == 1)
dl <- if (length(Z) == length(B)) which(Z != B) else -1L; okR <- all(once) && length(Z) == length(B) && all(dl == 1L)
d14 <- if (length(M14) == length(B) - 2L) which(B[-(1:2)] != M14) else -1L
TR <- readRDS(file.path(MS, "_v14_build", "U62_text_record.rds")); W <- TR$W
okW <- identical(d14, kw - 2L) && grepl(sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ",")), M14[kw - 2L], fixed = TRUE) &&
  grepl("[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]", M14[kw - 2L], fixed = TRUE) && W[["abs"]] <= 400 && W[["body"]] <= 3950
sent <- function(y, a, b) { s <- y[grepl(a, y, fixed = TRUE)]; stopifnot(length(s) == 1); t <- substring(s, regexpr(a, s, fixed = TRUE)); substr(t, 1, regexpr(b, t, fixed = TRUE) + nchar(b) - 1) }
X21 <- rd(F21)
U44R <- list(c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
okU <- all(vapply(U44R, function(u) identical(sent(X21, u[1], u[2]), sent(M14, u[1], u[2])), TRUE))
m21 <- sent(X21, "In a post hoc masking test using exposure data only, ", "compared 5- and 15-minute carry-forward.")
m14 <- sent(M14, "In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward.")
okUm <- identical(sub("compared 5- and 15-minute carry-forward.", "compared 5- and 15-minute arterial-only carry-forward.", sub("In a post hoc masking test", "In a post hoc masking stress test", m21, fixed = TRUE), fixed = TRUE), m14)
# 2. 补充材料
REC <- readRDS(file.path(MS, "_v14_build", "U62_supp_record.rds"))
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
C0 <- rd(file.path(MS, "supplement_v13.md")); C1 <- rd(file.path(MS, "supplement_v14.md"))
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v13-pre", "--", "manuscript/supplement_v13.md", "manuscript/online_archive_v13.md")) == 0)
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !vapply(C0[gone], hit, TRUE, keys = REC$LOG$old)]
badN <- new[!(new %in% g1) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = REC$LOG$new)]
s1 <- function(x) { a <- which(grepl("^## S1[.] ", x)); b <- which(grepl("^## S2[.] ", x)); x[a:(b - 1)] }
S0 <- s1(C0); S1 <- s1(C1); dS <- which(S0 != S1)
okS1 <- length(S0) == length(S1) && length(dS) == 1 && identical(sub("draft v14 and to sections", "draft v13 and to sections", S1[dS], fixed = TRUE), S0[dS])
nn <- c(old = sum(nocc(C1, "[Note added in draft")), new = sum(startsWith(C1, "*Note.* ")), v13 = sum(startsWith(C0, "[Note added in draft ")))
okN <- nn[["old"]] == 0 && nn[["new"]] == 10 && nn[["v13"]] == 10 && sum(REC$NOTES$done) == 10
nr <- c(main = sum(nocc(M14, "rather than not flagged")), supp = sum(nocc(C1, "rather than not flagged")), arc = sum(nocc(rd(file.path(MS, "online_archive_v14.md")), "rather than not flagged")), hand = sum(nocc(C1, "hand-calculated")))
# 3. 在线档案：独立读入 A14 第 3 版与第 5 步的英文句，逐行比对
A13 <- rd(file.path(MS, "online_archive_v13.md")); A14 <- rd(file.path(MS, "online_archive_v14.md")); S <- rd(FA)
k <- which(S == "---"); stopifnot(length(k) == 1); N14 <- S[(k + 1):length(S)]; N14 <- N14[min(which(nzchar(N14))):max(which(nzchar(N14)))]
SEN <- "4 November 2026 (draft r23): in the Methods sentence on the masking stress test, \"masking test\" was changed to \"masking stress test\" and \"arterial-only\" was added before \"carry-forward\", restoring two facts of the fixed sentence in the presentation commitment (the name of the test and the single arterial source); numbers, order and placement are unchanged."
h13 <- which(A13 == "## A14. Record of AI tool use"); h14 <- which(A14 == "## A14. Record of AI tool use")
okA <- FALSE; dA <- "定位失败"
if (length(h13) == 1 && length(h14) == 1 && h13 == h14) {
  pre <- seq_len(h13 - 1); dp <- which(A14[pre] != A13[pre])
  ku <- which(startsWith(A13, "| 2026-11-01 | [U44: record-masking stress test")); kn <- which(A13 == "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v13.")
  okA <- length(ku) == 1 && length(kn) == 1 && identical(sort(dp), sort(c(ku, kn))) && nocc(A14[ku], SEN) == 1 && identical(sub(paste0(" ", SEN), "", A14[ku], fixed = TRUE), A13[ku]) &&
    A14[kn] == "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v14." && identical(A14[h14:length(A14)], N14)
  dA <- sprintf("A14 之前只差第 %s 行（A2 的 U44 一行、编号说明）；A14（第 %d–%d 行）与第 3 版分隔线以下逐行相同", paste(dp, collapse = "、"), h14, length(A14))
}
# 4. deviations.md
T0 <- tempfile(fileext = ".md"); stopifnot(system2("git", c("show", "ms-draft-v13-pre:deviations.md"), stdout = T0) == 0); D0 <- rd(T0); D1 <- rd("deviations.md")
DSEN <- "2026-11-04（r23）：正文方法中 U44 一句，\"masking test\" 改为 \"masking stress test\"，并在 \"carry-forward\" 前加 \"arterial-only\"，找回呈现约定原句中的两项事实（试验名称、只用动脉来源）；数字、顺序与位置不变。"
dd <- if (length(D0) == length(D1)) which(D0 != D1) else -1L
okD <- length(dd) == 1 && startsWith(D1[dd], "| 2026-11-01 | 【U44：") && nocc(D1[dd], DSEN) == 1 && identical(sub(paste0(" (h) ", DSEN), "", D1[dd], fixed = TRUE), D0[dd])
ok <- okR && okW && okU && okUm && okS1 && okN && okA && okD && !length(badG) && !length(badN) && all(nr == 0)
yn <- function(b) if (b) "是" else "**否**"
writeLines(c("# V8h（r22b → r23 → v14；v13 → v14）：逐行核对（R/U62_v8h_check.R 自动生成）", "", sprintf("生成：%s。r23 MD5 %s；v14：manuscript_v14.md（MD5 %s）、supplement_v14.md（MD5 %s）、online_archive_v14.md（MD5 %s）；deviations.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F23), md5(file.path(MS, "manuscript_v14.md")), md5(file.path(MS, "supplement_v14.md")), md5(file.path(MS, "online_archive_v14.md")), md5("deviations.md")), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 正文：30 条原文在 r22b 中各恰好一次：%s；从 r22b 独立做 30 处替换，与 r23 逐行相同（第 1 行除外）：%s", yn(all(once)), yn(okR)),
  sprintf("- manuscript_v14.md = r23 去掉第 1–2 行，只有字数行不同，字数行的四个数为组装脚本的计数（%d、%d、%d、%d），不超过上限：%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], yn(okW)),
  sprintf("- U44：结果 Q1 两句与 r21 逐字相同：%s；方法 Q1 一句与 r21 只差 \"masking stress test\" 与 \"arterial-only\" 两处：%s", yn(okU), yn(okUm)),
  sprintf("- 补充材料 S1：只有 %d 行不同（说明，draft v13 → draft v14）：%s", length(dS), yn(okS1)),
  sprintf("- 补充材料的注：「[Note added in draft」%d 处；以「*Note.* 」开头的段 %d 处（v13 中「[Note added in draft …]」%d 处）：%s", nn[["old"]], nn[["new"]], nn[["v13"]], yn(okN)),
  sprintf("- 补充材料：v13 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v14 中新出现的行 %d 行（导读中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于三者 %d 行）",
    length(gone), sum(gone %in% g0), sum(!(gone %in% g0)) - length(badG), length(badG), length(new), sum(new %in% g1), sum(C1[new] %in% REC$ROWS & !(new %in% g1)), sum(!(new %in% g1) & !(C1[new] %in% REC$ROWS)) - length(badN), length(badN)),
  sprintf("- 「rather than not flagged」：正文 %d 处、补充材料 %d 处、在线档案 %d 处；补充材料中「hand-calculated」%d 处（都应为 0）", nr[["main"]], nr[["supp"]], nr[["arc"]], nr[["hand"]]),
  sprintf("- 在线档案：v14 与 v13 相比只有 A14、A2 一句与目录行（编号说明）三处差异：%s；%s", yn(okA), dA),
  sprintf("- deviations.md：与 tag ms-draft-v13-pre 相比只有 U44 一行不同，即在 (g) 之后加了 \"(h) \" 与第 5 步的中文一句：%s", yn(okD))), file.path("output_safe", "U62_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(r22b->r23->v14, v13->v14) %s; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(gone), length(badG), length(new), length(badN)))
