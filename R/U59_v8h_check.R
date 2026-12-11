# ============================================================
# U59（R21 第 4 节）：r20 → r21、v11b → v12 的逐行核对 → output_safe/U59_v8h_check.md
#   1. 正文：从 r20 出发，独立地（不用 R/U59_text.R 的记录）按替换表第 2 版做 20 处替换，第一行换成 R21 指令第 1 节第 3 条的一句，字数行换成 r21 的字数行，结果与 r21 逐行相同；
#      r20 与 r21 不同的行只有第 1 行、字数行与含替换的行；manuscript_v12.md = r21 去掉第 1–2 行；U44 三句与 r20 逐字相同
#   2. 补充材料：同 R/U51_v8h_check.R——v11b 中不再逐字出现的行，都含有 R/U59_supplement.R 记录的原文，或在导读中；v12 中新出现的行，都含有记录的新文、是 S2.2 表末的行，或在导读中；
#      S1 只有 1 行不同（说明），且与 manuscript/_supp_parts/U59_S1_checklist.md 的对应行相同；「rather than not flagged」「hand-calculated」在 v12 中 0 处
#   3. 在线档案：v11b 与 v12 逐字节相同
#   运行：Rscript --vanilla R/U59_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; V4 <- file.path(MS, "v4_input")
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
# 1. 正文
X <- rd(file.path(V4, "manuscript_v4_draft_r20.md")); Y <- rd(file.path(V4, "manuscript_v4_draft_r21.md")); M12 <- rd(file.path(MS, "manuscript_v12.md"))
stopifnot(md5(file.path(V4, "manuscript_v4_draft_r20.md")) == "da61b40414cf5d5ce497a22e839240bb", md5(file.path(V4, "R21_替换表_v2_20261104.json")) == "5ef07f9a5094cff6037b1c6eff71762d")
J <- jsonlite::fromJSON(file.path(V4, "R21_替换表_v2_20261104.json")); T <- paste(X, collapse = "\n")
once <- vapply(J$old, function(a) nocc(T, a) == 1, TRUE)
for (i in seq_len(nrow(J))) { p <- regexpr(J$old[i], T, fixed = TRUE)[[1]]; T <- paste0(substr(T, 1, p - 1), J$new[i], substr(T, p + nchar(J$old[i]), nchar(T))) }
Z <- strsplit(T, "\n", fixed = TRUE)[[1]]; if (length(Z) < length(X)) Z <- c(Z, rep("", length(X) - length(Z)))
ins <- trimws(rd(file.path(V4, "R21_外审修订_给ClaudeCode的指令_20261104.md"))); L1 <- ins[startsWith(ins, "> **【Claude 参考全文 r21，")]; stopifnot(length(L1) == 1); Z[1] <- L1
kw <- which(startsWith(Y, "**Word counts:**")); stopifnot(length(kw) == 1, startsWith(Z[kw], "**Word counts:**")); Z[kw] <- Y[kw]
okR <- all(once) && identical(Z, Y)
dl <- which(X != Y); rl <- setdiff(dl, c(1, kw))
okL <- length(X) == length(Y) && all(vapply(rl, function(i) any(vapply(unlist(strsplit(J$new, "\n")), function(p) nzchar(p) && grepl(p, Y[i], fixed = TRUE), TRUE)), TRUE))
okM <- identical(Y[-(1:2)], M12) && Y[2] == ""
sent <- function(y, a, b) { s <- y[grepl(a, y, fixed = TRUE)]; stopifnot(length(s) == 1); t <- substring(s, regexpr(a, s, fixed = TRUE)); substr(t, 1, regexpr(b, t, fixed = TRUE) + nchar(b) - 1) }
U44 <- list(c("In a post hoc masking test using exposure data only, ", "compared 5- and 15-minute carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
okU <- all(vapply(U44, function(u) identical(sent(X, u[1], u[2]), sent(Y, u[1], u[2])), TRUE))
# 2. 补充材料
REC <- readRDS(file.path(MS, "_v12_build", "U59_supp_record.rds"))
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
C0 <- rd(file.path(MS, "supplement_v11b.md")); C1 <- rd(file.path(MS, "supplement_v12.md"))
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !vapply(C0[gone], hit, TRUE, keys = REC$LOG$old)]
badN <- new[!(new %in% g1) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = REC$LOG$new)]
s1 <- function(x) { a <- which(grepl("^## S1[.] ", x)); b <- which(grepl("^## S2[.] ", x)); x[a:(b - 1)] }
S0 <- s1(C0); S1 <- s1(C1); dS <- which(S0 != S1); CL <- gsub("analysed", "analyzed", rd(file.path(MS, "_supp_parts", "U59_S1_checklist.md")), fixed = TRUE)
okS1 <- length(S0) == length(S1) && length(dS) == 1 && all(S1[dS] %in% CL) && grepl("draft v12 and to sections of this file", S1[dS], fixed = TRUE)
nr <- c(main = sum(nocc(M12, "rather than not flagged")), supp = sum(nocc(C1, "rather than not flagged")), arc = sum(nocc(rd(file.path(MS, "online_archive_v12.md")), "rather than not flagged")), hand = sum(nocc(C1, "hand-calculated")))
# 3. 在线档案
okA <- identical(md5(file.path(MS, "online_archive_v11b.md")), md5(file.path(MS, "online_archive_v12.md")))
ok <- okR && okL && okM && okU && okS1 && okA && !length(badG) && !length(badN) && all(nr == 0)
writeLines(c("# V8h（r20 → r21；v11b → v12）：逐行核对（R/U59_v8h_check.R 自动生成）", "", sprintf("生成：%s。r21 MD5 %s；v12：manuscript_v12.md（MD5 %s）、supplement_v12.md（MD5 %s）、online_archive_v12.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(file.path(V4, "manuscript_v4_draft_r21.md")), md5(file.path(MS, "manuscript_v12.md")), md5(file.path(MS, "supplement_v12.md")), md5(file.path(MS, "online_archive_v12.md"))), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 正文：20 条原文在 r20 中各恰好一次：%s；从 r20 独立做 20 处替换、换第一行与字数行后，与 r21 逐行相同：%s", if (all(once)) "是" else "**否**", if (okR) "是" else "**否**"),
  sprintf("- 正文：r20 与 r21 行数相同（%d 行），不同的 %d 行为第 1 行、字数行（第 %d 行）与含替换的 %d 行（第 %s 行），含替换的行都含有替换表的新句：%s", length(Y), length(dl), kw, length(rl), paste(rl, collapse = "、"), if (okL) "是" else "**否**"),
  sprintf("- manuscript_v12.md = r21 去掉第 1–2 行：%s；U44 三句（方法 Q1 一句、结果 Q1 两句）与 r20 逐字相同：%s", if (okM) "是" else "**否**", if (okU) "是" else "**否**"),
  sprintf("- 补充材料 S1：只有 %d 行不同（说明），与新出的清单（U59_S1_checklist.md）相同：%s", length(dS), if (okS1) "是" else "**否**"),
  sprintf("- 补充材料：v11b 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v12 中新出现的行 %d 行（导读中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于三者 %d 行）",
    length(gone), sum(gone %in% g0), sum(!(gone %in% g0)) - length(badG), length(badG), length(new), sum(new %in% g1), sum(C1[new] %in% REC$ROWS & !(new %in% g1)), sum(!(new %in% g1) & !(C1[new] %in% REC$ROWS)) - length(badN), length(badN)),
  sprintf("- 「rather than not flagged」：正文 %d 处、补充材料 %d 处、在线档案 %d 处；补充材料中「hand-calculated」%d 处（都应为 0）", nr[["main"]], nr[["supp"]], nr[["arc"]], nr[["hand"]]),
  sprintf("- 在线档案：v11b 与 v12 逐字节相同：%s", if (okA) "是" else "**否**")), file.path("output_safe", "U59_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(r20->r21, v11b->v12) %s; diff lines %d; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(dl), length(gone), length(badG), length(new), length(badN)))
