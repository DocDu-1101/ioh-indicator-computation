# ============================================================
# U66（R25）：v15 → r25b → v16、补充材料 v15 → v16、在线档案 v15 → v16、deviations.md 的逐行核对 → output_safe/U66_v8h_check.md（由 R/U64_v8h_check.R 改写）
#   0. 底稿：r25b（补充 02）第 1 行是 Claude 的稿件说明；r25b 去掉第 1–2 行与 manuscript_v16.md 逐行相同
#   1. 正文：从 manuscript_v15.md 出发，独立地（不用 R/U66_text.R 的记录）按 R25b_replacements.json 做 23 处替换（每处原文恰好一次），与 r25b 去掉第 1–2 行后逐行相同；
#      字数行的四个数与 R/U66_text.R 的计数相同、不超过上限；U44 三句与 v15 逐字相同
#   2. 补充材料：v15 中不再逐字出现的行，都在导读中、含有 R/U66_supplement.R 记录的原文，或是 S12.1a 原来的图注与图片行；v16 中新出现的行，都在导读中、是 S2.2 表末的行、含有记录的新文，
#      或在插入的 S11.9、S12.0 两节与 S2.7 的 U65 一条中；S11.9 与 U65 精确数版做 E1–E5（本脚本独立地做一遍）之后逐行相同，S12.0 与 R25_S12_0_summary_tables_v2.md 逐行相同；
#      S1 只有 1 行不同（draft v15 → v16）；以「*Note.* 」开头的段仍是 10 处；「rather than not flagged」「hand-calculated」0 处
#   3. 在线档案：v16 与 v15 相比只有三处差异：A14 整节（第 5 版做补充 01、02 的两处改动，独立读入原文比对）、编号说明一行（目录行）、A2 中 U44 一行之后的 U65 一行
#   4. deviations.md：与 tag u65-r1 相同（R25 没有改偏离记录）
#   运行：Rscript --vanilla R/U66_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; V4 <- file.path(MS, "v4_input")
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
F25 <- file.path(V4, "manuscript_v4_draft_r25b_20261107.md"); FJ <- file.path(V4, "R25b_replacements.json"); FA <- file.path(V4, "R25_A14_Record_of_AI_tool_use_v5_20261107.md")
FU <- file.path(MS, "_supp_parts", "U65_results_exact.md"); FS0 <- file.path(V4, "R25_S12_0_summary_tables_v2.md")
stopifnot(md5(F25) == "97a2f56dc4f2e09595fd8ea601721312", md5(FJ) == "854f607f595fd24e687f8d080b6eab33", md5(FA) == "9d056688fdc96b6c50e4a3795b15ca66", md5(FU) == "9b6475f2e94eee5983a98464dc571cc0",
  md5(FS0) == "364ba7ea33e64d32d4fd1407e8ed49a7", system2("git", c("diff", "--quiet", "ms-draft-v15-pre", "--", "manuscript/manuscript_v15.md", "manuscript/supplement_v15.md", "manuscript/online_archive_v15.md")) == 0)
B <- rd(F25); M16 <- rd(file.path(MS, "manuscript_v16.md")); V15 <- rd(file.path(MS, "manuscript_v15.md")); J <- jsonlite::fromJSON(FJ); T <- paste(V15, collapse = "\n")
# 0. 底稿
ok0 <- startsWith(B[1], "> **【Claude 稿件 r25b") && identical(B[-(1:2)], M16)
# 1. 正文
once <- vapply(J$old, function(a) nocc(T, a) == 1, TRUE)
for (i in seq_len(nrow(J))) { p <- regexpr(J$old[i], T, fixed = TRUE)[[1]]; T <- paste0(substr(T, 1, p - 1), J$new[i], substr(T, p + nchar(J$old[i]), nchar(T))) }
Z <- strsplit(T, "\n", fixed = TRUE)[[1]]; if (length(Z) < length(M16)) Z <- c(Z, rep("", length(M16) - length(Z)))
okR <- nrow(J) == 23 && all(once) && identical(Z, B[-(1:2)])
TR <- readRDS(file.path(MS, "_v16_build", "U66_text_record.rds")); W <- TR$W; kw <- which(startsWith(M16, "**Word counts:**")); stopifnot(length(kw) == 1)
okW <- grepl(sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ",")), M16[kw], fixed = TRUE) &&
  W[["abs"]] <= 400 && W[["intro"]] <= 400 && W[["disc"]] <= 1000 && W[["body"]] <= 3950
sent <- function(y, a, b) { s <- y[grepl(a, y, fixed = TRUE)]; stopifnot(length(s) == 1); t <- substring(s, regexpr(a, s, fixed = TRUE)); substr(t, 1, regexpr(b, t, fixed = TRUE) + nchar(b) - 1) }
U44 <- list(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
okU <- all(vapply(U44, function(u) identical(sent(V15, u[1], u[2]), sent(M16, u[1], u[2])), TRUE))
# 2. 补充材料
REC <- readRDS(file.path(MS, "_v16_build", "U66_supp_record.rds"))
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
C0 <- rd(file.path(MS, "supplement_v15.md")); C1 <- rd(file.path(MS, "supplement_v16.md"))
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
blk <- function(x, a, b) { i <- which(x == a); j <- which(startsWith(x, b)); stopifnot(length(i) == 1, length(j) == 1, j > i); i:(j - 1) }
b119 <- blk(C1, "### S11.9 Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc)", "## S12. ")
b120 <- blk(C1, "### S12.0 Summary across the three cohorts", "### S12.1 ")
tb <- function(x) { while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]; x }
E <- rbind(c("using exposure data and baseline covariates only", "using exposure data and the non-outcome variables of Table 1 only", "1"),
  c("**C. Characteristics of flagged, indeterminate and not flagged cases.**", "**C. Patient, operative and monitoring characteristics of flagged, indeterminate and not flagged cases.**", "1"),
  c("Standardized differences compare the indeterminate group with each of the other two groups (continuous:", "Standardized differences compare the indeterminate group with each of the other two groups, as the indeterminate group minus the comparison group (continuous:", "1"),
  c(": characteristics by classification.", ": patient, operative and monitoring characteristics by classification.", "3"),
  c("*Post hoc descriptive comparison of baseline characteristics; no outcome data were read. Groups are defined by the specification approximation at full resolution (>15 minutes).*",
    "*Post hoc descriptive comparison of patient, operative and monitoring characteristics; no outcome data were read. Groups are defined by the specification approximation at full resolution (>15 minutes). Differences between groups describe how the groups were composed and monitored; they do not indicate lower or higher patient risk.*", "1"))
UX <- rd(FU); UJ <- paste(UX, collapse = "\n"); eN <- vapply(seq_len(nrow(E)), function(i) nocc(UJ, E[i, 1]), 0L); for (i in seq_len(nrow(E))) UX <- gsub(E[i, 1], E[i, 2], UX, fixed = TRUE)
ok119 <- identical(as.character(eN), E[, 3]) && identical(tb(C1[b119]), tb(UX)); ok120 <- identical(tb(C1[b120]), tb(rd(FS0)))
s27 <- which(C1 == REC$S27); ins <- c(b119, b120, s27)
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !(C0[gone] %in% REC$oldF) & !vapply(C0[gone], hit, TRUE, keys = REC$LOG$old[REC$LOG$old != "—"])]
badN <- new[!(new %in% g1) & !(new %in% ins) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = REC$LOG$new[!grepl("^S11.9|^S12.0", REC$LOG$item)])]
s1 <- function(x) { a <- which(grepl("^## S1[.] ", x)); b <- which(grepl("^## S2[.] ", x)); x[a:(b - 1)] }
S0 <- s1(C0); S1 <- s1(C1); dS <- which(S0 != S1)
okS1 <- length(S0) == length(S1) && length(dS) == 1 && identical(sub("draft v16 and to sections", "draft v15 and to sections", S1[dS], fixed = TRUE), S0[dS])
nn <- c(new = sum(startsWith(C1, "*Note.* ")), old = sum(nocc(C1, "[Note added in draft")))
okN <- nn[["new"]] == 10 && nn[["old"]] == 0
nr <- c(main = sum(nocc(M16, "rather than not flagged")), supp = sum(nocc(C1, "rather than not flagged")), arc = sum(nocc(rd(file.path(MS, "online_archive_v16.md")), "rather than not flagged")), hand = sum(nocc(C1, "hand-calculated")))
# 3. 在线档案：独立读入 A14 第 5 版，做两处改动后逐行比对
A15 <- rd(file.path(MS, "online_archive_v15.md")); A16 <- rd(file.path(MS, "online_archive_v16.md")); S <- rd(FA)
k <- which(S == "---"); stopifnot(length(k) == 1); N5 <- S[(k + 1):length(S)]; N5 <- N5[min(which(nzchar(N5))):max(which(nzchar(N5)))]
ED <- rbind(c("which Claude Code ran with exposure data and baseline covariates only (U65; Supplementary Material S11.9)", "which Claude Code ran with exposure data and the non-outcome variables of Table 1 only (U65; Supplementary Material S11.9)"),
  c("it also added a summary table across cohorts (Supplementary Material S12.0) and moved the six-panel figure of Q2 into the main text (R25; draft v16).",
    "it also added a summary table across cohorts (Supplementary Material S12.0), moved the six-panel figure of Q2 into the main text and, at the authors' request, stated that the evidence for added information from minutes was limited and that the primary outcome was almost entirely prolonged stay (R25; draft v16)."))
nE <- vapply(seq_len(nrow(ED)), function(i) sum(nocc(N5, ED[i, 1])), 0L); for (i in seq_len(nrow(ED))) N5 <- sub(ED[i, 1], ED[i, 2], N5, fixed = TRUE)
h15 <- which(A15 == "## A14. Record of AI tool use"); h16 <- which(A16 == "## A14. Record of AI tool use")
L2o <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v15."
L2n <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v16."
ARC <- readRDS(file.path(MS, "_v16_build", "U66_archive_record.rds"))
okA <- FALSE; dA <- "定位失败"
if (length(h15) == 1 && length(h16) == 1 && h16 == h15 + 1L) {
  k44 <- which(startsWith(A15, "| 2026-11-01 | [U44: record-masking stress test")); kn <- which(A15 == L2o)
  pre16 <- A16[seq_len(h16 - 1)]; u65 <- which(startsWith(pre16, "| 2026-11-07 | [U65: "))
  okA <- all(nE == 1) && length(k44) == 1 && length(kn) == 1 && identical(u65, k44 + 1L) && identical(pre16[u65], ARC$EN) && identical(pre16[-u65], replace(A15[seq_len(h15 - 1)], kn, L2n)) &&
    identical(A16[h16:length(A16)], N5) && startsWith(ARC$ZH, "| 2026-11-07 | 【U65：")
  dA <- sprintf("A14 之前只差第 %d 行（编号说明）与 A2 中 U44 一行（第 %d 行）之后加的 U65 一行（第 %s 行）；A14（第 %d–%d 行）与第 5 版分隔线以下做两处改动（原文各 %s 次）之后逐行相同",
    kn, k44, paste(u65, collapse = "、"), h16, length(A16), paste(nE, collapse = "、"))
}
# 4. deviations.md
T0 <- tempfile(fileext = ".md"); stopifnot(system2("git", c("show", "u65-r1:deviations.md"), stdout = T0) == 0); okD <- identical(rd(T0), rd("deviations.md"))
ok <- ok0 && okR && okW && okU && okS1 && okN && okA && okD && ok119 && ok120 && !length(badG) && !length(badN) && all(nr == 0)
yn <- function(b) if (b) "是" else "**否**"
writeLines(c("# V8h（v15 → r25b → v16；补充材料与在线档案 v15 → v16）：逐行核对（R/U66_v8h_check.R 自动生成）", "", sprintf("生成：%s。r25b MD5 %s；v16：manuscript_v16.md（MD5 %s）、supplement_v16.md（MD5 %s）、online_archive_v16.md（MD5 %s）；deviations.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F25), md5(file.path(MS, "manuscript_v16.md")), md5(file.path(MS, "supplement_v16.md")), md5(file.path(MS, "online_archive_v16.md")), md5("deviations.md")), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 底稿 r25b 第 1 行是 Claude 的稿件说明；去掉第 1–2 行与 manuscript_v16.md 逐行相同：%s", yn(ok0)),
  sprintf("- 正文：23 条原文在 v15 中各恰好一次：%s；从 v15 独立做 23 处替换，与 r25b 去掉第 1–2 行逐行相同：%s", yn(all(once)), yn(okR)),
  sprintf("- 字数行的四个数为组装脚本的计数（%d、%d、%d、%d），不超过上限：%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], yn(okW)),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 v15 逐字相同：%s", yn(okU)),
  sprintf("- 补充材料 S11.9 与 U65 精确数版做 E1–E5（原文出现 %s 次）之后逐行相同：%s；S12.0 与 R25_S12_0_summary_tables_v2.md 逐行相同：%s", paste(eN, collapse = "、"), yn(ok119), yn(ok120)),
  sprintf("- 补充材料 S1：只有 %d 行不同（说明，draft v15 → draft v16）：%s", length(dS), yn(okS1)),
  sprintf("- 补充材料的注：以「*Note.* 」开头的段 %d 处，「[Note added in draft」%d 处：%s", nn[["new"]], nn[["old"]], yn(okN)),
  sprintf("- 补充材料：v15 中不再逐字出现的行 %d 行（导读中 %d 行，S12.1a 原图注与图片行 %d 行，含记录的原文 %d 行，不属于三者 %d 行）；v16 中新出现的行 %d 行（导读中 %d 行，插入的 S11.9、S12.0 与 S2.7 一条中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于四者 %d 行）",
    length(gone), sum(gone %in% g0), sum(C0[gone] %in% REC$oldF & !(gone %in% g0)), length(gone) - sum(gone %in% g0) - sum(C0[gone] %in% REC$oldF & !(gone %in% g0)) - length(badG), length(badG),
    length(new), sum(new %in% g1), sum(new %in% ins & !(new %in% g1)), sum(C1[new] %in% REC$ROWS & !(new %in% g1) & !(new %in% ins)),
    length(new) - sum(new %in% g1) - sum(new %in% ins & !(new %in% g1)) - sum(C1[new] %in% REC$ROWS & !(new %in% g1) & !(new %in% ins)) - length(badN), length(badN)),
  sprintf("- 「rather than not flagged」：正文 %d 处、补充材料 %d 处、在线档案 %d 处；补充材料中「hand-calculated」%d 处（都应为 0）", nr[["main"]], nr[["supp"]], nr[["arc"]], nr[["hand"]]),
  sprintf("- 在线档案：v16 与 v15 相比只有 A14、编号说明（目录行）与 A2 的 U65 一行三处差异：%s；%s", yn(okA), dA),
  sprintf("- deviations.md：与 tag u65-r1 相同：%s", yn(okD))), file.path("output_safe", "U66_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(v15->r25b->v16) %s; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(gone), length(badG), length(new), length(badN)))
