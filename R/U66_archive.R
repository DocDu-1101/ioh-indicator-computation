# ============================================================
# U66（R25 指令第 5 步与补充 01、02）：在线档案 v15 → manuscript/online_archive_v16.md；记录 → output_safe/U66_archive.md
#   1. A14 整节换为第 5 版：manuscript/v4_input/R25_A14_Record_of_AI_tool_use_v5_20261107.md（MD5 9d056688fdc96b6c50e4a3795b15ca66）分隔线以下的英文，插入时改两处（原文各断言恰好一次）：
#      补充 01 第 3 节：「…ran with exposure data and baseline covariates only (U65; …」→「…ran with exposure data and the non-outcome variables of Table 1 only (U65; …」
#      补充 02 第 5 条：「…(Supplementary Material S12.0) and moved the six-panel figure of Q2 into the main text (R25; draft v16).」→ 加上作者要求的两项陈述（见下）；与 v15 的 A14 逐行比对，记录去掉与加入的行（只记录）
#   2. 编号说明（目录行）："… uses the numbering of Supplementary File 1 of draft v15." → "… of draft v16."
#   3. A2 偏离记录表：U44 一行之后加 U65 一行。内容取 deviations.md 中 U65 一条（中文），照原意译成英文，格式同 U44 一行（[标题] 内容 | 原因 | 时间）；原文与译文写进记录
#   断言：A14 中没有 {{、汉字、本机路径；与 v15 相比只差这三处
#   运行：Rscript --vanilla R/U66_archive.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
MS <- "manuscript"; OB <- file.path(MS, "_v16_build"); dir.create(OB, showWarnings = FALSE); FA <- file.path(MS, "v4_input", "R25_A14_Record_of_AI_tool_use_v5_20261107.md")
stopifnot(md5(FA) == "9d056688fdc96b6c50e4a3795b15ca66", system2("git", c("diff", "--quiet", "ms-draft-v15-pre", "--", "manuscript/online_archive_v15.md")) == 0,
  md5(file.path(MS, "online_archive_v15.md")) == "f3ccb5cfb90378a27c8eb4487daeda12")
A <- rd(file.path(MS, "online_archive_v15.md")); S <- rd(FA)
k <- one(S == "---"); A14 <- S[(k + 1):length(S)]; while (length(A14) && !nzchar(A14[1])) A14 <- A14[-1]; while (length(A14) && !nzchar(A14[length(A14)])) A14 <- A14[-length(A14)]
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
# ---------- 1. A14：第 5 版，插入时改两处 ----------
ED <- rbind(c("补充 01 第 3 节", "which Claude Code ran with exposure data and baseline covariates only (U65; Supplementary Material S11.9)", "which Claude Code ran with exposure data and the non-outcome variables of Table 1 only (U65; Supplementary Material S11.9)"),
  c("补充 02 第 5 条", "it also added a summary table across cohorts (Supplementary Material S12.0) and moved the six-panel figure of Q2 into the main text (R25; draft v16).",
    "it also added a summary table across cohorts (Supplementary Material S12.0), moved the six-panel figure of Q2 into the main text and, at the authors' request, stated that the evidence for added information from minutes was limited and that the primary outcome was almost entirely prolonged stay (R25; draft v16)."))
for (j in seq_len(nrow(ED))) { n <- sum(lengths(regmatches(A14, gregexpr(ED[j, 2], A14, fixed = TRUE)))); if (n != 1) stop("A14 第 5 版中原文不是恰好一次：", ED[j, 1]); A14 <- sub(ED[j, 2], ED[j, 3], A14, fixed = TRUE) }
stopifnot(A14[1] == "## A14. Record of AI tool use", !any(grepl("{{", A14, fixed = TRUE)), !any(grepl(HANX, A14)), !any(grepl("C:\\\\|/c/|Users|mover_gi_project|[.]md\\b", A14, perl = TRUE)))
k15 <- one(A == "## A14. Record of AI tool use"); stopifnot(A[k15 - 1] == "", !any(grepl("^## A[0-9]+[.] ", A[(k15 + 1):length(A)])), sum(grepl("^## A[0-9]+[.] ", A)) == 14)
O15 <- A[k15:length(A)]; while (!nzchar(O15[length(O15)])) O15 <- O15[-length(O15)]
d15 <- list(gone = setdiff(O15, A14), added = setdiff(A14, O15))
# ---------- 2. 编号说明（目录行） ----------
L2o <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v15."
L2n <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v16."
B <- A; kn <- one(B == L2o); B[kn] <- L2n
# ---------- 3. A2：U44 一行之后加 U65 一行（deviations.md 中 U65 一条的英译） ----------
DV <- rd("deviations.md"); kd <- one(startsWith(DV, "| 2026-11-07 | 【U65：")); ZH <- DV[kd]
stopifnot(system2("git", c("diff", "--quiet", "u65-r1", "--", "deviations.md")) == 0, md5("deviations.md") == "15449c0b1259e996b13b5083b98624ea")
EN <- paste0("| 2026-11-07 | [U65: supplementary description of \"indeterminate\" classifications (post hoc, descriptive; plan protocol/U65_plan.md, tag u65-plan-r1, committed before the analysis code was written and run)] ",
  "Exposure data and baseline covariates only; no outcome field was read and no real-mode passphrase was set; the registered results are unchanged and v3-real-r1 remains the reference. ",
  "Content: A, the 3 × 3 paired cross-tabulation of arterial-line cases at full resolution against five-minute medians (start 0), recounted only from the per-case results corrected at u42-d3fix-r1, with row percentages added (>15 and ≥15); ",
  "B, the n/N of indeterminate cases by coverage stratum (monitored_min / case_min, as used for inclusion) [0.50, 0.70), [0.70, 0.90) and [0.90, 1.00], with a statement that coverage and classification are related by definition when both use the uncovered time U; ",
  "C, separate descriptions of the baseline characteristics of the three groups (flagged, indeterminate and not flagged), with standardized differences and no P values. ",
  "The results were first written as a draft of a new section of the Supplementary Material (proposed as S11.9); the manuscript, the Supplementary Material and the online archive were not changed at that time. | ",
  "Request of the authors, 7 November 2026 (external review suggested a fuller description of \"indeterminate\" classifications); Claude's instruction U65 | ",
  "No (after all registered and post hoc results were known; post hoc description using exposure data and baseline covariates only, not involving outcomes) |")
ka <- one(startsWith(B, "## A2. ")); kb <- one(startsWith(B, "## A3. ")); k44 <- one(startsWith(B, "| 2026-11-01 | [U44: record-masking stress test"))
stopifnot(k44 > ka, k44 < kb, startsWith(B[k44 - 1], "| 2026-10-31 | [U42: "), B[k44 + 1] == "", !grepl(HANX, EN), lengths(strsplit(EN, " | ", fixed = TRUE)) == lengths(strsplit(B[k44], " | ", fixed = TRUE)))
B <- c(append(B[seq_len(k15 - 1)], EN, after = k44), A14)                                      # A14 之前加了一行（U65），A14 标题从第 k15 + 1 行起
# ---------- 核对与写出 ----------
pre <- B[seq_len(k15)]; stopifnot(identical(pre[-(k44 + 1)], replace(A[seq_len(k15 - 1)], kn, L2n)), pre[k44 + 1] == EN)
dif <- which(pre[-(k44 + 1)] != A[seq_len(k15 - 1)]); stopifnot(identical(dif, kn))
stopifnot(identical(B[(k15 + 1):length(B)], A14), sum(grepl("^## A[0-9]+[.] ", B)) == 14, !any(grepl(HANX, B)))
writeLines(B, file.path(MS, "online_archive_v16.md"), useBytes = TRUE); stopifnot(identical(rd(file.path(MS, "online_archive_v16.md")), B))
saveRDS(list(A14 = A14, O15 = O15, d15 = d15, kn = kn, k15 = k15, k44 = k44, L2o = L2o, L2n = L2n, EN = EN, ZH = ZH, ED = ED), file.path(OB, "U66_archive_record.rds"))   # 供 R/U66_v8h_check.R
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U66：在线档案 v15 → v16（R/U66_archive.R 自动生成）", "", sprintf("生成：%s。A14 来源：R25_A14_Record_of_AI_tool_use_v5_20261107.md（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(FA)), "",
  sprintf("- online_archive_v16.md %d 行（MD5 %s）；v15 %d 行（MD5 %s）", length(B), md5(file.path(MS, "online_archive_v16.md")), length(A), md5(file.path(MS, "online_archive_v15.md"))),
  sprintf("- A14 之前：只差第 %d 行（编号说明，目录行）与 A2 中 U44 一行（第 %d 行）之后加的 U65 一行", kn, k44),
  sprintf("- A14（第 %d 行起）整节换为第 5 版（%d 行；v15 为 %d 行），插入时改两处（补充 01、补充 02）。与 v15 的 A14 相比：去掉 %d 行、加入 %d 行（列在下面）", k15 + 1L, length(A14), length(O15), length(d15$gone), length(d15$added)),
  "- A14 中没有 {{、汉字与本机路径；写出后读回，与内存中的内容逐行相同", "",
  "## A14 第 5 版插入时的两处改动", "", sprintf("- %s：原文「%s」→ 新文「%s」", ED[, 1], ED[, 2], ED[, 3]), "",
  "## A14：v15 中有、v16 中没有的行", "", paste0("- ", esc(d15$gone)), "", "## A14：v16 新加的行", "", paste0("- ", esc(d15$added)), "",
  "## 编号说明（目录行）", "", paste0("- 原文：", L2o), paste0("- 新文：", L2n), "",
  "## A2：U65 一行（deviations.md 中 U65 一条的原文与英译）", "", "原文（deviations.md）：", "", paste0("> ", ZH), "", "译文（在线档案 A2）：", "", paste0("> ", EN)), file.path("output_safe", "U66_archive.md"), useBytes = TRUE)
cat(sprintf("online_archive_v16.md %d lines; A14 %d lines (-%d +%d); note line %d; U65 row after line %d\n", length(B), length(A14), length(d15$gone), length(d15$added), kn, k44))
