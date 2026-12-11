# ============================================================
# U69（R26 指令第 5 步与补充 01 第 5、6 节）：在线档案 v16 → manuscript/online_archive_v17.md；记录 → output_safe/U69_archive.md、manuscript/_v17_build/U69_archive_record.rds
#   由 R/U66_archive.R 改写（U66 不改）。改动：
#   1. A14 整节换为第 6 版：R26_补充_01_20261107.md 第 6 节两条分隔线之间的英文（本节中文不放入），原样
#   2. 编号说明（目录行）："… uses the numbering of Supplementary File 1 of draft v16." → "… of draft v17."（R26 第 S9 节）
#   3. A2 偏离记录表：U65 一行之后加 U67、U68 两行。内容取 deviations.md 中 U67、U68 两条（中文），照原意译成英文，格式同 U65 一行（[标题] 内容 | 原因 | 时间）；原文与译文写进记录
#   断言：A14 中没有 {{、汉字、本机路径；与 v16 相比只差这三处；deviations.md 与 tag u68-r1 相同
#   运行：Rscript --vanilla R/U69_archive.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
MS <- "manuscript"; OB <- file.path(MS, "_v17_build"); dir.create(OB, showWarnings = FALSE); FS1 <- file.path(MS, "v4_input", "R26_补充_01_20261107.md")
stopifnot(md5(FS1) == "28aa010e2d2cc043b854006183d51558", system2("git", c("diff", "--quiet", "ms-draft-v16-pre", "--", "manuscript/online_archive_v16.md")) == 0,
  md5(file.path(MS, "online_archive_v16.md")) == "3e804749d4c92d68413108081215cc2e")
A <- rd(file.path(MS, "online_archive_v16.md")); S <- rd(FS1)
k6 <- one(startsWith(S, "## 6. 在线档案 A14 第 6 版")); k7 <- one(startsWith(S, "## 7. ")); sep <- which(S == "---"); sep <- sep[sep > k6 & sep < k7]; stopifnot(length(sep) == 2)
A14 <- S[(sep[1] + 1):(sep[2] - 1)]; while (length(A14) && !nzchar(A14[1])) A14 <- A14[-1]; while (length(A14) && !nzchar(A14[length(A14)])) A14 <- A14[-length(A14)]
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
# ---------- 1. A14：第 6 版（原样） ----------
stopifnot(A14[1] == "## A14. Record of AI tool use", !any(grepl("{{", A14, fixed = TRUE)), !any(grepl(HANX, A14)), !any(grepl("C:\\\\|/c/|Users|mover_gi_project|[.]md\\b", A14[!grepl("protocol/U68_plan.md", A14, fixed = TRUE)], perl = TRUE)),
  sum(grepl("^### A14[.][1-5] ", A14)) == 5)
k16 <- one(A == "## A14. Record of AI tool use"); stopifnot(A[k16 - 1] == "", !any(grepl("^## A[0-9]+[.] ", A[(k16 + 1):length(A)])), sum(grepl("^## A[0-9]+[.] ", A)) == 14)
O16 <- A[k16:length(A)]; while (!nzchar(O16[length(O16)])) O16 <- O16[-length(O16)]
d16 <- list(gone = setdiff(O16, A14), added = setdiff(A14, O16))
# ---------- 2. 编号说明（目录行） ----------
L2o <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v16."
L2n <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v17."
B <- A; kn <- one(B == L2o); B[kn] <- L2n
# ---------- 3. A2：U65 一行之后加 U67、U68 两行（deviations.md 中 U67、U68 两条的英译） ----------
DV <- rd("deviations.md"); ZH <- c(U67 = DV[one(startsWith(DV, "| 2026-11-07 | 【U67："))], U68 = DV[one(startsWith(DV, "| 2026-11-07 | 【U68："))])
stopifnot(system2("git", c("diff", "--quiet", "u68-r1", "--", "deviations.md")) == 0, md5("deviations.md") == "82f21bff756791246308b7d2f5717e53")
EN67 <- paste0("| 2026-11-07 | [U67: cases excluded for inadequate blood-pressure data (post hoc, descriptive; plan protocol/U67_plan.md, tag u67-plan-r1, committed before the analysis code was written and run)] ",
  "Exposure data (blood-pressure readings and time limits) and non-outcome variables only; no outcome field was read and no real-mode passphrase was set; the columns of every file were selected when it was read; the registered results are unchanged and v3-real-r1 remains the reference. ",
  "Content: the cases before the \"adequate blood-pressure data\" step were rebuilt with each cohort's original procedure (2,010 operations in the confirmation cohort, 823 in the discovery cohort and 1,372 VitalDB cases); ",
  "A, the reasons for exclusion (no valid reading, 1–9 readings, or 10 or more readings with coverage below 50%) and descriptions of the windows, readings, coverage and arterial lines; ",
  "B, classification of all cases before this step with the frozen Module M functions under the registered specification combination (full resolution, 5-minute carry-forward, >15, with ≥15 also reported) as flagged, indeterminate, not flagged or not computable, in three rows (adequate, excluded and total); ",
  "C, comparison of the excluded operations of the confirmation cohort with the final cohort on the non-outcome variables of Table 1 (standardized differences, no P values; VitalDB counts only; the discovery cohort cites S3.2). ",
  "The step of the VitalDB procedure that excludes discharge before the end of surgery needs the discharge time (an outcome field) and was not read; the original procedure excluded 0 cases at this step, so omitting it gives the same set of cases (counts checked). ",
  "The results were first written as a draft of a new section of the Supplementary Material (proposed as S11.10); the manuscript, the Supplementary Material and the online archive were not changed at that time. | ",
  "Request of the authors, 7 November 2026 (to report in Figure 1 or the Supplementary Material the number and proportion of cases excluded for inadequate blood-pressure data, to compare their characteristics and to consider whether the exclusion could affect the results); Claude's instruction U67 | ",
  "No (after all registered and post hoc results were known; post hoc description using exposure data and non-outcome variables only, not involving outcomes) |")
EN68 <- paste0("| 2026-11-07 | [U68: hand check of the core algorithms and statistical code (post hoc method check; plan protocol/U68_plan.md, tag u68-plan-r1, committed before the comparison code was written and run)] ",
  "Only this round's synthetic test cases were used (manuscript/v4_input/U68_cases.zip, MD5 2cf385e4c3500efbc3f7daf65c3fca6c); no real data were read, no real-mode passphrase was set and no real outcome was involved; the frozen code, the existing results and the manuscript were not changed, and the registered results remain those of v3-real-r1 and of the version corrected in U42. ",
  "Content: A, the exposure algorithm (engine, the specification combinations of Module M, G2 of U33, VitalDB and the eligibility rule); B, the derivation of outcomes and covariates; C, the statistical functions of C1 and L. ",
  "Program values were computed with the frozen functions on the synthetic test cases, and the sealed expected values (U68_expected_sealed.zip, MD5 1949fd8544c879c3e8cbd0037e16b305) were opened only after the program values had been committed and tagged u68-program-r1; they were compared item by item, and differences were only reported and provisionally classified, without changing the code or the expected values; ",
  "D, the values plotted in Figures 1–4 were exported (aggregate outputs only). ",
  "The statements of frozen functions that read real files directly (the file-reading statements of mover_quantities, uc0_read_dx, uc0_covariates and uc0b3_any_malignancy, and r0_ref_load) were not executed; only the derivation statements after them were run on synthetic data, and the compatibility ratio used the protocol constant table R0_REF; all of this was recorded among the pending decisions. | ",
  "Request of the authors, 7 November 2026 (independent check of the core algorithms and statistical code with hand-worked synthetic test cases); Claude's instruction U68 | ",
  "No (after all registered and post hoc results were known; method check using synthetic data only, not involving real outcomes) |")
EN <- c(EN67, EN68)
ka <- one(startsWith(B, "## A2. ")); kb <- one(startsWith(B, "## A3. ")); k65 <- one(startsWith(B, "| 2026-11-07 | [U65: supplementary description of"))
ncol_ <- function(s) lengths(strsplit(s, " | ", fixed = TRUE))
stopifnot(k65 > ka, k65 < kb, startsWith(B[k65 - 1], "| 2026-11-01 | [U44: record-masking stress test"), B[k65 + 1] == "", !any(grepl(HANX, EN)), all(ncol_(EN) == ncol_(B[k65])))
B <- c(append(B[seq_len(k16 - 1)], EN, after = k65), A14)                                      # A14 之前加了两行（U67、U68），A14 标题从第 k16 + 2 行起
# ---------- 核对与写出 ----------
pre <- B[seq_len(k16 + 1)]; stopifnot(identical(pre[-(k65 + 1:2)], replace(A[seq_len(k16 - 1)], kn, L2n)), identical(pre[k65 + 1:2], EN))
dif <- which(pre[-(k65 + 1:2)] != A[seq_len(k16 - 1)]); stopifnot(identical(dif, kn))
stopifnot(identical(B[(k16 + 2):length(B)], A14), sum(grepl("^## A[0-9]+[.] ", B)) == 14, !any(grepl(HANX, B)))
writeLines(B, file.path(MS, "online_archive_v17.md"), useBytes = TRUE); stopifnot(identical(rd(file.path(MS, "online_archive_v17.md")), B))
saveRDS(list(A14 = A14, O16 = O16, d16 = d16, kn = kn, k16 = k16, k65 = k65, L2o = L2o, L2n = L2n, EN = EN, ZH = ZH), file.path(OB, "U69_archive_record.rds"))   # 供 R/U69_v8h_check.R
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U69：在线档案 v16 → v17（R/U69_archive.R 自动生成）", "", sprintf("生成：%s。A14 第 6 版来源：R26_补充_01_20261107.md 第 6 节（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(FS1)), "",
  sprintf("- online_archive_v17.md %d 行（MD5 %s）；v16 %d 行（MD5 %s）", length(B), md5(file.path(MS, "online_archive_v17.md")), length(A), md5(file.path(MS, "online_archive_v16.md"))),
  sprintf("- A14 之前：只差第 %d 行（编号说明，目录行）与 A2 中 U65 一行（第 %d 行）之后加的 U67、U68 两行", kn, k65),
  sprintf("- A14（第 %d 行起）整节换为第 6 版（%d 行，原样；v16 为 %d 行）。与 v16 的 A14 相比：去掉 %d 行、加入 %d 行（列在下面）", k16 + 2L, length(A14), length(O16), length(d16$gone), length(d16$added)),
  "- A14 中没有 {{、汉字与本机路径；写出后读回，与内存中的内容逐行相同", "",
  "## A14：v16 中有、v17 中没有的行", "", paste0("- ", esc(d16$gone)), "", "## A14：v17 新加的行", "", paste0("- ", esc(d16$added)), "",
  "## 编号说明（目录行）", "", paste0("- 原文：", L2o), paste0("- 新文：", L2n), "",
  "## A2：U67、U68 两行（deviations.md 中两条的原文与英译）", "", "U67 原文（deviations.md）：", "", paste0("> ", ZH[["U67"]]), "", "U67 译文（在线档案 A2）：", "", paste0("> ", EN67), "",
  "U68 原文（deviations.md）：", "", paste0("> ", ZH[["U68"]]), "", "U68 译文（在线档案 A2）：", "", paste0("> ", EN68)), file.path("output_safe", "U69_archive.md"), useBytes = TRUE)
cat(sprintf("online_archive_v17.md %d lines; A14 %d lines (-%d +%d); note line %d; U67/U68 rows after line %d\n", length(B), length(A14), length(d16$gone), length(d16$added), kn, k65))
