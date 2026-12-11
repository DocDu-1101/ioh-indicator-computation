# ============================================================
# U72（v18 试组装第 5 步）：在线档案 v17 → manuscript/online_archive_v18pre.md；记录 → output_safe/U72_archive.md、manuscript/_v18_build/U72_archive_record.rds
#   底稿 online_archive_v17.md（与 tag ms-draft-v17-pre 相同，MD5 416505f4…，即改动稿所据的版本）。改动：
#   1. A14 整节换为合并稿（manuscript/v18_input/A14_AI使用记录_合并稿.md，MD5 884b5875…）：标题级别照档案（## A14、### A14.x）；开头的工作稿说明一段与文末的中文组装备注不放入；
#      P01–P08 保留 P 编号（docx 中加黄色底纹，R/U72_docx_highlight.R）；A14.1 的型号一句照 S-23 的核对结果（output_safe/U72_model_ids.md）；A14.4 段末加 S-22 补扫的范围与结果（output_safe/U72_id_rescan.md）
#   2. A2：U68 一行之后加 U68b 一行（deviations.md 中 U68b 一条，照原意译成英文，格式同 U67、U68 两行）。R27（S-8）与图 4（S-12 (e)）两行按补充 02 第四节 5 不放
#   3. A8.7 标题下加一句（S-19）；A9 末尾加「5. Later identifier scans」（S-22：U58 与 v18 两次补扫）；A11 照 U70 v11（已签名）的作者结论、理由与日期（J、L、M 列；S-9 补 2 第 3 版）
#   4. 编号说明（目录行）：draft v17 → v18；S-25：Supplementary Material S… → Supplement S…，Supplementary File 1 → Supplementary Digital Content (S1–S12)（第 5 行的说明句另写，免得括号重复）
#   核对：v18 与 v17 不同的行都由上面记录的改动产生；A14 之外没有汉字；A14 中只有 P 编号的方括号未定
#   运行：Rscript --vanilla R/U72_archive.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
MS <- "manuscript"; OB <- file.path(MS, "_v18_build"); FA <- file.path(MS, "v18_input", "A14_AI使用记录_合并稿_s04.md");   # 补充 04：A14 合并稿 11-15 23:08 一版（同 20:46 一版，另删去 A14.2 的 "the resulting changes are listed in the S2 change record" 半句）
 FD <- file.path(MS, "v18_input", "补充材料改动稿_S1-S31_20261115_s03.md")
FX <- file.path(MS, "submission", "10_records_internal", "U70_作者复核表_v11_已签名_20261112.xlsx")
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v17-pre", "--", "manuscript/online_archive_v17.md")) == 0, md5(file.path(MS, "online_archive_v17.md")) == "416505f490a5dfd3a541a5dfe0771802",
  md5(FA) == "81745eda3dda2778838f02ab82d1248b", md5(FD) == "74430d7293b3d4a3bf4c1a456a6153c8", file.exists(file.path("output_safe", "U72_model_ids.md")), file.exists(file.path("output_safe", "U72_id_rescan.md")))
A <- rd(file.path(MS, "online_archive_v17.md")); A17 <- A; D <- rd(FD)
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE); OLDL <- character(); NEWL <- character()
rec <- function(item, old, new) { LOG[nrow(LOG) + 1, ] <<- list(item, paste(old, collapse = " ／ "), paste(new, collapse = " ／ ")); OLDL <<- c(OLDL, old); NEWL <<- c(NEWL, new) }
rep1 <- function(x, a, b, item) { if (nocc(x, a) != 1) stop("原文不是恰好一次：", item, "：", substr(a, 1, 120)); i <- grep(a, x, fixed = TRUE); o <- x[i]; x[i] <- sub(a, b, x[i], fixed = TRUE); rec(item, o, x[i]); x }
ins <- function(x, after, lines, item) { rec(item, character(), lines); append(x, lines, after = after) }
gsubr <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); n <- nocc(x[i], a); if (!length(i)) stop("没有找到：", item); o <- x[i]; x[i] <- gsub(a, b, x[i], fixed = TRUE); rec(item, o, x[i]); NEWL <<- gsub(a, b, NEWL, fixed = TRUE); attr(x, "n") <- n; x }
CHK <- list()
# ---------- 扫描与型号的报告 ----------
SC <- rd(file.path("output_safe", "U72_id_rescan.md")); stopifnot(any(SC == "结论：所有对象都没有命中。"))
sdate <- sub("^.*扫描时间：([0-9]{4}-[0-9]{2}-[0-9]{2}).*$", "\\1", SC[grepl("扫描时间：", SC)][1]); SDL <- sprintf("%d %s %s", as.integer(substr(sdate, 9, 10)), month.name[as.integer(substr(sdate, 6, 7))], substr(sdate, 1, 4))
srow <- function(lbl) { r <- SC[startsWith(SC, paste0("| ", lbl))]; stopifnot(length(r) == 1); x <- trimws(strsplit(r, "|", fixed = TRUE)[[1]]); c(files = as.integer(x[3]), distinct = as.integer(x[4]), hits = as.integer(x[6])) }
S1n <- srow("1 会话记录（jsonl）"); S1b <- srow("1b 会话文件夹"); S2n <- srow("2 manuscript/v4_input/"); S2b <- srow("2b manuscript/v18_input/"); S3n <- srow("3 output_safe/")
S4z <- srow("4 manuscript/for_review/ 中 zip 内"); S4n <- srow("4 manuscript/for_review/ 中 zip 以外"); S5n <- srow("5 manuscript/ 下其余"); S6n <- srow("6 manuscript/submission/（"); S6z <- srow("6 manuscript/submission/ 中 zip 内")
stopifnot(sum(S1n["hits"], S1b["hits"], S2n["hits"], S2b["hits"], S3n["hits"], S4z["hits"], S4n["hits"], S5n["hits"], S6n["hits"], S6z["hits"]) == 0)
fm <- function(v) format(v, big.mark = ",")
SCAN_EN <- sprintf(paste0("On %s, for draft v18, the same method was applied to files modified after 11:40 on 4 November (shortly before the U58 scan): %s session records, %s other text files of the session folder, ",
  "%s manuscript inputs, %s internal summary reports, %s entries and %s other files of the review packages, %s other manuscript files (%s with distinct content) and %s files of the submission folders, ",
  "including the v18 trial assembly. It also returned no matches."), SDL, fm(S1n["files"]), fm(S1b["files"]), fm(S2n["files"] + S2b["files"]), fm(S3n["files"]), fm(S4z["files"]), fm(S4n["files"]),
  fm(S5n["files"]), fm(S5n["distinct"]), fm(S6n["files"] + S6z["files"]))
MI <- rd(file.path("output_safe", "U72_model_ids.md")); mrow <- MI[grepl("^\\| `", MI)]; stopifnot(length(mrow) >= 1)
mx <- lapply(mrow, function(r) trimws(strsplit(r, "|", fixed = TRUE)[[1]])[2:5]); MOD <- data.frame(model = gsub("`", "", vapply(mx, `[`, "", 1)), n = as.integer(gsub(",", "", vapply(mx, `[`, "", 2))),
  first = vapply(mx, `[`, "", 3), last = vapply(mx, `[`, "", 4), stringsAsFactors = FALSE)
dl <- function(s) sprintf("%d %s %s", as.integer(substr(s, 9, 10)), month.name[as.integer(substr(s, 6, 7))], substr(s, 1, 4))
real <- MOD[!grepl("^<", MOD$model), ]; syn <- MOD[grepl("^<", MOD$model), ]
first <- min(MOD$first); last <- max(MOD$last)
gen <- sub("^.*生成：([0-9]{4}-[0-9]{2}-[0-9]{2}).*$", "\\1", MI[grepl("^生成：", MI)]); stopifnot(length(gen) == 1)
MODEL_EN <- if (nrow(real) == 1) sprintf("A recount on %s, in the session records retained at that time (%s through %s; records of earlier sessions are no longer retained), found the identifier `%s` in all %s assistant entries generated by the model%s.",
    dl(gen), sub(" 2026$", "", dl(first)), dl(last), real$model, fm(real$n), if (nrow(syn)) sprintf("; %s further entries were placeholders written locally by the tool (%s)", fm(sum(syn$n)), paste(sprintf("`%s`", syn$model), collapse = " and ")) else "") else
  sprintf("A recount on %s, in the session records retained at that time (%s through %s), found the identifiers %s.", dl(gen), sub(" 2026$", "", dl(first)), dl(last), paste(sprintf("`%s` (%s entries, %s to %s)", real$model, fm(real$n), dl(real$first), dl(real$last)), collapse = ", "))
stopifnot(!anyNA(c(MOD$first, MOD$last)), !any(MOD$last == "NA"))
CHK$S23 <- paste0("S-23：会话记录中的型号标识（output_safe/U72_model_ids.md）：", paste(sprintf("%s %s 条（%s 至 %s）", MOD$model, fm(MOD$n), MOD$first, MOD$last), collapse = "；"), if (nrow(real) == 1) sprintf("；与正文方法一句（claude-opus-5-5）%s", if (real$model == "claude-opus-5-5") "相同" else "**不同**") else "；**不止一种**")
# ---------- 1. A14：合并稿 ----------
M <- rd(FA); a0 <- one(M == "# A14. Record of AI tool use"); kn <- one(M == "**组装备注｜不进入投稿稿件**"); stopifnot(M[kn - 2] == "---", M[kn - 1] == "")
A14 <- M[a0:(kn - 3)]; while (!nzchar(A14[length(A14)])) A14 <- A14[-length(A14)]
kw <- one(startsWith(A14, "**Working copy for author review, 10 November 2026.**")); stopifnot(kw == 3, A14[2] == "", A14[4] == "")
WORK <- A14[kw]; A14 <- A14[-(kw:(kw + 1))]                                                                  # 工作稿说明一段不放入（P 编号在 docx 中加黄色底纹）
A14 <- sub("^# A14\\. ", "## A14. ", A14); A14 <- sub("^## A14\\.([0-6]) ", "### A14.\\1 ", A14); stopifnot(sum(grepl("^### A14[.][0-6] ", A14)) == 7, A14[1] == "## A14. Record of AI tool use")
OLD23 <- "In the retained session records from 9 October through 4 November 2026, all 24,484 assistant entries carried the identifier `claude-opus-5-5`. That identifier applies to those entries only."
k1 <- one(grepl(OLD23, A14, fixed = TRUE)); A14[k1] <- sub(OLD23, sub("That identifier applies to those entries only.", paste(MODEL_EN, "The identifier applies to those entries only."), OLD23, fixed = TRUE), A14[k1], fixed = TRUE)   # S-23：原句保留，加 11-15 的复核
k4 <- one(startsWith(A14, "On 24 October, the project searched selected local session records")); stopifnot(endsWith(A14[k4], "See A9 for the scope and limitations."))
A14[k4] <- sub("These scans did not cover all later sessions", paste(SCAN_EN, "These scans did not cover all sessions"), A14[k4], fixed = TRUE); stopifnot(grepl(SCAN_EN, A14[k4], fixed = TRUE))
PCODE <- unlist(regmatches(A14, gregexpr("\\[P[0-9]{2}(?::[^]]*)?\\]", A14, perl = TRUE))); stopifnot(!any(grepl(HANX, A14)), length(PCODE) >= 1, "[P11]" %in% PCODE)   # 补充 02：A14.5 末句的 [P11] 照其他 P 编号加黄色
CHK$A14 <- sprintf("A14 = 合并稿（%d 行；工作稿说明一段与中文组装备注不放入）；A14.1 型号一句按 S-23 改；A14.4 加 S-22 补扫一句（并把 \"did not cover all later sessions\" 改为 \"did not cover all sessions\"）；P 编号的方括号 %d 处保留：%s", length(A14), length(PCODE), paste(sprintf("「%s」", substr(PCODE, 1, 50)), collapse = "；"))
k16 <- one(A == "## A14. Record of AI tool use"); O17 <- A[k16:length(A)]; while (!nzchar(O17[length(O17)])) O17 <- O17[-length(O17)]
rec("A14：整节换为合并稿（S-24 第 2 版）", setdiff(O17, A14), setdiff(A14, O17)); A <- c(A[seq_len(k16 - 1)], A14)
# ---------- 2. A2 ----------
DV <- rd("deviations.md"); ZH68b <- DV[one(startsWith(DV, "| 2026-11-08 | 【U68b："))]; stopifnot(system2("git", c("diff", "--quiet", "HEAD", "--", "deviations.md")) == 0)
EN68b <- paste0("| 2026-11-08 | [U68b: three new test cases calculated by hand by the first author (post hoc method check; plan protocol/U68b_plan.md, tag u68b-plan-r1, committed before the scripts were written and run)] ",
  "Only synthetic test cases were used (manuscript/v4_input/U68b_cases.zip, MD5 91e43bd5d4a3f0244de6f65be9360a53); no real data were read, no real-mode passphrase was set and no real outcome was involved; the frozen code, the existing results and the manuscript were not changed, and the registered results remain those of v3-real-r1 and of the version corrected in U42. ",
  "Content: the first author calculated three new test cases by hand, and the record of these calculations was committed first (tag u68b-author-r1); R/U68b_run_A.R (copied from R/U68_run_A.R with only the paths changed, skipping VitalDB) then ran the frozen code twice in independent processes, ",
  "and the program results were committed (tag u68b-program-r1) before the sealed expected values (U68b_expected_sealed.zip, MD5 5e08cc826e82e7f6f7272c4e8c3c58a1) were opened; program values were compared with the expected values using the tolerances of the exposure part of U68, ",
  "and Claude compared the first author's calculations, the program and the expected values. The code and the expected values were not changed, and nothing was rerun to make results agree. | ",
  "The first author's wish to check the core algorithms by hand (R26 addendum 01, section 11: test cases calculated by the first author, with new cases prepared by Claude); Claude's instruction U68b | ",
  "No (after all registered and post hoc results were known; method check using synthetic data only, not involving real outcomes) |")
# 补充 02 第四节 5：A2 是 deviations.md 的英译；R27 与图 4 两行是稿件写法与版式的改动、不是方案偏离，删去（改动稿 S-8 与 S-12 (e) 中写进 A2 的部分作废），不在 deviations.md 补记
#   下面 EN27、ENF4 两行照旧生成，只作记录（写进 _v18_build/U72_archive_record.rds），不放进在线档案
s8 <- { a <- one(startsWith(D, "## S-8　S2.7")); b <- which(startsWith(D, "## ") & seq_along(D) > a)[1] - 1; c(a, b) }
f8 <- which(grepl("^```", D) & seq_along(D) > s8[1] & seq_along(D) < s8[2]); stopifnot(length(f8) == 2); R27S <- D[f8[1] + 1]; stopifnot(startsWith(R27S, "- R27 (8 November 2026;"))
EN27 <- paste0("| 2026-11-08 | [R27: simulated independent pre-submission review of draft v17 (no new analysis)] A separate Claude session reviewed draft v17; it received only the main text with figures and the supplementary material of draft v17, and no other project documents. ",
  "The supervising Claude session handled each comment and recorded the handling (R27 handling record, 8 November 2026). Changes made: ", sub("^- R27 \\(8 November 2026; after a simulated independent peer review of draft v17 by a separate AI session that received only the main text and Supplementary File 1\\): ", "", R27S),
  " Not adopted in the main text: the distribution of masked classifications in the masking stress test (the first author's decision D-a, 8 November 2026), because the presentation commitment fixed before any result of U44 (tag u44-present-r1) placed it in the Supplementary Material; it is given in Table S11.8i. | ",
  "Comments of the simulated review; decisions of the first author, 8 November 2026 | No (after all registered and post hoc results were known; wording, references and re-tabulation of existing outputs only) |")
stopifnot(grepl("wording of the main text revised, three references added", EN27, fixed = TRUE))
s12e <- { z <- D[grepl("Figure 4 moved to Supplementary Material S10.2 during pre-submission review (author's decision, 8 November 2026)", D, fixed = TRUE)]; stopifnot(length(z) >= 1); "Figure 4 moved to Supplementary Material S10.2 during pre-submission review (author's decision, 8 November 2026)" }
ENF4 <- paste0("| 2026-11-08 | [Figure 4] ", s12e, "; it is now Figure S10.2a, with the image unchanged and the legend changed only in its number, a note of its origin and the cross-reference to S10.5. | Simulated pre-submission review (R27), comment 3c | No (presentation only; no result changed) |")
k68 <- one(startsWith(A, "| 2026-11-07 | [U68: hand check of the core algorithms")); stopifnot(A[k68 + 1] == "", !any(grepl(HANX, c(EN68b, EN27, ENF4))))
ncol_ <- function(s) lengths(strsplit(s, " | ", fixed = TRUE)); stopifnot(all(ncol_(c(EN68b, EN27, ENF4)) == ncol_(A[k68])))
A <- ins(A, k68, EN68b, "A2：U68 一行之后加 U68b 一行（deviations.md 的英译；R27、图 4 两行按补充 02 第四节 5 不放）")
stopifnot(!any(grepl("[R27: simulated independent pre-submission review", A, fixed = TRUE)), !any(grepl("| 2026-11-08 | [Figure 4]", A, fixed = TRUE)))
# ---------- 3. A8.7、A9、A11 ----------
k87 <- one(A == "### A8.7 Database-wide pass rates by implementation (U35; tags u35-plan-r1 and u35-r1)"); stopifnot(A[k87 + 1] == "")
A <- ins(A, k87 + 1L, c("\"Database-wide\" in the original title refers to the case pools defined in Supplementary Material S11.6.", ""), "S-19：A8.7 标题下加一句")
k10 <- one(A == "## A10. License texts as read on 24 October 2026"); stopifnot(A[k10 - 1] == "")
U58 <- rd(file.path("output_safe", "U58_id_rescan.md")); ur <- function(lbl) { r <- U58[startsWith(U58, paste0("| ", lbl))]; stopifnot(length(r) == 1); as.integer(trimws(strsplit(r, "|", fixed = TRUE)[[1]])[3]) }
U58n <- c(ur("1 会话记录"), ur("1b 会话文件夹"), ur("2 manuscript/v4_input/"), ur("3 output_safe/"), ur("4 外审包 zip"), ur("4 manuscript/for_review/"), ur("5 manuscript/ 下其余"))
A9P <- c("#### 5. Later identifier scans (added for draft v18)", "",
  sprintf("The scan in section 1 covered files up to 20:40 on 24 October 2026. On 4 November 2026 (U58), the same method was applied to files modified after that time: %s session records, %s other text files of the session folder, %s manuscript inputs, %s internal summary reports, %s entries of review packages, %s other review files and %s other manuscript files; it returned no matches.",
    U58n[1], U58n[2], U58n[3], U58n[4], U58n[5], U58n[6], U58n[7]),
  "", SCAN_EN, "", "The limitations listed in section 1 apply to both scans: they can show only that no LOG_ID or MRN value appeared in the scanned files, not that no other row-level value was displayed; images were not scanned; and deleted sessions, other computers and copies kept by cloud services were not covered.", "")
A <- ins(A, k10 - 1L, A9P, "S-22：A9 末尾加第 5 节（U58 与 v18 两次补扫）")
source(file.path("R", "U72_a11.R"), local = TRUE)                                                            # A11_EN：U70 v11 的作者结论（J、L、M 列）→ 英文表
CHK$A11 <- sprintf("A11：U70 v3 英文版两组表 108 行，填入工作簿 v11（MD5 %s）的复核日期、复核者、结论、理由（英译，待作者核对）与是否已看到结果；结论 accept %d、modify %d；复核日期 %s", A11_INFO$xlsx_md5, A11_INFO$L[["accept"]], A11_INFO$L[["modify"]], paste(sprintf("%s %d 条", names(A11_INFO$dates), as.integer(A11_INFO$dates)), collapse = "、"))
k11 <- one(A == "## A11. Authors' post hoc review of decisions proposed by the AI tool"); kp <- one(startsWith(A, "[AUTHOR: the authors' review of the decisions made or proposed by the AI tool")); stopifnot(kp == k11 + 2)
rec("S-9（补 2，第 3 版）：A11 换为 U70 v11 的作者结论、理由与日期", A[kp], A11_EN); A <- c(A[seq_len(kp - 1)], A11_EN, A[(kp + 1):length(A)])
# ---------- 4. 编号说明、S-25 ----------
A <- rep1(A, "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v17.", "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v18.", "编号说明（目录行）：draft v17 → v18")
A <- rep1(A, "the main text and Supplementary Material S1–S12 (Supplementary File 1) summarize", "the main text and the Supplementary Digital Content (S1–S12) summarize", "S-25：第 5 行的说明句")
A <- gsubr(A, "Supplementary Material S", "Supplement S", "S-25：Supplementary Material S… → Supplement S…（全文）"); n25a <- attr(A, "n"); attr(A, "n") <- NULL
A <- gsubr(A, "Supplementary File 1", "Supplementary Digital Content (S1–S12)", "S-25：Supplementary File 1 → Supplementary Digital Content (S1–S12)（全文）"); n25b <- attr(A, "n"); attr(A, "n") <- NULL
CHK$S25 <- sprintf("S-25：Supplementary Material S… → Supplement S… %d 处；Supplementary File 1 → Supplementary Digital Content (S1–S12) %d 处（第 5 行另写一句）；Supplementary File 2 照旧；其余不带节号的 \"Supplementary Material\" %d 处照旧", n25a, n25b, nocc(A, "Supplementary Material"))
# ---------- 核对与写出 ----------
PHA <- unlist(regmatches(A, gregexpr("\\[(待定|待确认|v18)[^]]*\\]", A))); stopifnot(!any(grepl(HANX, gsub("\\[(待定|待确认|v18)[^]]*\\]", "", A))), length(PHA) == 1)   # 汉字只在 A11 开头的一处 [v18：…] 中
CHK$PH <- sprintf("黄色标记：[v18：…] %d 处（A11 开头）；P 编号的方括号 %d 处（A14）", length(PHA), length(PCODE))
stopifnot(sum(grepl("^## A[0-9]+[.] ", A)) == 14, nocc(A, "Supplementary File 1") == 0, nocc(A, "Supplementary Material S") == 0, nocc(A, "S2 change record") == 0)   # 补充 04 第二节 2：在线档案中不再有 S2 change record
new_only <- setdiff(A, A17); old_only <- setdiff(A17, A); stopifnot(all(new_only %in% NEWL), all(old_only %in% OLDL))
writeLines(A, file.path(MS, "online_archive_v18pre.md"), useBytes = TRUE); stopifnot(identical(rd(file.path(MS, "online_archive_v18pre.md")), A))
saveRDS(list(LOG = LOG, CHK = CHK, A14 = A14, WORK = WORK, EN68b = EN68b, ZH68b = ZH68b, EN27 = EN27, ENF4 = ENF4, A9P = A9P, A11_EN = A11_EN, MODEL_EN = MODEL_EN, SCAN_EN = SCAN_EN), file.path(OB, "U72_archive_record.rds"))
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U72：在线档案 v17 → v18-pre（R/U72_archive.R 自动生成）", "", sprintf("生成：%s", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("- online_archive_v18pre.md %d 行（MD5 %s）；v17 %d 行（MD5 %s）", length(A), md5(file.path(MS, "online_archive_v18pre.md")), length(A17), md5(file.path(MS, "online_archive_v17.md"))),
  sprintf("- 改动 %d 项；逐行比对：v18 有、v17 没有的 %d 行都由改动写出，v17 有、v18 没有的 %d 行都由改动改掉：是；汉字只在黄色标记之内", nrow(LOG), length(new_only), length(old_only)), paste0("- ", unlist(CHK)), "",
  "## 不放入的工作稿说明（合并稿第 3 行）", "", paste0("> ", WORK), "", "## A2：U68b 一行（deviations.md 原文与英译）", "", paste0("> ", ZH68b), "", paste0("> ", EN68b), "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, esc(substr(LOG$old, 1, 500)), esc(substr(LOG$new, 1, 500)))), file.path("output_safe", "U72_archive.md"), useBytes = TRUE)
cat(sprintf("online_archive_v18pre.md %d lines; edits %d; new-only %d; old-only %d\n", length(A), nrow(LOG), length(new_only), length(old_only)))
