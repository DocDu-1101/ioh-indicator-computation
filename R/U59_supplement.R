# ============================================================
# U59（R21 第 2 节）：补充材料 v11b → manuscript/supplement_v12.md；在线档案 v11b → online_archive_v12.md（内容不变，只换文件名）；记录 → output_safe/U59_supplement.md
#   底稿：supplement_v11b.md、online_archive_v11b.md（与 tag ms-draft-v11b-pre 相同，断言）；正文 manuscript_v12.md 由 R/U59_text.R 写出（MD5 断言）。改动（同 R/U51_supplement.R 的写法）：
#   1. Box S1（S11.7）「Indeterminate cases rise after aggregation」一行：删去「 rather than not flagged」
#   2. S11.3 的 U30 合成示例说明：「the hand-calculated results are checked in public code repository:」→「the expected results are checked in the public code repository:」（路径 `tests/test_U30_examples.R` 原样）
#   3. S2.2：本稿一句为 `ms-draft-v12-pre`；表末 v11b 一行改填 tag 的提交与日期（读自仓库），加本稿一行
#   4. 第 3 行的版本名 draft v12；S1 的说明一行与 R/U59_checklists.R 新出的 U59_S1_checklist.md 一致（只有版本名 draft v11 → draft v12）；导读页码（同 U51）
#   运行：Rscript --vanilla R/U59_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v12_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v11b-pre", "--", "manuscript/supplement_v11b.md", "manuscript/online_archive_v11b.md")) == 0, md5(file.path(MS, "manuscript_v12.md")) == "8d849d9a07c837457a050a2c5ac584bb")
C <- rd(file.path(MS, "supplement_v11b.md")); A <- rd(file.path(MS, "online_archive_v11b.md"))
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
# ---------- S1：与新出的清单一致 ----------
S1O <- rd(file.path(MS, "_supp_parts", "U51_S1_checklist.md")); S1N <- rd(file.path(MS, "_supp_parts", "U59_S1_checklist.md"))
stopifnot(length(S1O) == length(S1N)); dS <- which(S1O != S1N); stopifnot(length(dS) == 1, sub("draft v12 ", "draft v11 ", S1N[dS], fixed = TRUE) == S1O[dS])
C <- rep1(C, "Locations refer to sections of draft v11 and to sections of this file", "Locations refer to sections of draft v12 and to sections of this file", "S1（说明）")
stopifnot(identical(C[one(startsWith(C, "This section gives the locations of the completed STROBE checklist"))], gsub("analysed", "analyzed", S1N[dS], fixed = TRUE)))   # 补充材料自 v8c 起用美式拼写
# ---------- R21 第 2 节第 1、2 条 ----------
C <- rep1(C, "Of 65 confirmation-cohort arterial-line cases that lost the flag on aggregation, 48 became indeterminate rather than not flagged",
  "Of 65 confirmation-cohort arterial-line cases that lost the flag on aggregation, 48 became indeterminate", "Box S1（S11.7）：Indeterminate cases rise after aggregation")
C <- rep1(C, "the hand-calculated results are checked in public code repository: `tests/test_U30_examples.R`.", "the expected results are checked in the public code repository: `tests/test_U30_examples.R`.", "S11.3（U30 合成示例的说明）")
# ---------- 第 3 行 ----------
C <- rep1(C, "Supplementary File 1, draft v11b (U51, 3 November 2026).", "Supplementary File 1, draft v12 (U59, 4 November 2026).", "第 3 行（版本名）")
# ---------- S2.2 ----------
C <- rep1(C, "this draft is `ms-draft-v11b-pre`.", "this draft is `ms-draft-v12-pre`.", "S2.2（本稿）")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
c11b <- git1("rev-parse", "--short", "ms-draft-v11b-pre^{commit}"); d11b <- git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", "ms-draft-v11b-pre^{commit}")
k11 <- one(startsWith(C, "| `ms-draft-v11b-pre` | this draft | ")); old11 <- C[k11]
ROWS <- c(sprintf("| `ms-draft-v11b-pre` | %s | %s | Draft v11b |", c11b, d11b), sprintf("| `ms-draft-v12-pre` | this draft | %s | Draft v12 (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
stopifnot(!startsWith(C[k11 + 1], "|")); C <- c(C[seq_len(k11 - 1)], ROWS, C[(k11 + 1):length(C)]); LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old11, paste(ROWS, collapse = " ／ "))
# ---------- 导读：同 U51 ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U59_guide_targets.txt"), useBytes = TRUE)
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v11b 的导读只差页码
PF <- if (PAGES) file.path("output_safe", "U59_docx_pages.txt") else file.path("output_safe", "U51_docx_pages.txt")   # 第 1 遍从 v11b 最后量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
gold <- C[q0:(q1 - 2)]; C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
for (i in which(gold != GD)) LOG[nrow(LOG) + 1, ] <- list("导读页码", gold[i], GD[i])
# ---------- 核对、写出与读回 ----------
stopifnot(!any(grepl(HANX, C)), !any(grepl(HANX, A)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("draft v11b \\(U51|draft v11 and to sections|rather than not flagged|hand-calculated", C)),
  sum(grepl("Results, Q1, paragraphs 1–3", C, fixed = TRUE)) == 1, sum(grepl("Results, Q2, paragraphs 1–2", C, fixed = TRUE)) == 2, sum(grepl("figures_v10/", C, fixed = TRUE)) == 4)
writeLines(C, file.path(MS, "supplement_v12.md"), useBytes = TRUE); writeLines(A, file.path(MS, "online_archive_v12.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v12.md")), C), identical(rd(file.path(MS, "online_archive_v12.md")), A), md5(file.path(MS, "online_archive_v12.md")) == md5(file.path(MS, "online_archive_v11b.md")))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD), file.path(OB, "U59_supp_record.rds"))                 # 供 R/U59_v8h_check.R（v11b → v12 的逐行核对）
writeLines(c("# U59：补充材料 v11b → v12；在线档案只换文件名（R/U59_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), PF), "",
  sprintf("- supplement_v12.md %d 行（MD5 %s）", length(C), md5(file.path(MS, "supplement_v12.md"))),
  sprintf("- online_archive_v12.md（MD5 %s）与 v11b 逐字节相同；正文 manuscript_v12.md（MD5 %s）由 R/U59_text.R 写出", md5(file.path(MS, "online_archive_v12.md")), md5(file.path(MS, "manuscript_v12.md"))),
  "- 两份文件写出后都读回，与内存中的内容逐行相同",
  sprintf("- S2.2 表末 v11b 一行的提交与日期读自仓库（tag ms-draft-v11b-pre：%s，%s；v11b 中「this draft」一行写的是生成日 2026-11-03）", c11b, d11b), "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, gsub("|", "/", LOG$old, fixed = TRUE), gsub("|", "/", LOG$new, fixed = TRUE)), "", "S2.2 表末的行：", "", ROWS),
  file.path("output_safe", "U59_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v12.md %d lines; edits %d; pages from %s\n", length(C), nrow(LOG), PF))
