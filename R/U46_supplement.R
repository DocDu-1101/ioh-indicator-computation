# ============================================================
# U46（R18 组装，指令第 4 节）：补充材料 v9 与在线档案 v9 → manuscript/supplement_v9.md、manuscript/online_archive_v9.md；改动记录 → output_safe/U46_supplement.md
#   底稿：v8c 的 md 源文件（MD5 断言，与 tag ms-draft-v8c-pre 相同；组装版 _v8c_build/*_build.md 由它生成）。依次读入：
#   R/U46_supp_lib.R（读入、辅助函数、T1–T5 与填写值）→ R/U46_supp_s1.R（S1：U42 的数字）→ R/U46_supp_s4.R（S4：U41b）→ R/U46_supp_s5.R（S5–S7、S10、S11）；
#   本脚本做在线档案的 S8（A13）、S9（S1.2 的 U41、U42、U44）、A12.17 的行号注、各小节开头的 U42 注、S13（导读与档案开头的清单）、第 3 行的版本名，
#   以及 output_safe/U41b_U35_cluster_bootstrap.md 的替换（原文件先另存为 _preU42.md）
#   新写的英文：manuscript/_supp_parts/U46_additions.md；导读页码两遍生成（同 U37、U38）：先不带参数运行、生成 docx 并由 Word 取页码，再带 --pages 运行
#   运行：Rscript --vanilla R/U46_supplement.R [--pages]
# ============================================================
source("R/U46_supp_lib.R")
PAGES <- "--pages" %in% commandArgs(TRUE)
C <- rd(file.path(MS, "supplement_v8c.md")); A <- rd(file.path(MS, "online_archive_v8c.md"))
source("R/U46_supp_s1.R"); source("R/U46_supp_s4.R"); source("R/U46_supp_s5.R")
# ---------- S8：在线档案 A13 ----------
coh7 <- function(h) { m <- sub("^### ", "", h); stopifnot(m %in% names(COHN)); sprintf("**%s**", COHN[[m]]) }
code_after <- function(i) { a <- which(seq_along(UX) > i & startsWith(UX, "```"))[1:2]; stopifnot(!anyNA(a)); UX[a[1]:a[2]] }
t2s <- tin("## 2. "); stopifnot(length(t2s) == 3)
kS <- one(UX, startsWith(UX, "**遮挡表的 SHA-256**")); stopifnot(kS > t2s[3])
H7 <- which(startsWith(UX, "### ") & seq_along(UX) > one(UX, startsWith(UX, "## 7. ")) & seq_along(UX) < one(UX, startsWith(UX, "## 8. "))); stopifnot(length(H7) == 3)
P7 <- unlist(lapply(H7, function(h) { t <- tinI(h); stopifnot(length(t) == 2); c(cap(coh7(UX[h])), cap("*Classification at each limit (cases)*"), tab(t[1]), cap("*Case-by-case transitions (5-minute limit as base)*"), tab(t[2])) }))
t13 <- tin("## 13. "); stopifnot(length(t13) == 2)
RL <- "- 重试与续跑：第 1 次运行 1 次尝试，第 2 次运行 1 次尝试；失败的尝试 0 次（原因见各次日志 `output_safe/U44_runs/logs/`）。"; stopifnot(sum(UX == RL) == 1)
k14 <- one(UX, startsWith(UX, "## 14. "))
stopifnot(UX[k14 + 2] == "- 遮挡表与结果文件的 SHA-256（`hashes.txt`，72 个文件）全部相同：是", UX[k14 + 3] == "- `U44_results.md` 从第二行起逐字节相同：是；精确数版从第二行起逐字节相同：是",
          startsWith(UX[k14 + 4], "- 遮挡表与结果文件的 SHA-256（`derived_local/U44/<运行>/<队列>/csv/`，不进 git）："))
A13 <- c(blk("A13_HEAD"), "", blk("A13_1"), cap("*Program checks by scenario*"), tab(t2s[1]), cap("*Reproduction of reported numbers by Panel B (stop condition)*"), tab(t2s[2]),
  cap("*Further program checks*"), tab(t2s[3]), "", blk("A13_SHA"), "", code_after(kS), "",
  blk("A13_2"), by4(3), "", blk("A13_3"), tab(a5), "", blk("A13_4"), P7, "", blk("A13_5"), tab(tin("### 11.2 ")), "",
  blk("A13_6"), cap("*Each attempt (exit code 0 = completed; any other non-zero exit code = a random error of the local R, resumed from a checkpoint; new checkpoints = checkpoint files written by that attempt)*"), tab(t13[1]),
  "- Retries and restarts: run 1, 1 attempt; run 2, 1 attempt; failed attempts: 0 (reasons in the log of each attempt, `output_safe/U44_runs/logs/`).",
  cap("*Time and peak memory of each step (steps recorded in the last attempt; on restart from a checkpoint, completed steps count only the time to read them back; peak = maximum memory used by R according to gc)*"), tab(t13[2]),
  "", blk("A13_6_CMP"), "- SHA-256 of the mask-table and result files (`derived_local/U44/<run>/<cohort>/csv/`, not in git):", "", code_after(k14 + 4), "", blk("A13_7"), "")
stopifnot(!any(grepl(HANX, A13)))
A <- c(A, "", A13); logx("S8", "archive", "## A13.", "(new section at the end)", sprintf("%d lines", length(A13)))
# ---------- S9：S1.2 的 U41、U42、U44（接在 U35 一笔之后） ----------
R12 <- blk("S12_ROWS"); stopifnot(length(R12) == 3, all(startsWith(R12, "| 2026-1")), all(lengths(strsplit(R12, " | ", fixed = TRUE)) == 4), !any(grepl(HANX, R12)))
k35 <- one(A, startsWith(A, "| 2026-10-25 | [U35: database-wide BP-03 pass rates under different implementations")); stopifnot(startsWith(A[k35 + 1], "| ") == FALSE)
A <- ins(A, k35, R12); logx("S9", "archive", encl(A, k35), "(after the U35 entry of the complete deviation log)", "U41, U42 and U44 entries")
# ---------- A12.17 的行号注（C3–C7 原文不改；C8、C9 的生成时间行不改） ----------
a17 <- one(A, startsWith(A, "### A12.17 ")); e17 <- sec_end(A, a17, 3)
bb2 <- one(A[a17:e17], startsWith(A[a17:e17], "#### B2. Code path of the assignment to minutes")) + a17 - 1; bb3 <- one(A[a17:e17], startsWith(A[a17:e17], "#### B3. ")) + a17 - 1
stopifnot(any(grepl("`R/U28_lib_m.R` line 64:", A[bb2:bb3], fixed = TRUE)), !nzchar(A[bb3 - 1]))
A <- ins(A, bb3 - 1, c(blk("NOTE_A1217"), "")); logx("S1-C3-C7", "archive", A[a17], "(after B2: code path of the assignment to minutes)", blk("NOTE_A1217"))
# ---------- 有数字被替换的小节开头加注（S1） ----------
NU <- blk("NOTE_U42_SECTION")
for (h in SECC) { i <- one(C, C == h); C <- ins(C, i, c("", NU)); logx("S1-note", "supplement", h, "(start of section)", NU) }
for (h in SECA) { i <- one(A, A == h); A <- ins(A, i, c("", NU)); logx("S1-note", "archive", h, "(start of section)", NU) }
# ---------- 第 3 行与档案开头的清单（S13） ----------
C <- edit1(C, "Supplementary File 1, draft v8c (U38, 27 October 2026).", "Supplementary File 1, draft v9 (U46, 1 November 2026).", "S13", "supplement")
kl <- one(A, startsWith(A, "- changed for draft v8c: "))
A <- ins(A, kl, "- added for draft v9: the deviation-log entries for U41, U42 and U44 (A2, S1.2); A13, further tables and records of the record-masking stress test (U44, post hoc); notes where five-minute-median values were updated after the correction described in Supplementary Material S2 (A8.1, A8.3) and on the corrected code line numbers (A12.17); and pointers to the patient-level cluster bootstrap intervals (A8.7, S1.2).")
k12 <- one(A, A == "Section A12, added for draft v8b (27 October 2026), keeps the section, table and figure numbers of Supplementary File 1 of draft v8.")
A <- ins(A, k12, c("", "Section A13, added for draft v9 (1 November 2026), uses the numbering of Supplementary File 1 of draft v9.")); logx("S13", "archive", "# Supplementary File 2", "(opening list)", "draft v9 items; numbering of A13")
# ---------- 导读（S13）：U37 的模板加 S2.8、S11.6d、S11.8 与 A13；页码两遍生成 ----------
GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table S11.6d, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table S11.6d.}; {p:Figure S11.6a.} |")
kg <- one(GD, startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- ins(GD, kg, "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |")
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U46_guide_targets.txt"), useBytes = TRUE)
pg <- if (PAGES) { P <- read.delim(file.path("output_safe", "U46_docx_pages.txt"), header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); setNames(P$p, P$t) } else NULL
for (t in tg) GD <- gsub(paste0("{p:", t, "}"), if (PAGES) { stopifnot(grepl("^[0-9]+$", pg[[t]])); paste0("p. ", pg[[t]]) } else "p. 000", GD, fixed = TRUE)
q0 <- one(C, C == "## Guide to the Supplementary Material"); q1 <- one(C, grepl("^## S1[.] ", C)); C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
# ---------- 图的路径（图由 R/U46_figures.R 写到 figures_v9） ----------
for (f in c("FigureS10_5a", "FigureS11_1a", "FigureS11_6a", "FigureS12_1a")) C <- edit1(C, sprintf("![](../manuscript/figures_v8c/%s.png)", f), sprintf("![](../manuscript/figures_v9/%s.png)", f), "S2-fig", "supplement")
# ---------- 核对与写出 ----------
dbl <- function(x) { while (any(!nzchar(x[-1]) & !nzchar(x[-length(x)]))) { d <- which(!nzchar(x[-1]) & !nzchar(x[-length(x)]))[1]; x <- x[-d] }; x }
C <- dbl(C); A <- dbl(A)
stopifnot(!any(grepl(HANX, C)), !any(grepl(HANX, A)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, sum(startsWith(C, "### S2.8 ")) == 1, sum(startsWith(C, "### S11.8 ")) == 1,
          sum(startsWith(C, "**Table S11.6d. ")) == 1, sum(startsWith(A, "## A13. ")) == 1, !any(grepl("figures_v8c/", C, fixed = TRUE)), !any(grepl("\\[(N|R|n|pct|M3|VDB|MOVER)_[A-Za-z_]+\\]", c(C, A))))
writeLines(C, file.path(MS, "supplement_v9.md"), useBytes = TRUE); writeLines(A, file.path(MS, "online_archive_v9.md"), useBytes = TRUE)
# ---------- output_safe/U41b_U35_cluster_bootstrap.md：换成更正后的版本（草稿去掉第一行的注释；原文件先另存） ----------
UF <- "output_safe/U41b_U35_cluster_bootstrap.md"; UP <- "output_safe/U41b_U35_cluster_bootstrap_preU42.md"; DR <- rd(file.path(PP, "U41b_twin_run_section_draft.md")); stopifnot(startsWith(DR[1], "<!--"))
if (md5(UF) == "3769ae45372ad143779811c2cfb9746c") { if (!file.exists(UP)) stopifnot(file.copy(UF, UP)); stopifnot(md5(UP) == "3769ae45372ad143779811c2cfb9746c"); writeLines(DR[-1], UF, useBytes = TRUE)
} else stopifnot(identical(rd(UF), DR[-1]), md5(UP) == "3769ae45372ad143779811c2cfb9746c")
# ---------- 记录 ----------
saveRDS(list(EDITS = EDITS, AM = AM, BM = BM, SECC = SECC, SECA = SECA, FILL = FILL, FILL5 = FILL5, FILL4 = FILL4, S118 = S118, A13 = A13, BOX = BOX, T6D = T6D, GD = GD), file.path(OB, "U46_supp_record.rds"))
tb <- table(EDITS$part)
writeLines(c("# U46：补充材料 v9 与在线档案 v9 的改动记录（R/U46_supplement.R 自动生成）", "",
  sprintf("生成：%s；%s", format(Sys.time(), "%Y-%m-%d %H:%M"), if (PAGES) "导读页码已填写" else "导读页码为占位 p. 000"), "",
  sprintf("- 底稿：manuscript/supplement_v8c.md（MD5 %s）、online_archive_v8c.md（MD5 %s），与 tag ms-draft-v8c-pre 相同", IN[[1]], IN[[2]]),
  sprintf("- 新写的英文：manuscript/_supp_parts/U46_additions.md（MD5 %s）；T1–T5：R18_英文文本_20261101.md（MD5 %s）", md5(file.path(PP, "U46_additions.md")), IN[[3]]),
  sprintf("- 结果：supplement_v9.md %d 行（MD5 %s）；online_archive_v9.md %d 行（MD5 %s）", length(C), md5(file.path(MS, "supplement_v9.md")), length(A), md5(file.path(MS, "online_archive_v9.md"))), "",
  "## 各部分的改动数", "", "| 部分 | 处数 |", "|---|---|", sprintf("| %s | %d |", names(tb), as.integer(tb)), "",
  "## S1 A 部分：模块 M 的 105 格（v8c 行号；原值 → 新值）", "", "| 源表 | v8c 行 | 行标签 | 列 | 原值 | 新值 |", "|---|---|---|---|---|---|",
  sprintf("| %s | %d | %s | %s | %s | %s |", AM$src, AM$line_v8c, AM$label, AM$col, AM$old, AM$new), "",
  "## S1 B 部分：53 行（源文件行号 → v8c 中的位置；上下文 = 前后连续相同的行数；候选 = 逐字相同的行数）", "", "| 源文件 | 源行 | 文件 | v8c 行 | 上下文 | 候选 |", "|---|---|---|---|---|---|",
  sprintf("| %s | %d | %s | %d | %d | %d |", BM$src, BM$line_src, BM$doc, BM$line_v8c, BM$context, BM$n_cand), "",
  "## 加了 U42 注的小节", "", paste0("- ", c(SECC, SECA)), "",
  "## 填写的值", "", sprintf("- T2：%s", paste(sprintf("[%s] %s", names(FILL), FILL), collapse = "；")), sprintf("- T5：%s", paste(sprintf("[%s] %s", names(FILL5), FILL5), collapse = "；")), sprintf("- T4：%s", FILL4), "",
  "## 其余改动（部分、位置、原文 → 新文；长文只记摘要）", "", "| 部分 | 文件 | 位置 | 原 | 新 |", "|---|---|---|---|---|",
  with(EDITS[!EDITS$part %in% c("S1-A", "S1-B"), ], sprintf("| %s | %s | %s | %s | %s |", part, doc, substr(gsub("|", "/", where, fixed = TRUE), 1, 90), substr(gsub("|", "/", old, fixed = TRUE), 1, 160), substr(gsub("|", "/", new, fixed = TRUE), 1, 160)))),
  file.path("output_safe", "U46_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v9.md %d lines; online_archive_v9.md %d lines; edits %s; guide %s\n", length(C), length(A), paste(names(tb), tb, collapse = ", "), if (PAGES) "filled" else "placeholders"))
