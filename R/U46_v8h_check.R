# ============================================================
# U46（R18 指令第 6 节第 2 项）：V8h（v8c → v9，补充材料与在线档案）→ output_safe/U46_v8h_check.md
#   同 R/U38_v8h_check.R 的思路，改为由 R/U46_supplement.R 的记录（manuscript/_v9_build/U46_supp_record.rds）判断：
#   1. v8c 中每一个非空行都逐字出现在 v9 的同一文件中，例外只能是登记过的改动所在的行：S1 A、B 部分与 C1、C2 的行，S11.6 表 B、表 C 的各行与表注（S4），
#      S11.7 的 Box S1 第 2 版（S5），S7 中 VitalDB 数据来源一行（S11），导读（页码与新行），第 3 行与图的路径，档案 S1.2 中 U35 一笔（加注）
#   2. v9 中新出现的行，都属于登记过的新文字（U46_additions.md 的各块、T1–T5、S11.8 与 A13 的表、S11.6d、Box 第 3 版、导读、注），或是第 1 项中被改的行改后的样子（数目相同）
#   运行：Rscript --vanilla R/U46_v8h_check.R
# ============================================================
source("R/U46_supp_lib.R")
REC <- readRDS(file.path(OB, "U46_supp_record.rds"))
C8 <- rd(file.path(MS, "supplement_v8c.md")); A8 <- rd(file.path(MS, "online_archive_v8c.md")); C9 <- rd(file.path(MS, "supplement_v9.md")); A9 <- rd(file.path(MS, "online_archive_v9.md"))
rng <- function(x, h, lev) { a <- one(x, startsWith(x, h)); a:sec_end(x, a, lev) }
# ---------- 1. v8c 中不再逐字出现的行，必须属于登记过的改动 ----------
i6 <- rng(C8, "### S11.6 ", 3); i7 <- rng(C8, "### S11.7 ", 3); g0 <- one(C8, C8 == "## Guide to the Supplementary Material"):(one(C8, grepl("^## S1[.] ", C8)) - 1)
EXPC <- unique(c(REC$AM$line_v8c, REC$BM$line_v8c[REC$BM$doc == "supplement"], grep("(discovery cohort 4,432, confirmation cohort 4,989", C8, fixed = TRUE),
  i6[grepl("^\\| [1-6][.] ", C8[i6]) | startsWith(C8[i6], "*95% CIs: Wilson for rates;")], i7[-1], g0, 3, grep("figures_v8c/", C8, fixed = TRUE),
  grep("^\\| Data source: VitalDB blood-pressure tracks \\|", C8)))
EXPA <- unique(c(REC$BM$line_v8c[REC$BM$doc == "archive"], grep("aggregation 186/102/246)", A8, fixed = TRUE), grep("^\\| 2026-10-25 \\| \\[U35: database-wide BP-03", A8)))
gone <- function(x8, x9) which(nzchar(x8) & !(x8 %in% x9))
GC <- gone(C8, C9); GA <- gone(A8, A9)
badC <- setdiff(GC, EXPC); badA <- setdiff(GA, EXPA)
# ---------- 2. v9 中新出现的行，必须属于登记过的新文字，或是被改的行改后的样子 ----------
blkids <- unique(sub("^@@", "", AD[startsWith(AD, "@@") & AD != "@@END"]))
NEWTXT <- unique(c(unlist(lapply(blkids, blk)), T1, fillph(T2, FILL), T3, REC$S118, REC$A13, REC$BOX, REC$T6D, REC$GD, sub("^", "- ", blk("NOTE_U41B")),
  "- added for draft v9: the deviation-log entries for U41, U42 and U44 (A2, S1.2); A13, further tables and records of the record-masking stress test (U44, post hoc); notes where five-minute-median values were updated after the correction described in Supplementary Material S2 (A8.1, A8.3) and on the corrected code line numbers (A12.17); and pointers to the patient-level cluster bootstrap intervals (A8.7, S1.2).",
  "Section A13, added for draft v9 (1 November 2026), uses the numbering of Supplementary File 1 of draft v9."))
newl <- function(x9, x8) which(nzchar(x9) & !(x9 %in% x8))
NC <- newl(C9, C8); NA9 <- newl(A9, A8)
modC <- NC[!(C9[NC] %in% NEWTXT)]; modA <- NA9[!(A9[NA9] %in% NEWTXT)]
okC <- length(badC) == 0 && length(modC) <= length(GC[GC %in% EXPC & !(GC %in% c(i7[-1], g0))])   # 改后的行可能与 v8c 中别处的行逐字相同（如更正后的 kappa 行），所以只要求不多于被改的行
okA <- length(badA) == 0 && length(modA) <= length(GA)
ok <- okC && okA
L <- c("# V8h（v8c → v9）：补充材料与在线档案的逐行核对（R/U46_v8h_check.R 自动生成）", "",
  sprintf("生成：%s。v8c：supplement_v8c.md（MD5 %s）、online_archive_v8c.md（MD5 %s）；v9：supplement_v9.md（MD5 %s）、online_archive_v9.md（MD5 %s）",
    format(Sys.time(), "%Y-%m-%d %H:%M"), md5(file.path(MS, "supplement_v8c.md")), md5(file.path(MS, "online_archive_v8c.md")), md5(file.path(MS, "supplement_v9.md")), md5(file.path(MS, "online_archive_v9.md"))), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  "| 文件 | v8c 非空行 | 不再逐字出现 | 其中属于登记过的改动 | 不属于（失败） | v9 新出现的行 | 其中为登记过的新文字 | 被改的行改后的样子 | 不多于被改的行 |", "|---|---|---|---|---|---|---|---|---|",
  sprintf("| 补充材料 | %d | %d | %d | %d | %d | %d | %d | %s |", sum(nzchar(C8)), length(GC), sum(GC %in% EXPC), length(badC), length(NC), length(NC) - length(modC), length(modC),
    sprintf("%s（被改的行 %d；其中 Box S1 第 2 版与导读整段替换，不计）", if (okC) "是" else "**否**", length(GC[GC %in% EXPC & !(GC %in% c(i7[-1], g0))]))),
  sprintf("| 在线档案 | %d | %d | %d | %d | %d | %d | %d | %s |", sum(nzchar(A8)), length(GA), sum(GA %in% EXPA), length(badA), length(NA9), length(NA9) - length(modA), length(modA), if (okA) "是" else "**否**"), "",
  if (length(badC) + length(badA)) c("不属于登记改动的行（v8c 行号）：", paste0("- 补充材料第 ", badC, " 行"), paste0("- 在线档案第 ", badA, " 行")) else "v8c 中不再逐字出现的行全部属于登记过的改动。")
writeLines(L, file.path("output_safe", "U46_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(v8c->v9) %s; supplement gone %d (bad %d), new %d (mod %d); archive gone %d (bad %d), new %d (mod %d)\n", if (ok) "PASS" else "FAIL", length(GC), length(badC), length(NC), length(modC), length(GA), length(badA), length(NA9), length(modA)))
