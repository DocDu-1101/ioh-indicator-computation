# ============================================================
# U60（R22b 指令第 4 步）：补充材料 v12 → manuscript/supplement_v13.md；记录 → output_safe/U60_supplement.md（在线档案 v13 由 R/U60_archive.R 写出）
#   底稿：supplement_v12.md、online_archive_v12.md（与 tag ms-draft-v12-pre 相同，断言）；正文 manuscript_v13.md 由 R/U60_text.R 写出（MD5 断言）。改动（同 R/U59_supplement.R 的写法）：
#   1. 第 3 行「Supplementary File 1, draft v12 (U59, 4 November 2026).」→ draft v13 (U60, …)
#   2. S1 的说明一行「Locations refer to sections of draft v12」→ draft v13（S1 各格的段落定位不变：r22b 各小节段数与 r21 相同，见 output_safe/U60_text.md）
#   3. S2.2：本稿一句为 `ms-draft-v13-pre`；表末 v12 一行填入 tag 的提交号与日期（读自仓库：58ca5f1），加本稿一行 this draft；导读页码（同 U59）
#   在线档案：R22b 第 5 步的「AI 使用记录」，按补充 01、02 改为新增 A14 一节，由 R/U60_archive.R 写出；本脚本不再写在线档案
#   运行：Rscript --vanilla R/U60_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v13_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v12-pre", "--", "manuscript/supplement_v12.md", "manuscript/online_archive_v12.md")) == 0, md5(file.path(MS, "manuscript_v13.md")) == "521fbc611aebce36e0c1229a9df966bf")
C <- rd(file.path(MS, "supplement_v12.md")); A <- rd(file.path(MS, "online_archive_v12.md"))
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
C <- rep1(C, "Supplementary File 1, draft v12 (U59, 4 November 2026).", "Supplementary File 1, draft v13 (U60, 4 November 2026).", "第 3 行（版本名）")
C <- rep1(C, "Locations refer to sections of draft v12 and to sections of this file", "Locations refer to sections of draft v13 and to sections of this file", "S1（说明）")
C <- rep1(C, "this draft is `ms-draft-v12-pre`.", "this draft is `ms-draft-v13-pre`.", "S2.2（本稿）")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
c12 <- git1("rev-parse", "--short", "ms-draft-v12-pre^{commit}"); d12 <- git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", "ms-draft-v12-pre^{commit}"); stopifnot(c12 == "58ca5f1")
k12 <- one(startsWith(C, "| `ms-draft-v12-pre` | this draft | ")); old12 <- C[k12]
ROWS <- c(sprintf("| `ms-draft-v12-pre` | %s | %s | Draft v12 |", c12, d12), sprintf("| `ms-draft-v13-pre` | this draft | %s | Draft v13 (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
stopifnot(!startsWith(C[k12 + 1], "|")); C <- c(C[seq_len(k12 - 1)], ROWS, C[(k12 + 1):length(C)]); LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old12, paste(ROWS, collapse = " ／ "))
# ---------- 导读：同 U59（模板 U37_guide.md 与 U51 起的三处增改；页码取自 Word 的量度） ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U60_guide_targets.txt"), useBytes = TRUE)
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v12 的导读只差页码
PF <- if (PAGES) file.path("output_safe", "U60_docx_pages.txt") else file.path("output_safe", "U59_docx_pages.txt")   # 第 1 遍从 v12 最后量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
gold <- C[q0:(q1 - 2)]; C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
for (i in which(gold != GD)) LOG[nrow(LOG) + 1, ] <- list("导读页码", gold[i], GD[i])
# ---------- 核对、写出与读回 ----------
stopifnot(!any(grepl(HANX, C)), !any(grepl(HANX, A)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("draft v12 \\(U59|draft v12 and to sections|rather than not flagged|hand-calculated", C)),
  sum(grepl("Results, Q1, paragraphs 1–3", C, fixed = TRUE)) == 1, sum(grepl("Results, Q2, paragraphs 1–2", C, fixed = TRUE)) == 2, sum(grepl("figures_v10/", C, fixed = TRUE)) == 4)
# R22b 补充 01：在线档案 v13 改由 R/U60_archive.R 写出（v12 加 A14 与其目录行），这里不再写在线档案（以免覆盖）
writeLines(C, file.path(MS, "supplement_v13.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v13.md")), C))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD), file.path(OB, "U60_supp_record.rds"))                 # 供 R/U60_v8h_check.R（v12 → v13 的逐行核对）
writeLines(c("# U60：补充材料 v12 → v13；在线档案只换文件名（R/U60_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), PF), "",
  sprintf("- supplement_v13.md %d 行（MD5 %s）", length(C), md5(file.path(MS, "supplement_v13.md"))),
  sprintf("- 在线档案 v13 由 R/U60_archive.R 写出（v12 加 A14 与其目录行）；正文 manuscript_v13.md（MD5 %s）由 R/U60_text.R 写出", md5(file.path(MS, "manuscript_v13.md"))),
  "- 写出后读回，与内存中的内容逐行相同",
  "- 在线档案：R22b 第 5 步按补充 01、02 改为新增 A14，见 output_safe/U60_archive.md", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, gsub("|", "/", LOG$old, fixed = TRUE), gsub("|", "/", LOG$new, fixed = TRUE)), "", "S2.2 表末的行：", "", ROWS),
  file.path("output_safe", "U60_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v13.md %d lines; edits %d; pages from %s\n", length(C), nrow(LOG), PF))
