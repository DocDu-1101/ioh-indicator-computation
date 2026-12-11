# ============================================================
# U50（R20，夜间总指令 J4 第 6 条）：补充材料 v10 → manuscript/supplement_v11.md；在线档案 v10 → online_archive_v11.md；记录 → output_safe/U50_supplement.md
#   J4：补充材料与在线档案只改版本名与 S2.2 的 tag 行。底稿 supplement_v10.md、online_archive_v10.md（与 tag ms-draft-v10-pre 相同，断言）
#   另：导读页码（同 R/U49_supplement.R：先核对 v10 的导读只差页码；第 1 遍取 v10 最后量得的页码 output_safe/U49_docx_pages.txt，--pages 时取 output_safe/U50_docx_pages.txt）
#   R20 补充 01 第 2 节：补充材料与在线档案中按编号引用正文文献的只有第 18–21 篇（不受换号影响），断言没有引用第 31–35 篇
#   图的路径不改（仍为 figures_v10；图不变）。写出后读回核对。运行：Rscript --vanilla R/U50_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v11_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v10-pre", "--", "manuscript/supplement_v10.md", "manuscript/online_archive_v10.md")) == 0)
C <- rd(file.path(MS, "supplement_v10.md")); A <- rd(file.path(MS, "online_archive_v10.md"))
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
mref <- function(x) as.integer(unlist(regmatches(x, gregexpr("(?<=reference )[0-9]+(?= of the main text)", x, perl = TRUE))))
stopifnot(all(mref(C) <= 30), all(mref(A) <= 30))                                                                     # 补充 01 第 2 节：不涉及换号的第 31–35 篇
# ---------- 第 3 行 ----------
C <- rep1(C, "Supplementary File 1, draft v10 (U49, 3 November 2026).", "Supplementary File 1, draft v11 (U50, 3 November 2026).", "第 3 行（版本名）")
# ---------- S2.2：本稿一句与表末的 tag 行 ----------
C <- rep1(C, "this draft is `ms-draft-v10-pre`.", "this draft is `ms-draft-v11-pre`.", "S2.2（本稿）")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
c10 <- git1("rev-parse", "--short", "ms-draft-v10-pre^{commit}"); d10 <- git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", "ms-draft-v10-pre^{commit}")
k10 <- one(startsWith(C, "| `ms-draft-v10-pre` | this draft | ")); old10 <- C[k10]
ROWS <- c(sprintf("| `ms-draft-v10-pre` | %s | %s | Draft v10 |", c10, d10), sprintf("| `ms-draft-v11-pre` | this draft | %s | Draft v11 (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
stopifnot(!startsWith(C[k10 + 1], "|")); C <- c(C[seq_len(k10 - 1)], ROWS, C[(k10 + 1):length(C)]); LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old10, paste(ROWS, collapse = " ／ "))
# ---------- 导读：同 U49 ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U50_guide_targets.txt"), useBytes = TRUE)
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v10 的导读只差页码
PF <- if (PAGES) file.path("output_safe", "U50_docx_pages.txt") else file.path("output_safe", "U49_docx_pages.txt")   # 第 1 遍从 v10 最后量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
gold <- C[q0:(q1 - 2)]; C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
for (i in which(gold != GD)) LOG[nrow(LOG) + 1, ] <- list("导读页码", gold[i], GD[i])
# ---------- 核对、写出与读回 ----------
stopifnot(!any(grepl(HANX, C)), !any(grepl(HANX, A)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("draft v10 \\(U49", C)), sum(grepl("figures_v10/", C, fixed = TRUE)) == 4)
writeLines(C, file.path(MS, "supplement_v11.md"), useBytes = TRUE); writeLines(A, file.path(MS, "online_archive_v11.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v11.md")), C), identical(rd(file.path(MS, "online_archive_v11.md")), A))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD), file.path(OB, "U50_supp_record.rds"))                 # 供 R/U50_v8h_check.R（v10 → v11 的逐行核对）
writeLines(c("# U50：补充材料与在线档案 v10 → v11（R/U50_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), PF), "",
  sprintf("- supplement_v11.md %d 行（MD5 %s）；online_archive_v11.md %d 行（MD5 %s，与 v10 逐字节相同：%s）", length(C), md5(file.path(MS, "supplement_v11.md")), length(A), md5(file.path(MS, "online_archive_v11.md")),
    identical(md5(file.path(MS, "online_archive_v11.md")), md5(file.path(MS, "online_archive_v10.md")))), "- 两份文件写出后都读回，与内存中的内容逐行相同",
  "- 按编号引用正文文献的只有第 18–21 篇，不受 R20 的换号影响（断言）", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, gsub("|", "/", LOG$old, fixed = TRUE), gsub("|", "/", LOG$new, fixed = TRUE)), "", "S2.2 表末的行：", "", ROWS),
  file.path("output_safe", "U50_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v11.md %d lines; online_archive_v11.md %d lines; edits %d; pages from %s\n", length(C), length(A), nrow(LOG), PF))
