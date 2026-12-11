# ============================================================
# U51（R20b，R20 补充 02 第 1、2 节）：补充材料 v11 → manuscript/supplement_v11b.md；正文与在线档案 v11 → manuscript_v11b.md、online_archive_v11b.md（内容不变，只换文件名）；记录 → output_safe/U51_supplement.md
#   底稿：supplement_v11.md、manuscript_v11.md、online_archive_v11.md（与 tag ms-draft-v11-pre 相同，断言）。改动：
#   S1：R/U51_checklists.R 新出的 manuscript/_supp_parts/U51_S1_checklist.md 与 R18b 的 U48_S1_checklist.md 相比只差 3 行（S1 的说明 draft v9b → draft v11；STROBE 16(a)、16(c) 的
#     「Results, Q2, paragraphs 1–3」→「paragraphs 1–2」），这 3 行在补充材料中各恰好出现一次，换成新行；第 3 行的版本名；S2.2 的本稿一句与表末 tag 行；导读页码（同 U50）
#   运行：Rscript --vanilla R/U51_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v11b_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v11-pre", "--", "manuscript/supplement_v11.md", "manuscript/online_archive_v11.md", "manuscript/manuscript_v11.md")) == 0)
C <- rd(file.path(MS, "supplement_v11.md")); A <- rd(file.path(MS, "online_archive_v11.md")); M <- rd(file.path(MS, "manuscript_v11.md"))
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
# ---------- S1：与新出的清单一致 ----------
S1O <- rd(file.path(MS, "_supp_parts", "U48_S1_checklist.md")); S1N <- rd(file.path(MS, "_supp_parts", "U51_S1_checklist.md"))
stopifnot(length(S1O) == length(S1N)); dS <- which(S1O != S1N); stopifnot(length(dS) == 3)
stopifnot(grepl("Locations refer to sections of draft v11 ", S1N[dS[1]], fixed = TRUE), startsWith(S1N[dS[2]], "| STROBE 16(a) |"), startsWith(S1N[dS[3]], "| STROBE 16(c) |"),
  all(grepl("Results, Q2, paragraphs 1–2", S1N[dS[2:3]], fixed = TRUE)), sub("Results, Q2, paragraphs 1–2", "Results, Q2, paragraphs 1–3", S1N[dS[2]], fixed = TRUE) == S1O[dS[2]],
  sub("Results, Q2, paragraphs 1–2", "Results, Q2, paragraphs 1–3", S1N[dS[3]], fixed = TRUE) == S1O[dS[3]])
# 说明一行：补充材料自 v8c 起用美式拼写（analysed → analyzed），与清单生成器的输出差这一词，所以只替换其中的版本名；两格表格整行替换
C <- rep1(C, "Locations refer to sections of draft v9b and to sections of this file", "Locations refer to sections of draft v11 and to sections of this file", "S1（说明）")
stopifnot(identical(C[one(startsWith(C, "This section gives the locations of the completed STROBE checklist"))], gsub("analysed", "analyzed", S1N[dS[1]], fixed = TRUE)))
for (j in dS[2:3]) { k <- one(C == S1O[j]); LOG[nrow(LOG) + 1, ] <- list(sprintf("S1（%s）", sub("^[|] ([^|]+) [|].*$", "\\1", S1N[j])), S1O[j], S1N[j]); C[k] <- S1N[j] }
# ---------- 第 3 行 ----------
C <- rep1(C, "Supplementary File 1, draft v11 (U50, 3 November 2026).", "Supplementary File 1, draft v11b (U51, 3 November 2026).", "第 3 行（版本名）")
# ---------- S2.2 ----------
C <- rep1(C, "this draft is `ms-draft-v11-pre`.", "this draft is `ms-draft-v11b-pre`.", "S2.2（本稿）")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
c11 <- git1("rev-parse", "--short", "ms-draft-v11-pre^{commit}"); d11 <- git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", "ms-draft-v11-pre^{commit}")
k11 <- one(startsWith(C, "| `ms-draft-v11-pre` | this draft | ")); old11 <- C[k11]
ROWS <- c(sprintf("| `ms-draft-v11-pre` | %s | %s | Draft v11 |", c11, d11), sprintf("| `ms-draft-v11b-pre` | this draft | %s | Draft v11b (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
stopifnot(!startsWith(C[k11 + 1], "|")); C <- c(C[seq_len(k11 - 1)], ROWS, C[(k11 + 1):length(C)]); LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old11, paste(ROWS, collapse = " ／ "))
# ---------- 导读：同 U50 ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U51_guide_targets.txt"), useBytes = TRUE)
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v11 的导读只差页码
PF <- if (PAGES) file.path("output_safe", "U51_docx_pages.txt") else file.path("output_safe", "U50_docx_pages.txt")   # 第 1 遍从 v11 最后量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
gold <- C[q0:(q1 - 2)]; C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
for (i in which(gold != GD)) LOG[nrow(LOG) + 1, ] <- list("导读页码", gold[i], GD[i])
# ---------- 核对、写出与读回 ----------
stopifnot(!any(grepl(HANX, C)), !any(grepl(HANX, A)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("draft v11 \\(U50|Results, Q2, paragraphs 1–3|draft v9b and to sections", C)), sum(grepl("Results, Q1, paragraphs 1–3", C, fixed = TRUE)) == 1, sum(grepl("figures_v10/", C, fixed = TRUE)) == 4)
writeLines(C, file.path(MS, "supplement_v11b.md"), useBytes = TRUE); writeLines(A, file.path(MS, "online_archive_v11b.md"), useBytes = TRUE); writeLines(M, file.path(MS, "manuscript_v11b.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v11b.md")), C), identical(rd(file.path(MS, "online_archive_v11b.md")), A), identical(rd(file.path(MS, "manuscript_v11b.md")), M),
  md5(file.path(MS, "online_archive_v11b.md")) == md5(file.path(MS, "online_archive_v11.md")), md5(file.path(MS, "manuscript_v11b.md")) == md5(file.path(MS, "manuscript_v11.md")))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD), file.path(OB, "U51_supp_record.rds"))                 # 供 R/U51_v8h_check.R（v11 → v11b 的逐行核对）
writeLines(c("# U51：补充材料 v11 → v11b；正文与在线档案只换文件名（R/U51_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), PF), "",
  sprintf("- supplement_v11b.md %d 行（MD5 %s）", length(C), md5(file.path(MS, "supplement_v11b.md"))),
  sprintf("- manuscript_v11b.md（MD5 %s）与 v11 逐字节相同；online_archive_v11b.md（MD5 %s）与 v11 逐字节相同", md5(file.path(MS, "manuscript_v11b.md")), md5(file.path(MS, "online_archive_v11b.md"))),
  "- 三份文件写出后都读回，与内存中的内容逐行相同", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, gsub("|", "/", LOG$old, fixed = TRUE), gsub("|", "/", LOG$new, fixed = TRUE)), "", "S2.2 表末的行：", "", ROWS),
  file.path("output_safe", "U51_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v11b.md %d lines; edits %d; pages from %s\n", length(C), nrow(LOG), PF))
