# ============================================================
# U64（R24 指令第 3 步）：补充材料 v14 → manuscript/supplement_v15.md；记录 → output_safe/U64_supplement.md（在线档案 v15 由 R/U64_archive.R 写出）
#   底稿：supplement_v14.md（与 tag ms-draft-v14b-pre 相同，断言；v14b 没有改补充材料）；正文 manuscript_v15.md 由 R/U64_text.R 写出（MD5 断言）。改动：
#   1. 第 3 行「Supplementary File 1, draft v14 (U62, 4 November 2026).」→ draft v15 (U64, 5 November 2026)；S1 的说明句「Locations refer to sections of draft v14」→ draft v15
#   2. S2.2：本稿一句为 `ms-draft-v15-pre`；表末 v14 一行填入 tag 的提交号与日期（读自仓库：233c659）；加 v14b 一行（d9becc0，"Declarations split into paragraphs; text unchanged"）；加本稿一行 this draft
#   3. 导读页码：同 U62（模板 U37_guide.md 与 U51 起的三处增改；页码取自 Word 的量度；第 1 遍用 v14 量得的页码）
#   其他文字不变（脚本断言：除登记的改动与 S2.2 新加的两行外，与 v14 逐行相同）
#   运行：Rscript --vanilla R/U64_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v15_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v14b-pre", "--", "manuscript/supplement_v14.md")) == 0, md5(file.path(MS, "supplement_v14.md")) == "8265cb1f165ed14668dc3dd407a5ebc5",
  md5(file.path(MS, "manuscript_v15.md")) == "13be7e7a6e37d1a084b5ac4c7ec752b5")
C <- rd(file.path(MS, "supplement_v14.md")); C14 <- C
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
# ---------- 1–2. 版本名与 S2.2 ----------
C <- rep1(C, "Supplementary File 1, draft v14 (U62, 4 November 2026).", "Supplementary File 1, draft v15 (U64, 5 November 2026).", "第 3 行（版本名）")
C <- rep1(C, "Locations refer to sections of draft v14 and to sections of this file", "Locations refer to sections of draft v15 and to sections of this file", "S1（说明句）")
C <- rep1(C, "this draft is `ms-draft-v14-pre`.", "this draft is `ms-draft-v15-pre`.", "S2.2（本稿）")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
cd <- function(tag) c(git1("rev-parse", "--short", paste0(tag, "^{commit}")), git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", paste0(tag, "^{commit}")))
c14 <- cd("ms-draft-v14-pre"); c14b <- cd("ms-draft-v14b-pre"); stopifnot(c14[1] == "233c659", c14b[1] == "d9becc0")
k14 <- one(startsWith(C, "| `ms-draft-v14-pre` | this draft | ")); old14 <- C[k14]
ROWS <- c(sprintf("| `ms-draft-v14-pre` | %s | %s | Draft v14 |", c14[1], c14[2]),
          sprintf("| `ms-draft-v14b-pre` | %s | %s | Draft v14b (Declarations split into paragraphs; text unchanged) |", c14b[1], c14b[2]),
          sprintf("| `ms-draft-v15-pre` | this draft | %s | Draft v15 (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
stopifnot(!startsWith(C[k14 + 1], "|")); C <- c(C[seq_len(k14 - 1)], ROWS, C[(k14 + 1):length(C)]); LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old14, paste(ROWS, collapse = " ／ "))
# ---------- 3. 导读：同 U62（模板 U37_guide.md 与 U51 起的三处增改；页码取自 Word 的量度） ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U64_guide_targets.txt"), useBytes = TRUE)
stopifnot(identical(tg, rd(file.path(MS, "_v14_build", "U62_guide_targets.txt"))))                      # 导读的目标与 v14 相同
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v14 的导读只差页码
PF <- if (PAGES) file.path("output_safe", "U64_docx_pages.txt") else file.path("output_safe", "U62_docx_pages.txt")   # 第 1 遍从 v14 最后量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
gold <- C[q0:(q1 - 2)]; C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
for (i in which(gold != GD)) LOG[nrow(LOG) + 1, ] <- list("导读页码", gold[i], GD[i])
# ---------- 核对、写出与读回 ----------
stopifnot(length(C) == length(C14) + 2L, !any(grepl(HANX, C)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("draft v14 \\(U62|draft v14 and to sections", C)),
  sum(grepl("figures_v10/", C, fixed = TRUE)) == 4, sum(startsWith(C, "*Note.* ")) == 10)
# 除登记的改动外逐行相同（v14 的第 k14 行之后多出两行）
mp <- c(seq_len(k14), (k14 + 1):length(C14) + 2L); dif <- which(C[mp] != C14)
exp_l <- c(3L, which(C14 == old14), grep("Locations refer to sections of draft v14", C14, fixed = TRUE), grep("this draft is `ms-draft-v14-pre`.", C14, fixed = TRUE), (q0:(q1 - 2))[gold != GD])
stopifnot(all(dif %in% exp_l))
writeLines(C, file.path(MS, "supplement_v15.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v15.md")), C))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD), file.path(OB, "U64_supp_record.rds"))                 # 供 R/U64_v8h_check.R（v14 → v15 的逐行核对）
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U64：补充材料 v14 → v15（R/U64_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), PF), "",
  sprintf("- supplement_v15.md %d 行（MD5 %s）", length(C), md5(file.path(MS, "supplement_v15.md"))),
  sprintf("- 正文 manuscript_v15.md（MD5 %s）由 R/U64_text.R 写出；在线档案 v15 由 R/U64_archive.R 写出", md5(file.path(MS, "manuscript_v15.md"))),
  "- 写出后读回，与内存中的内容逐行相同；除下表登记的改动与 S2.2 新加的两行外，与 v14 逐行相同", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, esc(LOG$old), esc(LOG$new)), "", "S2.2 表末的行：", "", ROWS),
  file.path("output_safe", "U64_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v15.md %d lines; edits %d; pages from %s\n", length(C), nrow(LOG), PF))
