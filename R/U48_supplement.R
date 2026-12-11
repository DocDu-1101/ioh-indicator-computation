# ============================================================
# U48（R18b，补充 02 第 1 节第 3–6 条与第 3 节）：补充材料 v9 → manuscript/supplement_v9b.md；在线档案 v9 → online_archive_v9b.md（内容不变，只换版本名）；记录 → output_safe/U48_supplement.md
#   底稿：manuscript/supplement_v9.md、online_archive_v9.md（与 tag ms-draft-v9-pre 相同，断言）。改动：
#   第 3 条 S11.8 末句；第 4 条 表 S11.6d 改名为 Table E（表题、S11.6 的表注、导读）；第 5 条 S2.2：原来写「this draft, v8c」的一句改为本稿，表格末尾补 ms-draft-v8c-pre 之后的 tag
#   （提交与日期由 git 读出，按提交时间排序；说明只写事实）；第 6 条 S2.8 加一句（逐字）；第 3 行的版本名；导读页码两遍生成（同 U46）
#   写出后读回核对。运行：Rscript --vanilla R/U48_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v9b_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v9-pre", "--", "manuscript/supplement_v9.md", "manuscript/online_archive_v9.md")) == 0)
C <- rd(file.path(MS, "supplement_v9.md")); A <- rd(file.path(MS, "online_archive_v9.md"))
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("定位不唯一：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
# ---------- 第 3 行 ----------
C <- rep1(C, "Supplementary File 1, draft v9 (U46, 1 November 2026).", "Supplementary File 1, draft v9b (U48, 2 November 2026).", "第 3 行（版本名）")
# ---------- 第 3 条：S11.8 末句 ----------
C <- rep1(C, "**Tables.** S11.8a to S11.8h, as listed in the assembly instruction.", "Tables S11.8a to S11.8h follow.", "补充 02 第 1 节第 3 条")
# ---------- 第 4 条：Table S11.6d → Table E ----------
C <- rep1(C, "**Table S11.6d. Intervals that treat operations as independent", "**Table E. Intervals that treat operations as independent", "补充 02 第 1 节第 4 条（表题）")
C <- rep1(C, "are compared with them in Table S11.6d.", "are compared with them in Table E.", "补充 02 第 1 节第 4 条（S11.6 的表注）")
stopifnot(sum(grepl("S11.6d", C, fixed = TRUE)) == 1, !any(grepl("S11.6d", A, fixed = TRUE)))   # 余下一处在导读中，导读在下面重建
# ---------- 第 6 条：S2.8 ----------
C <- rep1(C, "Two independent runs produced byte-identical files.", "Two independent runs produced byte-identical files. A third run from a clean copy of the tagged code reproduced the same files byte for byte (tag u47-repro-r1).", "补充 02 第 1 节第 6 条")
# ---------- 第 5 条：S2.2 ----------
C <- rep1(C, "and `ms-draft-v8c-pre` (this draft, v8c).", "and `ms-draft-v8c-pre` (ec9724d, draft v8c). Tags added after draft v8c are the last rows of the table below; this draft is `ms-draft-v9b-pre`.", "补充 02 第 1 节第 5 条（原「this draft, v8c」）")
stopifnot(system2("git", c("rev-parse", "--short", "ms-draft-v8c-pre^{commit}"), stdout = TRUE) == "ec9724d")
MEAN <- c(`u41-acceptance-r1` = "Post hoc acceptance test U41 A: frozen functions run on 20 synthetic cases",
  `u41b-cluster-r1` = "Post hoc U41 B: patient-level cluster bootstrap of the database-wide pass rates (U35)",
  `u42-d3fix-code-r1` = "Correction of one function of the five-minute median branch (Supplementary Material S2.8)",
  `u43-r1` = "Post hoc feasibility counts for the record-masking stress test (exposure data only, no masking)",
  `u42-d3fix-r1` = "Reruns after the correction completed; outcome results byte-identical",
  `u44-code-dev-r1` = "Record-masking stress test: code and synthetic tests",
  `u44-devrun-r1` = "Record-masking stress test: development-set trial (program checks and run times only)",
  `u44-plan-r1` = "Record-masking stress test: plan frozen (protocol/U44_plan.md)",
  `u44-present-r1` = "Record-masking stress test: presentation commitment committed before any result",
  `u44-prereal-r1` = "Record-masking stress test: formal driver completed, before the formal runs",
  `u44-r1` = "Record-masking stress test: two independent formal runs, byte-identical",
  `u45-release-r4` = "Draft public code package r4 (prepared locally, not released)",
  `ms-draft-v9-pre` = "Draft v9",
  `u47-repro-r1` = "Record-masking stress test reproduced from a clean copy of tag u44-r1, byte-identical")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
TG <- data.frame(tag = names(MEAN), ct = vapply(names(MEAN), function(t) as.numeric(git1("log", "-1", "--format=%ct", paste0(t, "^{commit}"))), 0),
  commit = vapply(names(MEAN), function(t) git1("rev-parse", "--short", paste0(t, "^{commit}")), ""), date = vapply(names(MEAN), function(t) git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", paste0(t, "^{commit}")), ""), stringsAsFactors = FALSE)
TG <- TG[order(TG$ct), ]
ROWS <- c(sprintf("| `%s` | %s | %s | %s |", TG$tag, TG$commit, TG$date, MEAN[TG$tag]), sprintf("| `ms-draft-v9b-pre` | this draft | %s | Draft v9b (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
kr <- one(startsWith(C, "| `v3-real-r1` | 0ccd810 | 2026-10-23 | Confirmation analyses: two independent real runs |")); stopifnot(!startsWith(C[kr + 1], "|"))
C <- c(C[seq_len(kr)], ROWS, C[(kr + 1):length(C)]); LOG[nrow(LOG) + 1, ] <- list("补充 02 第 1 节第 5 条（S2.2 表末加行）", "(v3-real-r1 一行之后)", paste(TG$tag, collapse = "、"))
# ---------- 补充 02 第 1 节第 7 条：S1 的位置按 r18b 的段落（与 R/U48_checklists.R 相同的 6 处；逐行核对原值） ----------
S1N <- readLines(file.path(MS, "_supp_parts", "U48_S1_checklist.md"), encoding = "UTF-8", warn = FALSE); S1O <- readLines(file.path(MS, "_supp_parts", "U36_S1_checklist.md"), encoding = "UTF-8", warn = FALSE)
for (it in c("STROBE 9", "STROBE 17", "STROBE 19", "STROBE 20", "STROBE 21", "RECORD 19.1")) {
  pre <- paste0("| ", it, " |"); o <- S1O[startsWith(S1O, pre)]; n <- S1N[startsWith(S1N, pre)]; stopifnot(length(o) == 1, length(n) == 1, o != n)
  lo <- sub("^.*\\| ([^|]+) \\|$", "\\1", o); ln <- sub("^.*\\| ([^|]+) \\|$", "\\1", n); k <- one(startsWith(C, pre)); stopifnot(endsWith(C[k], paste0("| ", lo, " |")))
  C[k] <- sub(paste0("| ", lo, " |"), paste0("| ", ln, " |"), C[k], fixed = TRUE); LOG[nrow(LOG) + 1, ] <- list(sprintf("补充 02 第 1 节第 7 条（S1：%s）", it), lo, ln) }
C <- rep1(C, "Locations refer to sections of draft v8 and to sections of this file", "Locations refer to sections of draft v9b and to sections of this file", "补充 02 第 1 节第 7 条（S1 的说明）")
# ---------- 导读：同 U46（R/U46_supplement.R），表 S11.6d 的一行改为 Table E；页码两遍生成 ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U48_guide_targets.txt"), useBytes = TRUE)
pg <- if (PAGES) { P <- read.delim(file.path("output_safe", "U48_docx_pages.txt"), header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); setNames(P$p, P$t) } else NULL
for (t in tg) GD <- gsub(paste0("{p:", t, "}"), if (PAGES) { stopifnot(grepl("^[0-9]+$", pg[[t]])); paste0("p. ", pg[[t]]) } else "p. 000", GD, fixed = TRUE)
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C)); C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
# ---------- 图的路径：v9 的图不变（U48 不重画） ----------
stopifnot(sum(grepl("figures_v9/", C, fixed = TRUE)) == 4)
# ---------- 核对、写出与读回 ----------
stopifnot(!any(grepl(HANX, C)), !any(grepl(HANX, A)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, sum(startsWith(C, "**Table E. ")) == 1, !any(grepl("S11.6d|assembly instruction|this draft, v8c", C)))
writeLines(C, file.path(MS, "supplement_v9b.md"), useBytes = TRUE); writeLines(A, file.path(MS, "online_archive_v9b.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v9b.md")), C), identical(rd(file.path(MS, "online_archive_v9b.md")), A))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD), file.path(OB, "U48_supp_record.rds"))                 # 供 R/U48_v8h_check.R（v9 → v9b 的逐行核对）
writeLines(c("# U48：补充材料与在线档案 v9 → v9b（R/U48_supplement.R 自动生成）", "", sprintf("生成：%s；%s", format(Sys.time(), "%Y-%m-%d %H:%M"), if (PAGES) "导读页码已填写" else "导读页码为占位 p. 000"), "",
  sprintf("- supplement_v9b.md %d 行（MD5 %s）；online_archive_v9b.md %d 行（MD5 %s，与 v9 逐字节相同：%s）", length(C), md5(file.path(MS, "supplement_v9b.md")), length(A), md5(file.path(MS, "online_archive_v9b.md")),
    identical(md5(file.path(MS, "online_archive_v9b.md")), md5(file.path(MS, "online_archive_v9.md")))), "- 两份文件写出后都读回，与内存中的内容逐行相同", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, gsub("|", "/", LOG$old, fixed = TRUE), gsub("|", "/", LOG$new, fixed = TRUE)), "", "S2.2 表末加的行：", "", ROWS),
  file.path("output_safe", "U48_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v9b.md %d lines; online_archive_v9b.md %d lines; edits %d; guide %s\n", length(C), length(A), nrow(LOG), if (PAGES) "filled" else "placeholders"))
