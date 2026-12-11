# ============================================================
# U49（R19 第 2 节）：补充材料 v9b → manuscript/supplement_v10.md；在线档案 v9b → online_archive_v10.md；记录 → output_safe/U49_supplement.md
#   底稿：manuscript/supplement_v9b.md、online_archive_v9b.md（与 tag ms-draft-v9b-pre 相同，断言）。改动按 R19 指令（MD5 6a6cd32815cf91497736f7867c52a30a）第 2 节 S1–S11：
#   S1 表 S11.8c 中 S0、S1 各行的 MCSE 改为「—」，表注加一句；S2 表 S11.8c 表注的分母说明；S3 表 S11.8d 表注（R/U44_report.R 第 12、16–17 行：沿用分钟数与保留的读数
#   是每个病例先在其抽样上取均值、再跨病例取均值；H − Href 与 ∣H − Href∣ 是跨病例的中位数，表头已写 mean per case，只改表注）；S4–S6 S11.8 三段；S7、S8 S2.8 两段；
#   S9 S11.3–S11.6 的五句「registered results … unchanged」（这四节都有 r18 的 U42 更正注，所指的结果含中位数一侧）；S10 不改（tests/test_U30_examples.R 的期望值是手算的）；
#   S11 表 S11.4a Window start 行只改本研究一格（冻结代码 R/U28_lib_m.R 第 37–40 行：t >= spec_lo）
#   另：第 3 行的版本名；S2.2 的本稿一句与表末 tag 行；图的路径 figures_v9 → figures_v10（图不变，复制后核对 MD5）；导读页码（同 U48，起始页码取 v9b 定稿量得的页码）
#   在线档案：A13 中没有与 S1–S6 对应的表注（A13.7 的 U8、U9 与第 11 项是 U44 报告的译文，不改），内容不变，只换版本名（文件名）
#   写出后读回核对。运行：Rscript --vanilla R/U49_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v10_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v9b-pre", "--", "manuscript/supplement_v9b.md", "manuscript/online_archive_v9b.md")) == 0)
C <- rd(file.path(MS, "supplement_v9b.md")); A <- rd(file.path(MS, "online_archive_v9b.md")); C0 <- C
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
# ---------- 第 3 行 ----------
C <- rep1(C, "Supplementary File 1, draft v9b (U48, 2 November 2026).", "Supplementary File 1, draft v10 (U49, 3 November 2026).", "第 3 行（版本名）")
# ---------- S1：表 S11.8c 中 S0、S1 各行的 MCSE ----------
t0 <- one(startsWith(C, "**Table S11.8c. ")); t1 <- one(startsWith(C, "**Table S11.8d. ")); nS1 <- 0
for (i in (t0 + 1):(t1 - 1)) if (startsWith(C[i], "| S0 no masking |") || startsWith(C[i], "| S1 regular sampling, every ")) {
  cc <- strsplit(C[i], " | ", fixed = TRUE)[[1]]; stopifnot(length(cc) == 8, grepl(" \\([0-9]+[.][0-9]{2}\\)$", cc[5]))
  old <- cc[5]; cc[5] <- sub(" \\([0-9]+[.][0-9]{2}\\)$", " (—)", cc[5]); C[i] <- paste(cc, collapse = " | "); nS1 <- nS1 + 1
  LOG[nrow(LOG) + 1, ] <- list(sprintf("S1（表 S11.8c 第 %d 行）", i), old, cc[5]) }
stopifnot(nS1 == 18)   # 三个队列 × （S0 两行 + S1 四行）
# ---------- S1、S2：表 S11.8c 表注 ----------
C <- rep1(C, "*Denominators are fixed: all eligible reference cases for determinate, indeterminate, error and coverage proportions; reference-flagged cases for \"reference-flagged → not flagged regardless\"; reference-unflagged cases for \"reference-unflagged → flagged\". Error rate among determinate classifications: the sum over cases of the proportion of wrong definite classifications divided by the sum of the proportions of definite classifications.",
  "*Denominators are fixed: all eligible reference cases for determinate, indeterminate and coverage proportions; reference-flagged cases for \"reference-flagged → not flagged regardless\"; reference-unflagged cases for \"reference-unflagged → flagged\". Error rate among determinate classifications: the denominator is the masked replicates with a definite classification (the sum over cases of the proportion of wrong definite classifications divided by the sum of the proportions of definite classifications); the proportion of wrong definite classifications with all eligible reference cases as denominator is in Table S11.8e.", "S2（表 S11.8c 表注的分母）")
C <- rep1(C, "the estimate and denominator are given instead of an interval.*", "the estimate and denominator are given instead of an interval. MCSE is not applicable to S0 (one replicate) and S1 (all starting offsets enumerated); it is reported for scenarios with random masks.*", "S1（表 S11.8c 表注）")
stopifnot(one(grepl("MCSE is not applicable to S0", C, fixed = TRUE)) > t0, one(grepl("MCSE is not applicable to S0", C, fixed = TRUE)) < t1)
# ---------- S3：表 S11.8d 表注 ----------
C <- rep1(C, "*H − Href and carried-forward minutes are averaged within each case over its masked replicates; medians (IQR) are across cases.",
  "*H − Href, ∣H − Href∣, carried-forward minutes and retained readings are averaged within each case over its masked replicates; for H − Href and ∣H − Href∣, medians (IQR) are across cases; carried-forward minutes and retained readings are means across cases.", "S3（表 S11.8d 表注；均值，按 R/U44_report.R）")
# ---------- S4–S6：S11.8 ----------
C <- rep1(C, "Each case received R masked replicates", "In scenarios with random masks, each case received R masked replicates", "S4")
C <- rep1(C, "Both properties were checked in every replicate.", "Both properties were checked in every replicate of S0 to S3 and their variants.", "S4（S4 的 1 分钟检查日志中没有，不写）")
C <- rep1(C, "Readings were removed from the arterial series only, at one value per minute, and the specification's carry-forward", "Timing scenarios sampled the reconstructed arterial series at one value per minute and gap scenarios removed readings; the specification's carry-forward", "S5")
C <- rep1(C, "when a carried-forward value hides hypotension or prolongs it", "when carry-forward undercounts or overcounts hypotensive minutes", "S6")
# ---------- S7、S8：S2.8 ----------
C <- rep1(C, ", and the re-implementation was compared with the frozen code on synthetic test cases whose expected values had been sealed before the comparison. The two agreed on every case except one: in the five-minute median branch, a cuff value lower than a valid window median, recorded in the last minute of that window, was carried forward into the next invalid window.",
  ". Comparison of the frozen R code with separately written AI implementations on synthetic test cases identified one confirmed defect in the five-minute median branch: a cuff value lower than a valid window median, recorded in the last minute of that window, was carried forward into the next invalid window. AI-generated comparator outputs were sealed before comparison; no human-calculated reference was used.",
  "S7（原文起点前的逗号改为句号，替换文字是完整的句子；见 R19_待决定.md）")
stopifnot(sum(grepl("no human-calculated reference was used. The registered text supports the corrected behavior.", C, fixed = TRUE)) == 1)
C <- rep1(C, "and a commitment fixing how its results would be presented was committed before any result was produced (14:36; tag u44-present-r1); the first result was produced at 19:25.",
  "and a commitment fixing how its results would be presented was committed (14:36; tag u44-present-r1) before the first formal run (started 16:26; completed 19:25).", "S8")
C <- rep1(C, "Two independent runs produced byte-identical files. A third run", "Two independent runs produced identical analytic outputs (72 files). A third run", "S8（72 个文件：在线档案 A13.6）")
# ---------- S9：S11.3–S11.6 ----------
NEW9 <- "Original registered outputs are archived; median-branch values shown here incorporate correction u42-d3fix-r1."
for (p in c("protocol/U30_plan.md", "protocol/U33_plan.md", "protocol/U34_plan.md", "protocol/U35_plan.md")) {
  k <- one(startsWith(C, "Post hoc and descriptive, using exposure data only (plan, public code repository: ") & grepl(p, C, fixed = TRUE)); stopifnot(endsWith(C[k], "The registered results (S11.1) are unchanged."))
  C[k] <- sub("The registered results (S11.1) are unchanged.", NEW9, C[k], fixed = TRUE); LOG[nrow(LOG) + 1, ] <- list(sprintf("S9（%s 一节的首段）", p), "The registered results (S11.1) are unchanged.", NEW9) }
C <- rep1(C, "The registered results (v3-real-r1) are unchanged.*", paste0(NEW9, "*"), "S9（表 S11.4 的表注）")
stopifnot(!any(grepl("The registered results \\((S11[.]1|v3-real-r1)\\) are unchanged", C)))
# ---------- S10：不改 ----------
stopifnot(sum(grepl("hand-calculated", C, fixed = TRUE)) == 1)
# ---------- S11：表 S11.4a ----------
C <- rep1(C, "| First reading after the later of anesthesia start and patient in room (MOVER has", "| First reading at or after the later of anesthesia start and patient in room (MOVER has", "S11（表 S11.4a，本研究一格）")
# ---------- S2.2：本稿一句与表末的 tag 行 ----------
C <- rep1(C, "this draft is `ms-draft-v9b-pre`.", "this draft is `ms-draft-v10-pre`.", "S2.2（本稿）")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
c9 <- git1("rev-parse", "--short", "ms-draft-v9b-pre^{commit}"); d9 <- git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", "ms-draft-v9b-pre^{commit}")
k9 <- one(startsWith(C, "| `ms-draft-v9b-pre` | this draft | ")); old9 <- C[k9]
ROWS <- c(sprintf("| `ms-draft-v9b-pre` | %s | %s | Draft v9b |", c9, d9), sprintf("| `ms-draft-v10-pre` | this draft | %s | Draft v10 (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
stopifnot(!startsWith(C[k9 + 1], "|")); C <- c(C[seq_len(k9 - 1)], ROWS, C[(k9 + 1):length(C)]); LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old9, paste(ROWS, collapse = " ／ "))
# ---------- 图的路径 ----------
stopifnot(sum(grepl("figures_v9/", C, fixed = TRUE)) == 4); C <- gsub("../manuscript/figures_v9/", "../manuscript/figures_v10/", C, fixed = TRUE)
for (f in sub("^.*figures_v10/([^)]+)[)].*$", "\\1", C[grepl("figures_v10/", C, fixed = TRUE)])) stopifnot(md5(file.path(MS, "figures_v10", f)) == md5(file.path(MS, "figures_v9", f)))
LOG[nrow(LOG) + 1, ] <- list("图的路径（4 处；figures_v10 的文件与 figures_v9 的 MD5 相同）", "../manuscript/figures_v9/", "../manuscript/figures_v10/")
# ---------- 导读：同 U48（R/U48_supplement.R 第 59–67 行），先核对与 v9b 的导读只差页码 ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U49_guide_targets.txt"), useBytes = TRUE)
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v9b 的导读只差页码
PF <- if (PAGES) file.path("output_safe", "U49_docx_pages.txt") else file.path(MS, "_v9b_build", "U48_docx_pages_pass3.txt")   # 第 1 遍从 v9b 定稿量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
# ---------- 核对、写出与读回 ----------
stopifnot(!any(grepl(HANX, C)), !any(grepl(HANX, A)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("figures_v9/|draft v9b \\(U48", C)), sum(grepl("u42-d3fix-r1", C, fixed = TRUE)) == sum(grepl("u42-d3fix-r1", C0, fixed = TRUE)) + 5)
writeLines(C, file.path(MS, "supplement_v10.md"), useBytes = TRUE); writeLines(A, file.path(MS, "online_archive_v10.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v10.md")), C), identical(rd(file.path(MS, "online_archive_v10.md")), A))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD), file.path(OB, "U49_supp_record.rds"))                 # 供 R/U49_v8h_check.R（v9b → v10 的逐行核对）
writeLines(c("# U49：补充材料与在线档案 v9b → v10（R/U49_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), PF), "",
  sprintf("- supplement_v10.md %d 行（MD5 %s）；online_archive_v10.md %d 行（MD5 %s，与 v9b 逐字节相同：%s）", length(C), md5(file.path(MS, "supplement_v10.md")), length(A), md5(file.path(MS, "online_archive_v10.md")),
    identical(md5(file.path(MS, "online_archive_v10.md")), md5(file.path(MS, "online_archive_v9b.md")))), "- 两份文件写出后都读回，与内存中的内容逐行相同", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, gsub("|", "/", LOG$old, fixed = TRUE), gsub("|", "/", LOG$new, fixed = TRUE)), "", "S2.2 表末的行：", "", ROWS),
  file.path("output_safe", "U49_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v10.md %d lines; online_archive_v10.md %d lines; edits %d; pages from %s\n", length(C), length(A), nrow(LOG), PF))
