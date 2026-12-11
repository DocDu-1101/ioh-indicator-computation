# ============================================================
# U66（R25 指令第 4 步与补充 01、03）：补充材料 v15 → manuscript/supplement_v16.md；记录 → output_safe/U66_supplement.md（在线档案 v16 由 R/U66_archive.R 写出）
#   底稿：supplement_v15.md（与 tag ms-draft-v15-pre 相同，断言）。改动（每处原文断言恰好一次）：
#   1. 第 3 行 "draft v15 (U64, 5 November 2026)" → "draft v16 (U66, 7 November 2026)"；S1 说明句 "Locations refer to sections of draft v15" → draft v16
#   2. S2.2：本稿一句为 `ms-draft-v16-pre`（"Tags added after draft v8: …" 一句中只有这一处随版本变）；v15 一行填提交号 025a7ed（读自仓库）、说明 "Draft v15"；
#      按时间顺序加 u65-plan-r1（56ff5d5）、u65-r1（aa6fac4）、ms-draft-v16-pre（this draft）三行，日期读自仓库的提交日期
#   3. S2.7："After registration" 列表最后（U45 一条之后）加 U65 一条（补充 01 第 3 节的写法；第 1 节判定为 (a)，用 "no outcome read"）
#   4. S11.9：manuscript/_supp_parts/U65_results_exact.md（MD5 断言）做补充 01 第 2 节的 E1–E5 之后（E1、E2、E3、E5 各恰好 1 次，E4 恰好 3 次），插在 S11.8 结束之后、"## S12." 之前
#   5. S12.0：manuscript/v4_input/R25_S12_0_summary_tables_v2.md（补充 03 的改正版，MD5 断言）原样插在 "## S12. Reclassification and outcome: full results" 之后、"### S12.1" 之前
#   6. S12.1a：以 "**Figure S12.1a.** All six panels of Figure 3 of draft v7" 开头的一段连同其后的图片行，换成 "**Figure S12.1a.** Shown as Figure 3 of the main text from draft v16 (six panels)."
#   7. 导读：同 U64（模板 U37_guide.md 与 U51 起的三处增改），再加 R25 的两处：S11.5 一行之后加 S11.9 一行；"Reclassification and outcome risk" 一行改为 S12.0、S12.1 与正文图 3
#      （页码目标：加 "S11.9 Indeterminate classifications" 与 "S12.0 Summary across the three cohorts"，去掉 "Figure S12.1a."，因为这一行不再指向它）；页码取自 Word 的量度，第 1 遍用 v15 量得的页码（新目标先用 S12.1 的页码）
#   脚本断言：按记录的改动逆向还原，与 v15 逐行相同
#   运行：Rscript --vanilla R/U66_supplement.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v16_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
FU <- file.path(MS, "_supp_parts", "U65_results_exact.md"); FS0 <- file.path(MS, "v4_input", "R25_S12_0_summary_tables_v2.md")
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v15-pre", "--", "manuscript/supplement_v15.md")) == 0, md5(file.path(MS, "supplement_v15.md")) == "a175d9b29815c32ba6155e5601148f3c",
  md5(file.path(MS, "manuscript_v16.md")) == "bef3243b50b5cb85bc4dcd3b83eba9bd", md5(FU) == "9b6475f2e94eee5983a98464dc571cc0", md5(FS0) == "364ba7ea33e64d32d4fd1407e8ed49a7")
C <- rd(file.path(MS, "supplement_v15.md")); C15 <- C
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
rep1 <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG[nrow(LOG) + 1, ] <<- list(item, a, b); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
trimb <- function(x) { while (length(x) && !nzchar(x[1])) x <- x[-1]; while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]; x }
OPS <- list()                                                                                    # 插入与删除（供逆向还原的断言）
# ---------- 1–2. 版本名与 S2.2 ----------
C <- rep1(C, "Supplementary File 1, draft v15 (U64, 5 November 2026).", "Supplementary File 1, draft v16 (U66, 7 November 2026).", "第 3 行（版本名）")
C <- rep1(C, "Locations refer to sections of draft v15 and to sections of this file", "Locations refer to sections of draft v16 and to sections of this file", "S1（说明句）")
C <- rep1(C, "this draft is `ms-draft-v15-pre`.", "this draft is `ms-draft-v16-pre`.", "S2.2（Tags added after draft v8 一句：本稿）")
git1 <- function(...) system2("git", c(...), stdout = TRUE)
cd <- function(tag) c(git1("rev-parse", "--short", paste0(tag, "^{commit}")), git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", paste0(tag, "^{commit}")))
c15 <- cd("ms-draft-v15-pre"); cpl <- cd("u65-plan-r1"); cr1 <- cd("u65-r1"); stopifnot(c15[1] == "025a7ed", cpl[1] == "56ff5d5", cr1[1] == "aa6fac4", c15[2] <= cpl[2], cpl[2] <= cr1[2])
k15 <- one(startsWith(C, "| `ms-draft-v15-pre` | this draft | ")); old15 <- C[k15]
ROWS <- c(sprintf("| `ms-draft-v15-pre` | %s | %s | Draft v15 |", c15[1], c15[2]),
          sprintf("| `u65-plan-r1` | %s | %s | Indeterminate classifications (post hoc, descriptive): plan committed before running (protocol/U65_plan.md) |", cpl[1], cpl[2]),
          sprintf("| `u65-r1` | %s | %s | Indeterminate classifications (post hoc, descriptive): two independent runs, byte-identical |", cr1[1], cr1[2]),
          sprintf("| `ms-draft-v16-pre` | this draft | %s | Draft v16 (this draft) |", format(Sys.Date(), "%Y-%m-%d")))
stopifnot(!startsWith(C[k15 + 1], "|"), format(Sys.Date(), "%Y-%m-%d") >= cr1[2]); C <- c(C[seq_len(k15 - 1)], ROWS, C[(k15 + 1):length(C)])
LOG[nrow(LOG) + 1, ] <- list("S2.2（表末）", old15, paste(ROWS, collapse = " ／ ")); OPS[[length(OPS) + 1]] <- list(op = "rows", at = k15, n = length(ROWS), old = old15)
# ---------- 3. S2.7 ----------
S27 <- "- U65 (post hoc and descriptive, plan committed before running; exposure data and the non-outcome variables of Table 1 only, no outcome read): indeterminate classifications were described by their transitions under five-minute median aggregation, by record coverage and by patient, operative and monitoring characteristics (Supplementary Material S11.9)."
a27 <- one(startsWith(C, "### S2.7 ")); b27 <- one(startsWith(C, "### S2.8 ")); ku <- one(startsWith(C, "- U45 (public code package"))
stopifnot(ku > a27, ku < b27, C[ku + 1] == "", ku + 2 == b27)                                     # U45 一条是 S2.7 列表的最后一条
C <- append(C, S27, after = ku); LOG[nrow(LOG) + 1, ] <- list("S2.7（U45 一条之后加 U65 一条）", "—", S27); OPS[[length(OPS) + 1]] <- list(op = "ins", at = ku + 1L, n = 1L)
# ---------- 4. S11.9（U65 精确数版 + E1–E5） ----------
U <- rd(FU); UJ <- paste(U, collapse = "\n")
E <- list(E1 = c("using exposure data and baseline covariates only", "using exposure data and the non-outcome variables of Table 1 only", 1),
  E2 = c("**C. Characteristics of flagged, indeterminate and not flagged cases.**", "**C. Patient, operative and monitoring characteristics of flagged, indeterminate and not flagged cases.**", 1),
  E3 = c("Standardized differences compare the indeterminate group with each of the other two groups (continuous:", "Standardized differences compare the indeterminate group with each of the other two groups, as the indeterminate group minus the comparison group (continuous:", 1),
  E4 = c(": characteristics by classification.", ": patient, operative and monitoring characteristics by classification.", 3),
  E5 = c("*Post hoc descriptive comparison of baseline characteristics; no outcome data were read. Groups are defined by the specification approximation at full resolution (>15 minutes).*",
         "*Post hoc descriptive comparison of patient, operative and monitoring characteristics; no outcome data were read. Groups are defined by the specification approximation at full resolution (>15 minutes). Differences between groups describe how the groups were composed and monitored; they do not indicate lower or higher patient risk.*", 1))
EN <- vapply(E, function(e) lengths(regmatches(UJ, gregexpr(e[1], UJ, fixed = TRUE))), 0L); stopifnot(identical(unname(EN), as.integer(vapply(E, `[`, "", 3))))   # 补充 01：E1、E2、E3、E5 各 1 次，E4 3 次
for (e in names(E)) { U <- gsub(E[[e]][1], E[[e]][2], U, fixed = TRUE); LOG[nrow(LOG) + 1, ] <- list(sprintf("S11.9 %s（%d 处）", e, EN[[e]]), E[[e]][1], E[[e]][2]) }
U <- trimb(U); stopifnot(U[1] == "### S11.9 Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc)")
k12 <- one(C == "## S12. Reclassification and outcome: full results"); stopifnot(C[k12 - 1] == "", startsWith(C[max(which(startsWith(C[seq_len(k12)], "### ")))], "### S11.8 "))
C <- c(C[seq_len(k12 - 1)], U, "", C[k12:length(C)]); OPS[[length(OPS) + 1]] <- list(op = "ins", at = k12, n = length(U) + 1L)
LOG[nrow(LOG) + 1, ] <- list("S11.9（插在 S11.8 之后、## S12. 之前）", "—", sprintf("U65_results_exact.md 做 E1–E5 之后全文（%d 行）", length(U)))
# ---------- 5. S12.0（原样） ----------
S0 <- trimb(rd(FS0)); stopifnot(S0[1] == "### S12.0 Summary across the three cohorts")
k12 <- one(C == "## S12. Reclassification and outcome: full results"); stopifnot(C[k12 + 1] == "", startsWith(C[k12 + 2], "### S12.1 "))
C <- c(C[seq_len(k12 + 1)], S0, "", C[(k12 + 2):length(C)]); OPS[[length(OPS) + 1]] <- list(op = "ins", at = k12 + 2L, n = length(S0) + 1L)
LOG[nrow(LOG) + 1, ] <- list("S12.0（插在 ## S12. 之后、### S12.1 之前）", "—", sprintf("R25_S12_0_summary_tables_v2.md 全文原样（%d 行）", length(S0)))
# ---------- 6. S12.1a ----------
NEWF <- "**Figure S12.1a.** Shown as Figure 3 of the main text from draft v16 (six panels)."
kf <- one(startsWith(C, "**Figure S12.1a.** All six panels of Figure 3 of draft v7")); stopifnot(C[kf + 1] == "", startsWith(C[kf + 2], "![](../manuscript/figures_v10/FigureS12_1a.png)"), C[kf + 3] == "")
oldF <- C[kf:(kf + 2)]; C <- c(C[seq_len(kf - 1)], NEWF, C[(kf + 3):length(C)]); OPS[[length(OPS) + 1]] <- list(op = "fig", at = kf, old = oldF)
LOG[nrow(LOG) + 1, ] <- list("S12.1a（一段连同其后的图片行换成一句）", paste(oldF[c(1, 3)], collapse = " ／ "), NEWF)
# ---------- 7. 导读 ----------
PP <- file.path(MS, "_supp_parts"); GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GD, fixed = TRUE); stopifnot(length(k) == 1); GD[k] <<- sub(a, b, GD[k], fixed = TRUE) }
g1("S2.7 Deviations relevant to protocol version 3.0; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0} |",
   "S2.7 Deviations relevant to protocol version 3.0; S2.8 Checks, correction and post hoc stress test after the confirmatory analysis; full deviation log: File 2, A2 | {p:S2.1 Registrations}; {p:S2.7 Deviations relevant to protocol version 3.0}; {p:S2.8 Checks, correction} |")
g1("| Database-wide extension | S11.6 (Table B; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Figure S11.6a.} |",
   "| Database-wide extension | S11.6 (Table B; Table E, patient-level cluster bootstrap intervals; Figure S11.6a) | {p:S11.6 Database-wide pass rates by implementation}; {p:Table E. Intervals}; {p:Figure S11.6a.} |")
kg <- one(startsWith(GD, "| Checklist before comparing the indicator (Box S1) | S11.7 | "))
GD <- c(GD[seq_len(kg)], "| Record-masking stress test (post hoc) | S11.8 (Tables S11.8a–S11.8h); further tables and records: File 2, A13 | {p:S11.8 Record-masking stress test} |", GD[-seq_len(kg)])
tg15 <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); stopifnot(identical(tg15, rd(file.path(MS, "_v15_build", "U64_guide_targets.txt"))))   # 到这里与 v15 的导读模板相同
q0 <- one(C == "## Guide to the Supplementary Material"); q1 <- one(grepl("^## S1[.] ", C))
G0 <- GD; for (t in tg15) G0 <- gsub(paste0("{p:", t, "}"), "p. 000", G0, fixed = TRUE)
stopifnot(identical(gsub("p[.] [0-9]+", "p. 000", C[q0:(q1 - 2)]), G0), C[q1 - 1] == "")          # v15 的导读只差页码
# R25 的两处
k5 <- one(startsWith(GD, "| Distance from the 15-minute limit, and intervals between readings | "))
GD <- append(GD, "| Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc) | S11.9 (Tables S11.9a–S11.9j) | {p:S11.9 Indeterminate classifications} |", after = k5)
g1("| Reclassification and outcome risk | S12.1 (Figure S12.1a) | {p:S12.1 Module L results}; {p:Figure S12.1a.} |",
   "| Reclassification and outcome risk | S12.0 (Tables S12.0a–S12.0c, summary across cohorts); S12.1; main text Fig. 3 | {p:S12.0 Summary across the three cohorts}; {p:S12.1 Module L results} |")
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U66_guide_targets.txt"), useBytes = TRUE)
tgx <- append(setdiff(tg15, "Figure S12.1a."), "S11.9 Indeterminate classifications", after = which(tg15 == "S11.5 Distance from the 15-minute limit"))
tgx <- append(tgx, "S12.0 Summary across the three cohorts", after = which(tgx == "S12.1 Module L results") - 1L); stopifnot(identical(tg, tgx))
PF <- if (PAGES) file.path("output_safe", "U66_docx_pages.txt") else file.path("output_safe", "U64_docx_pages.txt")   # 第 1 遍从 v15 最后量得的页码起
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(P$p, P$t)
if (!PAGES) for (t in setdiff(tg, names(pg))) pg[[t]] <- pg[["S12.1 Module L results"]]           # 新目标第 1 遍先用 S12.1 的页码（之后按 Word 量得的重填）
for (t in tg) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GD <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GD, fixed = TRUE) }
writeLines(sprintf("%s\t%s", tg, unname(pg[tg])), file.path(OB, "U66_docx_pages_used.txt"), useBytes = TRUE)       # 本遍导读所写的页码（链中与 Word 量得的比较）
gold <- C[q0:(q1 - 2)]; C <- c(C[seq_len(q0 - 1)], GD, "", C[q1:length(C)])
gk <- which(startsWith(GD, "| Indeterminate classifications: ")); gr <- which(startsWith(GD, "| Reclassification and outcome risk | "))
LOG[nrow(LOG) + 1, ] <- list("导读（S11.5 一行之后加一行）", "—", GD[gk]); LOG[nrow(LOG) + 1, ] <- list("导读（Reclassification and outcome risk 一行）", gold[startsWith(gold, "| Reclassification and outcome risk | ")], GD[gr])
G15 <- GD[-gk]; for (i in which(G15 != gold)) if (!startsWith(gold[i], "| Reclassification and outcome risk | ")) LOG[nrow(LOG) + 1, ] <- list("导读页码", gold[i], G15[i])
# ---------- 核对：逆向还原与 v15 逐行相同 ----------
stopifnot(length(gold) + 1L == length(GD), !any(grepl(HANX, C)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("draft v15 \\(U64|draft v15 and to sections", C)),
  sum(grepl("figures_v10/", C, fixed = TRUE)) == 3, !any(grepl("FigureS12_1a", C, fixed = TRUE)), sum(startsWith(C, "*Note.* ")) == 10, sum(C == "### S11.9 Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc)") == 1,
  sum(C == "### S12.0 Summary across the three cohorts") == 1)
Z <- C; q0z <- one(Z == "## Guide to the Supplementary Material"); Z <- c(Z[seq_len(q0z - 1)], gold, Z[(q0z + length(GD)):length(Z)])
for (o in rev(OPS)) { if (o$op == "ins") Z <- Z[-(o$at:(o$at + o$n - 1L))]; if (o$op == "rows") Z <- c(Z[seq_len(o$at - 1)], o$old, Z[(o$at + o$n):length(Z)]); if (o$op == "fig") Z <- c(Z[seq_len(o$at - 1)], o$old, Z[(o$at + 1):length(Z)]) }
for (i in rev(seq_len(nrow(LOG)))) if (LOG$old[i] != "—" && grepl("^(第 3 行|S1（|S2.2（Tags)", LOG$item[i])) Z <- sub(LOG$new[i], LOG$old[i], Z, fixed = TRUE)
stopifnot(identical(Z, C15))
writeLines(C, file.path(MS, "supplement_v16.md"), useBytes = TRUE)
stopifnot(identical(rd(file.path(MS, "supplement_v16.md")), C))
saveRDS(list(LOG = LOG, ROWS = ROWS, GD = GD, S27 = S27, U = U, S0 = S0, NEWF = NEWF, oldF = oldF, tg = tg, E = E), file.path(OB, "U66_supp_record.rds"))   # 供 R/U66_v8h_check.R
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U66：补充材料 v15 → v16（R/U66_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`%s", format(Sys.time(), "%Y-%m-%d %H:%M"), PF, if (PAGES) "" else "（新目标 S11.9、S12.0 先用 S12.1 的页码）"), "",
  sprintf("- supplement_v16.md %d 行（MD5 %s）；v15 %d 行", length(C), md5(file.path(MS, "supplement_v16.md")), length(C15)),
  sprintf("- S11.9 来源：U65_results_exact.md（MD5 %s），做 E1–E5（%s 处）之后插入；S12.0 来源：R25_S12_0_summary_tables_v2.md（MD5 %s），原样插入", md5(FU), paste(sprintf("%s %d", names(EN), EN), collapse = "、"), md5(FS0)),
  "- 写出后读回，与内存中的内容逐行相同；按记录的改动逆向还原，与 v15 逐行相同", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, esc(LOG$old), esc(LOG$new)), "", "S2.2 表末的行：", "", ROWS), file.path("output_safe", "U66_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v16.md %d lines; edits %d; pages from %s\n", length(C), nrow(LOG), PF))
