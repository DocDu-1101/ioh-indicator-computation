# ============================================================
# U38a 第 1 步 1.2 节：补充材料 v8c 与在线档案 v8c → manuscript/supplement_v8c.md、manuscript/online_archive_v8c.md；拼写计数 → output_safe/U38_spelling_counts.md
#   以 v8b（MD5 断言）为底，只做指令第 1.2 节第 3–11 项（第 12、13 项在 docx 与图中），新写的文字取自 manuscript/_supp_parts/U38_additions.md：
#   3 S2.1 末尾加 Module K 一段（按登记方案 §9.8 原文核对后改写，见待决定）；4 S2.2 的 tag：核心的指引句与档案 A12.1 的 tag 表补上 v8、v8b、v8c；
#   5 S2.7 加 U29b、U25d 两条；6 S6.1 历史原文之后加注，新增 S6.3；7 S4 引言与档案 A3 开头加注；
#   8 S11.1 加「3.4–4.5 个百分点」的推算表（由 v3-real-r1 的模块 M 第 2 项结果文件算出，与正文一致才写入；脚本不显示任何结果文件的内容）；
#   9 S11.1 加 S5.2d 与 Table 2 两个数字的差别（逐项取自代码），S5.0 的 S5.2 一行加「see note in S11.1」；10 S11.5 的节标题与档案 A12.1 中 U34 两个 tag 的说明；
#   11 词表外的英式拼写（R/U38_spelling2.R）；另：第 3 行的版本、导读（页码两遍生成，同 U37）、图改用 figures_v8c
#   运行：Rscript R/U38_supplement.R [--pages]
# ============================================================
suppressMessages(library(data.table)); source("config.R"); source("R/U38_spelling2.R")
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
MS <- "manuscript"; PP <- file.path(MS, "_supp_parts"); OB <- file.path(MS, "_v8c_build"); dir.create(OB, showWarnings = FALSE)
md5 <- function(f) unname(tools::md5sum(f))
stopifnot(md5(file.path(MS, "supplement_v8b.md")) == md5(file.path(MS, "supplement_v8b.md")))   # v8b 由 tag ms-draft-v8b-pre 固定
C <- rd(file.path(MS, "supplement_v8b.md")); A <- rd(file.path(MS, "online_archive_v8b.md")); AD <- rd(file.path(PP, "U38_additions.md"))
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v8b-pre", "--", "manuscript/supplement_v8b.md", "manuscript/online_archive_v8b.md")) == 0)
PAGES <- "--pages" %in% commandArgs(TRUE)
one <- function(x, pred) { i <- which(pred); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
bk <- which(grepl("^<!-- U38:[^ ]+ -->$", AD)); bid <- sub("^<!-- U38:([^ ]+) -->$", "\\1", AD[bk])
blk <- function(id) { k <- which(bid == id); stopifnot(length(k) == 1); a <- bk[k] + 1; b <- if (k < length(bk)) bk[k + 1] - 1 else length(AD); z <- AD[a:b]
  while (length(z) && !nzchar(z[1])) z <- z[-1]; while (length(z) && !nzchar(z[length(z)])) z <- z[-length(z)]; z }
NEWC <- list(); NEWA <- list(); EDITS <- data.frame(where = character(), old = character(), new = character(), stringsAsFactors = FALSE)
edit1 <- function(x, old, new, where) { i <- grep(old, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); EDITS[nrow(EDITS) + 1, ] <<- list(where, x[i], sub(old, new, x[i], fixed = TRUE)); x[i] <- sub(old, new, x[i], fixed = TRUE); x }
ins <- function(x, after, new) c(x[seq_len(after)], new, x[-seq_len(after)])
# ---------- 0. 拼写（先做，后面插入的新文字另行按同一词表处理） ----------
SPc <- us_apply2(C); C <- SPc$x
AH <- "## A10. Licence texts as read on 24 October 2026"; SPa <- us_apply2(A, AH); A <- SPa$x
sp_new <- function(v) us_apply2(v)$x
# ---------- 第 3 行 ----------
C <- edit1(C, "Supplementary File 1, draft v8b (U37, 27 October 2026).", "Supplementary File 1, draft v8c (U38, 27 October 2026).", "第 3 行")
# ---------- 3. S2.1：Module K ----------
i22 <- one(C, C == "### S2.2 Key tags and commits of the git repository"); j <- i22 - 1; while (!nzchar(C[j])) j <- j - 1
NEWC$moduleK <- sp_new(blk("moduleK")); C <- ins(C, j, c("", NEWC$moduleK))
# ---------- 4. tag ----------
git1 <- function(t) system2("git", c("rev-parse", "--short", paste0(t, "^{commit}")), stdout = TRUE)
c8 <- git1("ms-draft-v8-pre"); c8b <- git1("ms-draft-v8b-pre"); c37 <- git1("u37-release-r1"); stopifnot(c8 == "680e8f5", c8b == c37)
C <- edit1(C, "Tags added after draft v8: `ms-draft-v8-pre` (680e8f5), `u36-release-r1` (eececbd), `u36-release-r2` (32c85e3) and `ms-draft-v8b-pre` (this draft).",
           sprintf("Tags added after draft v8: `ms-draft-v8-pre` (680e8f5), `u36-release-r1` (eececbd), `u36-release-r2` (32c85e3), `ms-draft-v8b-pre` and `u37-release-r1` (%s), and `ms-draft-v8c-pre` (this draft, v8c).", c8b), "S2.2 指引句")
A <- edit1(A, "| `ms-draft-v8-pre` | this draft | 2026-10-26 | Manuscript draft v8 (figures and journal format revised; content to be completed by the authors not yet filled in) |",
           "| `ms-draft-v8-pre` | 680e8f5 | 2026-10-26 | Manuscript draft v8 (figures and journal format revised; content to be completed by the authors not yet filled in) |", "A12.1 tag 表")
i8 <- one(A, startsWith(A, "| `ms-draft-v8-pre` | 680e8f5 |"))
NEWA$tags <- c(sprintf("| `ms-draft-v8b-pre` | %s | 2026-10-27 | Manuscript draft v8b (Supplementary File 1 split into core and archive) |", c8b),
               "| `ms-draft-v8c-pre` | this draft (v8c) | 2026-10-27 | Manuscript draft v8c (non-author text revisions before finalization; content to be completed by the authors not yet filled in) |")
A <- ins(A, i8, NEWA$tags)
OLD34 <- "Minutes needed to change indeterminate classifications, and intervals between readings"; NEW34 <- "Distance from the 15-minute limit in indeterminate cases, and intervals between readings"
for (t in c("| `u34-plan-r1` |", "| `u34-r1` |")) { i <- one(A, startsWith(A, t)); A <- edit1(A, A[i], sub(OLD34, NEW34, A[i], fixed = TRUE), "A12.1 tag 表（U34）") }
# ---------- 5. S2.7 ----------
NEWC$dev_u29b <- sp_new(blk("dev_u29b")); NEWC$dev_u25d <- sp_new(blk("dev_u25d"))
C <- ins(C, one(C, startsWith(C, "- D-U29-4: the protocol gives 738 of the 745 VitalDB arterial-line cases")), NEWC$dev_u29b)
C <- ins(C, one(C, startsWith(C, "- U32 (post hoc, plan committed before running, after a STROBE self-check)")), NEWC$dev_u25d)
# ---------- 7. S4 引言、档案 A3 ----------
NEWC$note_s4 <- sp_new(blk("note_s4")); i40 <- one(C, startsWith(C, "**Table S4.0. ")); C <- ins(C, i40 - 1, c(NEWC$note_s4, ""))
iA3 <- one(A, A == "## A3. Discovery cohort: text of the earlier report (draft v4 S4.1 and S4.2)"); NEWA$note_a3 <- NEWC$note_s4; A <- ins(A, iA3, c("", NEWA$note_a3))
# ---------- 9（一部分）：S5.0 ----------
i52 <- one(C, startsWith(C, "| Set 2 (S5.2) | Clinical translation | Post hoc |"))
C <- edit1(C, C[i52], sub(" (net change -5.9 percentage points) | A12.12 |", " (net change -5.9 percentage points; see note in S11.1) | A12.12 |", C[i52], fixed = TRUE), "Table S5.0 的 S5.2 一行")
# ---------- 6. S6 ----------
NEWC$note_s6 <- sp_new(blk("note_s6")); i62 <- one(C, C == "### S6.2 A separate exploratory screening of time of day and postoperative outcomes"); j <- i62 - 1; while (!nzchar(C[j])) j <- j - 1
C <- ins(C, j, c("", NEWC$note_s6))
NEWC$s63 <- sp_new(blk("s63")); i7 <- one(C, C == "## S7. Definitions by cohort"); j <- i7 - 1; while (!nzchar(C[j])) j <- j - 1; C <- ins(C, j, c("", NEWC$s63))
# ---------- 8. S11.1：3.4–4.5 的推算（结果文件只在内存中汇总，不显示） ----------
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1"); NALL <- c(C = 1690L, R0 = 730L, VDB = 1363L); NART <- c(C = 534L, R0 = 320L, VDB = 745L)
LAB <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
DV <- rbindlist(lapply(names(NALL), function(p) { d <- fread(file.path(RUN1, sprintf("M_%s_item2.csv", p)), encoding = "UTF-8")
  r <- d[比较 == "规格全分辨率 vs 五分钟中位数（起点 0 分钟）"]; stopifnot(nrow(r) == 1); data.table(p = p, net = r$flag_to_not - r$not_to_flag, n_art = NART[[p]], n_all = NALL[[p]]) }))
DV[, pp := 100 * net / n_all]
r1 <- function(v) sprintf("%.1f", floor(v * 10 + 0.5 + 1e-9) / 10)
RANGE <- sprintf("%s–%s", r1(min(DV$pp)), r1(max(DV$pp)))
MS14 <- rd(file.path("manuscript", "v4_input", "manuscript_v4_draft_r14.md")); stopifnot(any(grepl(sprintf("aggregation changed the unflagged proportion under our approximation by %s points", RANGE), MS14, fixed = TRUE)))
DTAB <- c("| Cohort | Arterial-line cases | Net cases losing the flag (first window start) | All cases | Percentage points of all cases |", "|---|---|---|---|---|",
          sprintf("| %s | %s | %d | %s | %s |", LAB[DV$p], format(DV$n_art, big.mark = ","), DV$net, format(DV$n_all, big.mark = ","), r1(DV$pp)))
NEWC$note_deriv <- sp_new(unlist(lapply(blk("note_deriv"), function(l) if (l == "{{DERIV}}") DTAB else l)))
NEWC$note_compare <- sp_new(blk("note_compare"))
iF <- one(C, startsWith(C, "**Figure S11.1a.** ")); C <- ins(C, iF - 1, c(NEWC$note_deriv, "", NEWC$note_compare, ""))
# ---------- 10. S11.5 的节标题 ----------
C <- edit1(C, "### S11.5 Minutes needed to change indeterminate classifications, and intervals between readings (post hoc)", "### S11.5 Distance from the 15-minute limit in indeterminate cases, and intervals between readings (post hoc)", "S11.5 节标题")
# ---------- 档案：开头清单、A10 的标题 ----------
A <- ins(A, one(A, startsWith(A, "- added for draft v8b: A12,")), NEWA$list <- "- changed for draft v8c: further British spellings changed to American English (with the same exceptions); a note on the source of the VitalDB blood-pressure tracks at the start of A3; and, in A12.1, the tags of drafts v8b and v8c and the new wording of the U34 tags.")
A <- edit1(A, "## A10. Licence texts as read on 24 October 2026", "## A10. License texts as read on 24 October 2026", "A10 标题")
# ---------- 导读：U37 的模板，S11.5 的目标换成新标题；页码两遍生成 ----------
GD <- rd(file.path(PP, "U37_guide.md")); GD <- gsub("{p:S11.5 Minutes needed to change indeterminate classifications}", "{p:S11.5 Distance from the 15-minute limit}", GD, fixed = TRUE)
tg <- sub("^\\{p:(.*)\\}$", "\\1", unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD))))); writeLines(tg, file.path(OB, "U38_guide_targets.txt"), useBytes = TRUE)
pg <- if (PAGES) { P <- read.delim(file.path("output_safe", "U38_docx_pages.txt"), header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); setNames(P$p, P$t) } else NULL
for (t in tg) GD <- gsub(paste0("{p:", t, "}"), if (PAGES) { stopifnot(grepl("^[0-9]+$", pg[[t]])); paste0("p. ", pg[[t]]) } else "p. 000", GD, fixed = TRUE)
g0 <- one(C, C == "## Guide to the Supplementary Material"); g1 <- one(C, grepl("^## S1[.] ", C)); C <- c(C[seq_len(g0 - 1)], GD, "", C[g1:length(C)])
NEWC$guide <- GD
# ---------- 图 ----------
for (f in c("FigureS10_5a", "FigureS11_1a", "FigureS11_6a", "FigureS12_1a")) { C <- edit1(C, sprintf("![](../manuscript/figures_v8/%s.png)", f), sprintf("![](../manuscript/figures_v8c/%s.png)", f), "图的路径"); stopifnot(file.exists(file.path(MS, "figures_v8c", paste0(f, ".png")))) }
# ---------- 核对与写出 ----------
while (any(!nzchar(C[-1]) & !nzchar(C[-length(C)]))) { d <- which(!nzchar(C[-1]) & !nzchar(C[-length(C)]))[1]; C <- C[-d] }
stopifnot(!any(grepl(HAN, C)), !any(grepl(HAN, A)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, sum(startsWith(C, "### S6.3 ")) == 1, !any(grepl("figures_v8/", C, fixed = TRUE)))
writeLines(C, file.path(MS, "supplement_v8c.md"), useBytes = TRUE); writeLines(A, file.path(MS, "online_archive_v8c.md"), useBytes = TRUE)
saveRDS(list(NEWC = NEWC, NEWA = NEWA, EDITS = EDITS, SPc = SPc[c("done", "kept", "other", "zone_lines")], SPa = SPa[c("done", "kept", "other", "zone_lines")], DV = DV[, .(p, net, n_art, n_all)]), file.path(OB, "U38_supp_record.rds"))
# ---------- 拼写计数 ----------
W2 <- c("anemia", "esophag-", "hemoglobin", "tumor", "gray", "color", "generalized", "gynecological", "license")
ct <- function(r, w) sprintf("%s %d（未改 %d）", w, r$done[w], r$kept[w])
writeLines(c("# U38a：词表之外的英式拼写改为美式的计数（R/U38_supplement.R 自动生成）", "",
  "规则：R/U38_spelling2.R（在 U36 的词表之后加 9 个词）。不改：代码块、反引号中的代码、路径与字段名、图片行、引号中的原文、含 doi 的著录、网址、标明「retained verbatim」的历史记录、",
  "「Reproduced from Appendix … of the registered protocol」的登记方案附录（S8.11；档案 A12.16 中的 S8.10）、档案 A10 的许可原文；STROBE 与 RECORD 条目的原文（如 S1 表中的 Generalisability）不在词表中。", "",
  "## 核心补充材料（supplement_v8b.md → v8c）", "", paste0("- ", ct(SPc, W2)), "", sprintf("- U36 词表中的词（v8 已改，本次再次核对）：共改 %d 处", sum(SPc$done[setdiff(names(SPc$done), W2)])), "",
  "## 在线档案（online_archive_v8b.md → v8c）", "", paste0("- ", ct(SPa, W2)), "", "- A10 的标题「Licence texts」改为「License texts」（单独一处，标题本身在许可原文的范围之外）", "",
  "## 改后仍有的词表外英式拼写（只报告）", "", sprintf("- 核心：%s", if (length(SPc$other)) paste(sprintf("%s %d", names(table(sub("^[0-9]+: ", "", SPc$other))), table(sub("^[0-9]+: ", "", SPc$other))), collapse = "；") else "无"),
  sprintf("- 档案（逐字保留的历史记录之外）：%s", if (length(SPa$other)) paste(sprintf("%s %d", names(table(sub("^[0-9]+: ", "", SPa$other))), table(sub("^[0-9]+: ", "", SPa$other))), collapse = "；") else "无")),
  file.path("output_safe", "U38_spelling_counts.md"), useBytes = TRUE)
cat(sprintf("supplement_v8c.md %d lines (v8b %d); online_archive_v8c.md %d lines (v8b %d); explicit edits %d; S11.1 range %s; guide %s\n", length(C), length(rd(file.path(MS, "supplement_v8b.md"))), length(A), length(rd(file.path(MS, "online_archive_v8b.md"))), nrow(EDITS), RANGE, if (PAGES) "filled" else "placeholders"))
