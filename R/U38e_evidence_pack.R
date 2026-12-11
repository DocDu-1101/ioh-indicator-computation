# ============================================================
# U38e（第 5 步）：候选方法学论文的材料汇编 → manuscript/_followup/second_paper_evidence_pack.md
#   只从核心补充材料（supplement_v8c.md）S4 与在线档案（online_archive_v8c.md）A12 中原样摘录：已登记的模块 A、E、F、H、I 与 §2.6，事后的 T1、T2、T8a 的结果表、
#   图名（图注）和所在位置；每一条注明登记状态与出处。不写结论，不做新计算，不改写数字（摘录的行与原文逐字相同，脚本核对）。
#   运行：Rscript --vanilla R/U38e_evidence_pack.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
SP <- rd("manuscript/supplement_v8c.md"); AR <- rd("manuscript/online_archive_v8c.md")
a12 <- which(AR == "## A12. Material moved from Supplementary File 1"); stopifnot(length(a12) == 1)
sec_of <- function(i) { h <- which(seq_along(AR) <= i & grepl("^### A12[.][0-9]+ ", AR)); sub("^### (A12[.][0-9]+) (S[0-9.]+) .*$", "\\1 (moved from Supplementary File 1, section \\2)", AR[max(h)]) }
grab <- function(prefix) { i <- which(startsWith(AR, prefix) & seq_along(AR) > a12); if (length(i) != 1) stop("定位不唯一：", prefix)
  j <- i + 1; while (j <= length(AR) && !grepl("^\\*\\*(Table|Figure|Module) |^#", AR[j])) j <- j + 1
  z <- AR[i:(j - 1)]; while (!nzchar(z[length(z)])) z <- z[-length(z)]; list(loc = sec_of(i), lines = z) }
fig <- function(prefix) { i <- which(startsWith(AR, prefix) & seq_along(AR) > a12); if (length(i) != 1) stop("定位不唯一：", prefix)
  list(loc = sec_of(i), lines = AR[i], img = sub("^!\\[\\]\\(([^)]+)\\).*$", "\\1", AR[i + 2])) }
S40 <- function(row) { i <- which(startsWith(SP, row)); stopifnot(length(i) == 1); SP[i] }
s40h <- SP[which(startsWith(SP, "| Module (plan) | Question | Status |")) + 0:1]
ITEMS <- list(
  list(t = "Module A (plan v1.1; registered): processed versus full-resolution arterial data", st = "Registered (plan v1.1, osf.io/4dp58)",
       s40 = "| A (v1.1) |", tabs = c("**Module A: secondary estimands**", "**Module A: OR for ≥ 15 versus < 15 minutes by version and phase"), figs = character()),
  list(t = "T8a (post hoc): measurement error in the full arterial-line populations", st = "Post hoc and descriptive (exposure data only)",
       s40 = "| A, full databases |", tabs = "**Table S4.3a. ", figs = character()),
  list(t = "Module E (plan v2.0; registered): spline-based contrasts by processed version", st = "Registered (plan v2.0, osf.io/dujma)",
       s40 = "| E (v2.0) |", tabs = c("**Table S4.5i. ", "**Table S4.5j. ", "**Table S4.5k. ", "**Table S4.5l. ", "**Table S4.5m. ", "**Table S4.5n. "), figs = "**Figure S4.6a.**"),
  list(t = "Module F (plan v2.0; registered): plasmode simulation", st = "Registered (plan v2.0, osf.io/dujma)",
       s40 = "| F (v2.0) |", tabs = c("**Table S4.5b. ", "**Table S4.5c. ", "**Table S4.5d. ", "**Table S4.5e. ", "**Table S4.5f. ", "**Table S4.5g. "), figs = c("**Figure S4.6c.**", "**Figure S3.7d.**")),
  list(t = "Module H (plan v2.0; registered): eight hypotension metrics", st = "Registered (plan v2.0, osf.io/dujma)", s40 = "| H (v2.0) |", tabs = "**Table S4.5a. ", figs = character()),
  list(t = "Module I (plan v2.0; registered): association within tumor types", st = "Registered (plan v2.0, osf.io/dujma)",
       s40 = "| I (v2.0) |", tabs = c("**Table S4.5p. ", "**Table S4.5q. ", "**Table S4.5r. "), figs = "**Figure S4.6b.**"),
  list(t = "Plan v2.0 §2.6 (registered): models without case duration or without ASA class", st = "Registered (plan v2.0, osf.io/dujma)", s40 = "| §2.6 (v2.0) |", tabs = "**Table S4.5s. ", figs = character()),
  list(t = "T1 (post hoc set 2): absolute risk for two reference patients", st = "Post hoc (set 2, tag u24-real-r1)", s40 = NULL, tabs = "**Table S5.2a. ", figs = character()),
  list(t = "T2 (post hoc set 2): potential impact fractions, if the association were causal", st = "Post hoc (set 2, tag u24-real-r1)", s40 = NULL, tabs = "**Table S5.2b. ", figs = character()))
L <- c("# Evidence pack for a possible second (methodological) paper", "",
       "Compiled verbatim on 27 October 2026 (U38, step 5) from Supplementary File 1, section S4 (Table S4.0), and Supplementary File 2, section A12, of draft v8c.",
       "No conclusions, no new calculations and no rewritten numbers: every table line and figure legend below is copied unchanged, with its registration status and location.",
       "Whether a second paper is written is for the authors to decide.", "",
       "Contents:", "", paste0("- ", vapply(ITEMS, `[[`, "", "t")), "")
COPIED <- character()
for (it in ITEMS) {
  L <- c(L, "---", "", paste0("## ", it$t), "", sprintf("**Status:** %s.", it$st), "")
  if (!is.null(it$s40)) { r <- S40(it$s40); COPIED <- c(COPIED, r); L <- c(L, "**Summary row (Supplementary File 1, S4, Table S4.0):**", "", s40h, r, "") }
  for (p in it$tabs) { g <- grab(p); COPIED <- c(COPIED, g$lines); L <- c(L, sprintf("**Location:** Supplementary File 2, %s.", g$loc), "", g$lines, "") }
  for (p in it$figs) { g <- fig(p); COPIED <- c(COPIED, g$lines); L <- c(L, sprintf("**Figure (location: Supplementary File 2, %s; image file %s):**", g$loc, sub("^[.][.]/", "", g$img)), "", g$lines, "") }
}
stopifnot(all(COPIED %in% c(SP, AR)))                                                       # 摘录的行与原文逐字相同
dir.create("manuscript/_followup", showWarnings = FALSE)
writeLines(L, "manuscript/_followup/second_paper_evidence_pack.md", useBytes = TRUE)
cat(sprintf("evidence pack: %d items, %d lines copied verbatim, %d lines in total\n", length(ITEMS), length(COPIED), length(L)))
