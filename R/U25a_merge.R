# ============================================================
# U25a（2026-10-21）：全面稿 v3 并入稿件（作者指令 manuscript/U25a_全面稿v3并入_给ClaudeCode的指令.md 第 2–3b 步）。只改文字，不改任何分析
#   1 manuscript.md ← manuscript/v3_input/manuscript_v3.md（两处 [n] 填精确数）
#   2 supplement.md ← 现有 S1–S16 + v3_input/supplement_additions_v3.md（去掉标题行与开头说明段；表题统一为 S1–S16 的加粗格式；<11、hidden 填精确数）
#   3 正文文献重编后的补充材料编号：S2（supplement_S2_checklists.md）STROBE 12 → 19、RECORD 13 → 20；S5 Lipsitch 24 → 31
#   4 S7（supplement_S7_codes.md）末尾加人工可核算的例子（单元测试 tests/test_exposure_engine.R 的合成序列；数值由暴露引擎按分析默认参数算出）
# 精确数来自 derived_local/U25a_exact_counts_run1.rds（R/U25a_exact_counts.R；两次运行逐项相同）；每处填入记到 manuscript/U25a_exact_counts_log.md
# 每处替换都断言原文恰好出现一次；表格行先核对原来可见的格与新值一致。换行符与仓库现有文件一致（CRLF，无 BOM）
# ============================================================
suppressPackageStartupMessages(library(data.table))
MS <- "manuscript"; V <- readRDS(file.path("derived_local", "U25a_exact_counts_run1.rds"))
stopifnot(identical(V, readRDS(file.path("derived_local", "U25a_exact_counts_run2.rds"))))
rd <- function(f) { x <- readBin(f, "raw", file.size(f)); if (length(x) >= 3 && all(x[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) x <- x[-(1:3)]
  s <- rawToChar(x); Encoding(s) <- "UTF-8"; gsub("\r\n", "\n", s, fixed = TRUE) }
wr <- function(s, f) { s <- gsub("\n", "\r\n", s, fixed = TRUE); con <- file(f, "wb"); writeBin(charToRaw(enc2utf8(s)), con); close(con) }
LOG <- list()
rep1 <- function(s, old, new, where, src = "") { n <- lengths(regmatches(s, gregexpr(old, s, fixed = TRUE)))
  if (n != 1) stop("原文出现 ", n, " 次（应为 1）：", substr(old, 1, 120))
  if (nzchar(src)) LOG[[length(LOG) + 1]] <<- data.table(位置 = where, 原文 = old, 改为 = new, 来源 = src)
  sub(old, new, s, fixed = TRUE) }
pct <- function(x, n) sprintf("%s (%.1f%%)", format(x, big.mark = ",", trim = TRUE), 100 * x / n)
fmt <- function(x) format(x, big.mark = ",", trim = TRUE)
cells <- function(line) trimws(strsplit(sub("^\\|", "", sub("\\|$", "", line)), "|", fixed = TRUE)[[1]])
# 表格行：旧行中可见的格必须与新行相同，只允许 <11／hidden 被替换
row1 <- function(s, old, new_cells, where, src) { oc <- cells(old)
  if (length(oc) != length(new_cells)) stop("列数不符：", old)
  vis <- !oc %in% c("<11", "hidden"); if (any(oc[vis] != new_cells[vis])) stop("可见格与新值不符：", old, " → ", paste(new_cells, collapse = " | "))
  rep1(s, old, paste0("| ", paste(new_cells, collapse = " | "), " |"), where, src) }

# ---------- 1. 正文 ----------
ms <- rd(file.path(MS, "v3_input", "manuscript_v3.md"))
ms <- rep1(ms, "(only [n] surgeries had an intraoperative record; exact count to be inserted from the analysis output)",
           sprintf("(only %d surger%s had an intraoperative record)", V$ms_transfusion, if (V$ms_transfusion == 1) "y" else "ies"),
           "正文 Results（术中输血记录台数）", "R/U25a_exact_counts.R §4a（05d_posthoc3.R D 节的写法；先重现出血量记录 579）")
ms <- rep1(ms, "12 pancreatic and [n] other resections", sprintf("12 pancreatic and %d other resections", V$ms_other_nomatch),
           "正文 Limitations（无同器官肿瘤诊断的其他手术）", sprintf("R/U25a_exact_counts.R §4b（R4_cohort_audit.R C 节的写法；先重现胰腺 12）：结直肠 %d、肝胆 %d、胃 %d、食管 %d",
           V$ms_site[proc_group == "结直肠"]$nomatch, V$ms_site[proc_group == "肝胆"]$nomatch, V$ms_site[proc_group == "胃"]$nomatch, V$ms_site[proc_group == "食管"]$nomatch))

# ---------- 2. 补充材料新增部分 S17–S23 ----------
ad <- rd(file.path(MS, "v3_input", "supplement_additions_v3.md"))
k <- regexpr("\n## S17\\. ", ad); head_part <- substr(ad, 1, k)
stopifnot(startsWith(head_part, "# Supplementary Material: additions in draft v3"), grepl("These sections are added after", head_part, fixed = TRUE), grepl("In this preview", head_part, fixed = TRUE))
ad <- substr(ad, k + 1, nchar(ad))                                                # 去掉第一行标题与开头说明段
n_tab <- lengths(regmatches(ad, gregexpr("(?m)^### Table S", ad, perl = TRUE)))
ad <- gsub("(?m)^### (Table S[0-9]+[a-z]?\\. .*)$", "**\\1**", ad, perl = TRUE)    # 表题统一为 S1–S16 的加粗格式
stopifnot(!grepl("(?m)^### ", ad, perl = TRUE))
SRC_U23 <- "derived_local/U14_double/U23_real/run1|2/U23_results.rds（两次运行相同）"; SRC_U24 <- sub("U23", "U24", SRC_U23); SRC_U24b <- sub("U23", "U24b", SRC_U23)
# S17a
M <- V$S17a; lab <- rownames(M); old17a <- c("| 0 | 149 | 84 (56.4%) | hidden | <11 |", "| >0–5 | 139 | hidden | 103 (74.1%) | <11 |", NA, "| >15–30 | 104 | <11 | hidden | <11 |", "| >30 | 167 | <11 | 115 (68.9%) | hidden |")
for (i in c(1, 2, 4, 5)) ad <- row1(ad, old17a[i], c(lab[i], fmt(sum(M[i, ])), vapply(1:3, function(j) pct(M[i, j], sum(M[i, ])), "")), "补充 Table S17a", paste0(SRC_U23, "：P1$M"))
# S17b
b <- V$S17b
old17b <- c(Norepinephrine = "| Norepinephrine | <11 | <11 | 30 | 137 |", Epinephrine = "| Epinephrine | <11 | <11 | <11 | 13 |", Vasopressin = "| Vasopressin | 64 | <11 | 483 | 40 |", Ephedrine = "| Ephedrine | 381 | <11 | 1,333 | <11 |")
for (g in names(old17b)) { x <- b[drug == g]; ad <- row1(ad, old17b[[g]], c(g, fmt(x$bol_s), fmt(x$inf_s), fmt(x$bol_r), fmt(x$inf_r)), "补充 Table S17b", paste0(SRC_U23, "：P1$by_drug")) }
ad <- rep1(ad, "Data quality: fewer than 11 vasopressor records in the time window lacked a dose unit, and fewer than 11 surgeries were classed as infusion from the drug or display name alone.",
           sprintf("Data quality: %d vasopressor records in the time window lacked a dose unit, and %d surger%s classed as infusion from the drug or display name alone.",
                   V$S17_nounit, V$S17_nameonly, if (V$S17_nameonly == 1) "y was" else "ies were"), "补充 S17 表后的数据质量句", paste0(SRC_U23, "：P1$nounit、P1$nameonly"))
# S18c
ad <- rep1(ad, "in-hospital deaths censored, <11 —", sprintf("in-hospital deaths censored, %d —", V$S18c_deaths), "补充 Table S18c 说明句", paste0(SRC_U24, "：T3$dth"))
# S18d
nm18d <- c("MAP < 65 for ≥15 min (≈ BP-03)", "MAP < 55 for ≥20 min (≈ BP-01)", "MAP < 55 for ≥10 min (≈ BP-06)")
for (i in 1:3) { q <- V$S18d[[i]]; pre <- paste0("| ", nm18d[i], " | 320 | ")
  m <- regmatches(ad, regexpr(paste0("\\Q", pre, "\\E[^\n]*"), ad, perl = TRUE)); stopifnot(length(m) == 1)
  oc <- cells(m); nc <- oc; nc[5:8] <- fmt(q[c("both", "full_only", "d3_only", "neither")])
  stopifnot(all(oc[5:8] %in% c("<11", "hidden")), sum(q) == 320)
  ad <- row1(ad, m, nc, "补充 Table S18d", paste0(SRC_U24, "：T4[[", i, "]]$M（两者都标记、只全分辨率、只 5 分钟、都不标记）")) }
# S18g
g7 <- V$S18g
old18g <- list(c("ASA", "≤2", "| ASA | ≤2 | 114 | 5 (0–18) | <11 |"), c("Procedure", "Gastric", "| Procedure | Gastric | 53 | 4 (0–10) | <11 |"),
               c("Procedure", "Oesophageal", "| Procedure | Oesophageal | 50 | 8 (4–23) | <11 |"), c("Procedure", "Hepatobiliary", "| Procedure | Hepatobiliary | 14 | 7 (2–10) | <11 |"),
               c("Case duration tertile", "T1 (61–274 min)", "| Case duration tertile | T1 (61–274 min) | 244 | 4 (0–10) | <11 |"))
for (o in old18g) { x <- g7[grp == o[1] & lev == o[2]]; stopifnot(nrow(x) == 1); oc <- cells(o[3])
  ad <- row1(ad, o[3], c(oc[1:4], pct(x$gt30, x$n)), "补充 Table S18g（>30 分钟）", paste0(SRC_U24, "：T7$gt30")) }
stopifnot(min(g7$n) >= 11)
ad <- rep1(ad, "\n\nGroups with fewer than 11 cases: summary statistics not shown.\n", "\n", "补充 Table S18g 表注（删除：所有组都 ≥11 台，没有不显示的统计量）", "T7$n 最小值 ≥11")
# S19a MOVER
a <- V$S19a
ad <- rep1(ad, "Evaluable 120; AKI stage ≥1: 17; stage ≥2: <11.", sprintf("Evaluable 120; AKI stage ≥1: 17; stage ≥2: %d.", a$ev2), "补充 Table S19a（MOVER）文字", paste0(SRC_U24, "：H1$M$ev2"))
for (i in seq_len(nrow(a$grp))) { x <- a$grp[i]; old <- sprintf("| %s | %d | <11 |", x$g, x$n)
  ad <- row1(ad, old, c(x$g, fmt(x$n), pct(x$ev, x$n)), "补充 Table S19a（MOVER，按暴露分组）", paste0(SRC_U24, "：H1$M$grp")) }
ci <- a$cmp[set == "Included (evaluable)"]; ce <- a$cmp[set == "Excluded"]
ad <- row1(ad, "| Included (evaluable) | 120 | 64 (57–73) | 109 (90.8%) | 58 (48.3%) | 9 (2–29) | <11 | <11 |",
           c("Included (evaluable)", "120", "64 (57–73)", "109 (90.8%)", "58 (48.3%)", "9 (2–29)", pct(ci$nobase, ci$n), pct(ci$nopost, ci$n)), "补充 Table S19a（MOVER，纳入）", paste0(SRC_U24, "：H1$M$cmp 汇总"))
ad <- row1(ad, "| Excluded | 610 | 64 (55–73) | 507 (83.1%) | 371 (60.8%) | 9 (2–26) | hidden | <11 |",
           c("Excluded", "610", "64 (55–73)", "507 (83.1%)", "371 (60.8%)", "9 (2–26)", pct(ce$nobase, ce$n), pct(ce$nopost, ce$n)), "补充 Table S19a（MOVER，排除）", paste0(SRC_U24, "：H1$M$cmp 汇总"))
# S19a A-MOVER
aa <- V$S19a_A
ad <- rep1(ad, "A-MOVER: evaluable 66; AKI <11 (below 30 events: counts only).", sprintf("A-MOVER: evaluable 66; AKI %d (below 30 events: counts only).", aa$ev), "补充 Table S19a（A-MOVER）文字", paste0(SRC_U24, "：H1b$M$ev"))
for (i in seq_len(nrow(aa$full))) { gi <- aa$full$g[i]; f <- aa$full[i]; d <- aa$d3[aa$d3$g == gi]; stopifnot(nrow(d) == 1)
  ad <- row1(ad, sprintf("| %s | <11 | <11 |", gi), c(gi, sprintf("%d/%d", f$ev, f$n), sprintf("%d/%d", d$ev, d$n)), "补充 Table S19a（A-MOVER，两种分辨率）", paste0(SRC_U24, "：H1b$M$full、H1b$M$d3")) }
# S19d
p <- V$S19d
ad <- rep1(ad, "Components: in-hospital death <11; reoperation 78; AKI stage ≥2 <11;", sprintf("Components: in-hospital death %d; reoperation 78; AKI stage ≥2 %d;", p[["death"]], p[["aki2"]]),
           "补充 Table S19d 组成", paste0(SRC_U24, "：H4$parts"))
# S20b
h <- V$S20b_hepatobiliary; stopifnot(h$m1 == "—", h$p5 == "—")
ad <- row1(ad, "| Procedure | Hepatobiliary | <11 | — | — |", c("Procedure", "Hepatobiliary", fmt(h$n), "—", "—"), "补充 Table S20b（肝胆组台数）", paste0(SRC_U24b, "：X2$sev"))
anc <- "| Arterial line | Yes | 250 | 2.0 (1.0–3.0) | 40 (13–67) |\n"
ad <- rep1(ad, anc, paste0(anc, "\n—: medians were not computed for groups with fewer than 11 cases in the original analysis.\n"), "补充 Table S20b 表注（新增，说明肝胆组为何没有中位数）", "")
for (p_ in c("<11", "hidden", "[n]")) stopifnot(!grepl(p_, ad, fixed = TRUE), !grepl(p_, ms, fixed = TRUE))

# ---------- 3. 文献编号与 S7 例子 ----------
sp <- rd(file.path(MS, "supplement.md"))
sp <- rep1(sp, "(Lipsitch et al., reference 24 of the main text)", "(Lipsitch et al., reference 31 of the main text)", "补充 S5 阴性对照段：Lipsitch 编号", "正文参考文献重编（v3）")
s2 <- rd(file.path(MS, "supplement_S2_checklists.md"))
s2 <- rep1(s2, "von Elm et al. (reference 12 of the main text)", "von Elm et al. (reference 19 of the main text)", "补充 S2：STROBE 编号", "正文参考文献重编（v3）")
s2 <- rep1(s2, "Benchimol et al. (reference 13)", "Benchimol et al. (reference 20)", "补充 S2：RECORD 编号", "正文参考文献重编（v3）")
s7 <- rd(file.path(MS, "supplement_S7_codes.md")); stopifnot(!grepl("S7.6", s7, fixed = TRUE))
s7 <- paste0(sub("\n+$", "\n", s7), "\n", paste(c(
  "## S7.6 Worked examples of the exposure calculation (synthetic series; no patient data)", "",
  "The three series below are taken from the unit tests of the exposure engine (tests/test_exposure_engine.R). The results were computed with the analysis settings (carry-forward cap 15 minutes; artefact range 20–200 mmHg; invasive arterial readings used for the whole surgery only when at least 10 arterial records are available) and can be checked by hand. Times are minutes after operating-room entry; each reading represents the interval until the next reading, for at most 15 minutes, and never beyond operating-room exit.", "",
  "**Example 1: regular readings and the 15-minute cap.** Window 0–60 minutes; non-invasive cuff MAP 70 at 0, 60 at 10, 50 at 20 and 80 at 30 minutes.", "",
  "| Interval (min) | MAP (mmHg) | Minutes | Below 65 | Below 55 | Area below 65 (mmHg·min) |", "| --- | --- | --- | --- | --- | --- |",
  "| 0–10 | 70 | 10 | 0 | 0 | 0 |", "| 10–20 | 60 | 10 | 10 | 0 | (65 − 60) × 10 = 50 |", "| 20–30 | 50 | 10 | 10 | 10 | (65 − 50) × 10 = 150 |",
  "| 30–45 | 80 | 15 (cap) | 0 | 0 | 0 |", "| 45–60 | — | not monitored | — | — | — |", "| Total | | 45 | 20 | 10 | 200 |", "",
  "Cumulative MAP < 65 = 20 minutes; MAP < 55 = 10 minutes; AUC65 = 200 mmHg·min; TWA65 = 200 / 45 = 4.44 mmHg.", "",
  "**Example 2: a monitoring gap longer than the cap.** Window 0–50 minutes; cuff MAP 60 at 0 and 60 at 40 minutes. The reading at 0 minutes covers 0–15 minutes (cap); the 25 minutes from 15 to 40 are a gap and count neither as hypotension nor as normotension; the reading at 40 minutes covers 40–50 minutes (window end). Monitored time = 15 + 10 = 25 minutes; cumulative MAP < 65 = 25 minutes; AUC65 = 5 × 25 = 125 mmHg·min; TWA65 = 5.0 mmHg. Without the cap (carrying the reading at 0 minutes forward to 40 minutes) the result would have been 50 minutes.", "",
  "**Example 3: arterial and cuff readings in the same surgery.** Window 0–30 minutes; cuff MAP 80 at 0 and 20 minutes; arterial MAP 50 at 10, 11 and 12 minutes.", "",
  "- (a) Only 3 arterial records are available (fewer than 10), so the cuff is the data source for the whole surgery and the arterial readings are not used: the cuff reading at 0 covers 0–15 minutes (cap), 15–20 minutes are unmonitored, and the reading at 20 covers 20–30 minutes. Monitored time 25 minutes; cumulative MAP < 65 = 0 minutes.",
  "- (b) The same surgery with 10 arterial MAP records of 50 mmHg at 10, 11, …, 19 minutes: the arterial line becomes the data source and the cuff readings are not used. Readings at 10–18 each cover 1 minute (9 minutes) and the reading at 19 covers 19–30 minutes (window end, within the cap; 11 minutes). Monitored time 20 minutes; cumulative MAP < 65 = 20 minutes; MAP < 55 = 20 minutes; AUC65 = 15 × 20 = 300 mmHg·min; TWA65 = 15.0 mmHg.", "",
  "All four results were reproduced by the exposure engine (R_exposure_engine.R::bp_metrics with its default settings)."), collapse = "\n"), "\n")
LOG[[length(LOG) + 1]] <- data.table(位置 = "补充 S7（supplement_S7_codes.md 末尾）", 原文 = "—", 改为 = "新增 S7.6 人工可核算的例子（3 个合成序列，例 3 两种情形）", 来源 = "tests/test_exposure_engine.R 测试 1、2、4；数值由 bp_metrics 默认参数算出")

# ---------- 4. 合并、编号核对与写出 ----------
sup <- paste0(sub("\n+$", "\n", sp), "\n", ad)
hd <- regmatches(sup, gregexpr("(?m)^## S[0-9]+\\.", sup, perl = TRUE))[[1]]
cnt <- table(factor(as.integer(sub("^## S([0-9]+)\\.$", "\\1", hd)), levels = 1:23)); stopifnot(all(cnt == 1), length(hd) == 23)
refs <- unique(regmatches(ms, gregexpr("Supplementary (Material|Table|Figure)s? S(1[7-9]|2[0-3])[a-z]?", ms, perl = TRUE))[[1]])
has <- vapply(refs, function(r) { id <- sub("^Supplementary (Material|Table|Figure)s? ", "", r)
  if (grepl("Table", r)) grepl(paste0("**Table ", id, "."), sup, fixed = TRUE) || grepl(paste0("**Table ", id), sup, fixed = TRUE) else grepl(paste0("## ", sub("[a-z]$", "", id), "."), sup, fixed = TRUE) }, TRUE)
for (p_ in c("<11", "hidden", "[n]")) for (x in list(ms, sup, s2, s7)) stopifnot(!grepl(p_, x, fixed = TRUE))
wr(ms, file.path(MS, "manuscript.md")); wr(sup, file.path(MS, "supplement.md")); wr(s2, file.path(MS, "supplement_S2_checklists.md")); wr(s7, file.path(MS, "supplement_S7_codes.md"))
L <- rbindlist(LOG)
writeLines(c("# U25a 精确计数与文字替换记录", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U25a_merge.R`；精确数：`R/U25a_exact_counts.R`（只读、不拟合模型；口令只在运行命令的进程环境中设置；两个独立进程各运行一次，结果逐项相同；每个来源先核对同表已公开的数字全部相符）。"), "",
  "依据：作者 2026-10-16 决定稿件写精确数（deviations.md U19 记录；CLAUDE.md §一.4）。本文件不放进 output_safe。", "",
  sprintf("- 补充材料新增部分的表题由「### Table」统一为 S1–S16 的「**Table …**」格式：%d 处。", n_tab),
  sprintf("- 正文引用的补充编号（S17–S23）：%d 个，在补充材料中找不到对应的：%s。", length(refs), if (all(has)) "0" else paste(refs[!has], collapse = "、")), "",
  "| 位置 | 原文 | 改为 | 来源 |", "| --- | --- | --- | --- |",
  sprintf("| %s | %s | %s | %s |", L$位置, gsub("\\|", "\\\\|", L$原文), gsub("\\|", "\\\\|", L$改为), L$来源)), file.path(MS, "U25a_exact_counts_log.md"), useBytes = TRUE)
cat(sprintf("完成：替换与新增 %d 处；表题 %d 处；正文引用 S17–S23 %d 个，缺对应 %d 个\n", nrow(L), n_tab, length(refs), sum(!has)))
