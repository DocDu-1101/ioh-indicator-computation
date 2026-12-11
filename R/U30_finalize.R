# ============================================================
# U30 收尾：两次独立运行（derived_local/U30/run1、run2）的输出逐字节比较；通过后写报告
#   精确数版 → manuscript/_supp_parts/U30_results_exact.md（供补充材料 S11）；<11 版 → output_safe/U30_results.md（计数 1–10 显示为 <11；分钟数不是人数，照写）
#   主表每个队列一列；行：A 的 9 格（>15，另附 ≥15）、B 的时间账目（b1–b4、b2b + b3、时间位置、反方向）、C 的两种口径、D 的两个变体；起点 1–4 与沿用 15 分钟的一对另列范围
#   只描述算法记录了多少低血压、分类在哪一步改变；不是生理上的真假，不设检验
#   运行：Rscript --vanilla R/U30_finalize.R
# ============================================================
R1 <- file.path("derived_local", "U30", "run1"); R2 <- file.path("derived_local", "U30", "run2")
f1 <- sort(list.files(R1)); f2 <- sort(list.files(R2)); stopifnot(identical(f1, f2), "U30_tables.csv" %in% f1)
m1 <- unname(tools::md5sum(file.path(R1, f1))); m2 <- unname(tools::md5sum(file.path(R2, f2))); same <- m1 == m2
writeLines(c("# U30：两次独立运行的比较", "", "| 文件 | run1 MD5 | run2 MD5 | 逐字节相同 |", "|---|---|---|---|", sprintf("| `%s` | `%s` | `%s` | %s |", f1, m1, m2, ifelse(same, "是", "**否**")), "",
             sprintf("结论：%s", if (all(same)) "PASS（两次运行逐字节相同）" else "FAIL")), file.path("output_safe", "U30_runs_compare.md"), useBytes = TRUE)
if (!all(same)) stop("两次运行不一致")
T <- read.csv(file.path(R1, "U30_tables.csv"), stringsAsFactors = FALSE, encoding = "UTF-8", na.strings = ""); T$dist[is.na(T$dist)] <- ""; T$boundary[is.na(T$boundary)] <- ""
POP <- c(R0 = "Discovery cohort (MOVER, n = 320)", C = "Confirmation cohort (MOVER, n = 534)", VDB = "VitalDB (n = 745)")
get <- function(part, row, col = NULL, boundary = NULL, pop) { r <- T[T$part == part & T$row == row & T$pop == pop & (is.null(col) | T$col %in% col) & (is.null(boundary) | T$boundary %in% boundary), ]
  stopifnot(nrow(r) == 1); r }
cnt <- function(v, mask) { v <- round(v); if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }
mn <- function(v) sprintf("%.1f", v)
LEVN <- c(flag = "flagged regardless", indet = "indeterminate", noflag = "not flagged regardless")
build <- function(mask) {
  row3 <- function(lab, f) sprintf("| %s | %s |", lab, paste(vapply(names(POP), f, ""), collapse = " | "))
  L <- c(sprintf("| | %s |", paste(POP, collapse = " | ")), paste0("|", strrep("---|", 4)))
  L <- c(L, "| **A. Cases: full resolution (rows) × five-minute medians (columns), >15 minutes** | | | |")
  for (a in names(LEVN)) for (b in names(LEVN)) L <- c(L, row3(sprintf("%s → %s", LEVN[[a]], LEVN[[b]]), function(p) cnt(get("A", a, b, ">15", p)$value, mask)))
  L <- c(L, "| *Same, ≥15 minutes (sensitivity): flagged regardless → not flagged regardless / indeterminate* | | | |",
         row3("flagged regardless → indeterminate (≥15)", function(p) cnt(get("A", "flag", "indet", "≥15", p)$value, mask)), row3("flagged regardless → not flagged regardless (≥15)", function(p) cnt(get("A", "flag", "noflag", "≥15", p)$value, mask)))
  L <- c(L, "| **B. Time ledger, minutes summed over patients (B below 65; N covered, not below 65; U uncovered)** | | | |")
  for (a in c("B", "N", "U")) for (b in c("B", "N", "U")) L <- c(L, row3(sprintf("%s → %s: total minutes; per patient mean; median (IQR)", a, b), function(p) { r <- get("B_transition", a, b, pop = p); sprintf("%s; %s", mn(r$value), r$dist) }))
  L <- c(L, row3("Minutes below 65 lost on aggregation (B → non-B)", function(p) mn(get("B_cause", "B→non-B total", pop = p)$value)))
  CL <- c(b1 = "b1 median: a valid median ≥65 was used", b2a = "b2a source, valid window: a higher cuff value ≥65 was used", b2b = "b2b source, invalid window: filled by a cuff value ≥65", b3 = "b3 validity: invalid window, no cuff value (uncovered)", b4 = "b4 other")
  for (cc in names(CL)) L <- c(L, row3(paste0("&nbsp;&nbsp;", CL[[cc]]), function(p) { r <- get("B_cause", cc, pop = p); sprintf("%s (%s)", mn(r$value), sub(" of B→non-B", "", r$dist)) }))
  L <- c(L, row3("&nbsp;&nbsp;validity rule in total (b2b + b3)", function(p) { r <- get("B_cause", "b2b+b3 (validity rule)", pop = p); sprintf("%s (%s)", mn(r$value), sub(" of B→non-B", "", r$dist)) }),
         row3("Reverse direction: minutes not below 65 at full resolution but below 65 after aggregation", function(p) mn(get("B_cause", "non-B→B total (reverse direction)", pop = p)$value)))
  POS <- c("first window", "middle", "last window", "outside arterial monitoring", "no arterial record")
  for (cc in c("b1", "b2a", "b2b", "b3")) L <- c(L, row3(sprintf("&nbsp;&nbsp;%s by position (first window / middle / last window / outside arterial monitoring)", cc), function(p) {
    v <- vapply(POS[1:4], function(ps) { r <- T[T$part == "B_position" & T$row == cc & T$col == ps & T$pop == p, ]; if (nrow(r)) r$value else 0 }, 0); paste(mn(v), collapse = " / ") }))
  for (b in c(">15", "≥15")) { L <- c(L, sprintf("| **C. Cases flagged regardless at full resolution but not after aggregation, %s minutes** | | | |", b),
      row3("cases", function(p) cnt(get("C", "cases (flagged regardless at full resolution, not after aggregation)", boundary = b, pop = p)$value, mask)))
    if (all(vapply(names(POP), function(p) get("C", "cases (flagged regardless at full resolution, not after aggregation)", boundary = b, pop = p)$value > 0, TRUE))) {
      for (cc in c("b1", "b2a", "b2b", "b3")) L <- c(L, row3(sprintf("&nbsp;&nbsp;restored by %s alone", cc), function(p) cnt(get("C", sprintf("restored by %s alone", cc), "single", b, p)$value, mask)))
      L <- c(L, row3("&nbsp;&nbsp;restored by at least one class alone", function(p) cnt(get("C", "restored by at least one class alone", "single", b, p)$value, mask)),
             row3("&nbsp;&nbsp;needing two or more classes", function(p) cnt(get("C", "needing two or more classes (b1–b3)", "single", b, p)$value, mask)))
      for (cc in c("b1", "b2a", "b2b", "b3", "b4")) L <- c(L, row3(sprintf("&nbsp;&nbsp;largest loss from %s", cc), function(p) cnt(get("C", sprintf("largest loss: %s", cc), "largest", b, p)$value, mask))) } }
  DV <- c(D_Da = "D-a: medians, any reading makes a window valid", D_Db = "D-b: five-minute point sample")
  for (v in names(DV)) { L <- c(L, sprintf("| **%s (>15 minutes)** | | | |", DV[[v]]))
    for (s in c("flag", "indet", "noflag")) L <- c(L, row3(sprintf("&nbsp;&nbsp;%s", LEVN[[s]]), function(p) cnt(get(v, sprintf("states (variant): %s", s), pop = p)$value, mask)))
    for (a in names(LEVN)) for (b in names(LEVN)) if (a != b) L <- c(L, row3(sprintf("&nbsp;&nbsp;full resolution %s → %s", LEVN[[a]], LEVN[[b]]), function(p) cnt(get(v, a, b, ">15", p)$value, mask)))
    L <- c(L, row3("&nbsp;&nbsp;net difference in flagged proportion, percentage points (95% CI)", function(p) { r <- get(v, "net difference in flagged proportion (95% CI)", pop = p)
      lim <- as.numeric(strsplit(r$dist, " to ", fixed = TRUE)[[1]]); sprintf("%.1f (%.1f to %.1f)", 100 * r$value, 100 * lim[1], 100 * lim[2]) })) }
  L <- c(L, "| **Ranges: window starts 1–4 (min–max) and the 15-minute carry-forward pair** | | | |")
  for (a in c("flag")) for (b in c("indet", "noflag")) L <- c(L, row3(sprintf("%s → %s: starts 1–4; carry-forward 15", LEVN[[a]], LEVN[[b]]), function(p) {
    v <- vapply(c("R_p1", "R_p2", "R_p3", "R_p4"), function(nm) get(nm, a, b, ">15", p)$value, 0); sprintf("%s–%s; %s", cnt(min(v), mask), cnt(max(v), mask), cnt(get("R_c15", a, b, ">15", p)$value, mask)) }))
  for (cc in c("b1", "b2a", "b2b", "b3")) L <- c(L, row3(sprintf("%s minutes: starts 1–4; carry-forward 15", cc), function(p) {
    v <- vapply(c("R_p1", "R_p2", "R_p3", "R_p4"), function(nm) get(nm, cc, "minutes", "", p)$value, 0); sprintf("%s–%s; %s", mn(min(v)), mn(max(v)), mn(get("R_c15", cc, "minutes", "", p)$value)) }))
  L }
NOTE <- c("Post hoc and descriptive (plan protocol/U30_plan.md, tag u30-plan-r1); exposure data only; arterial-line cases. Specification combination (higher of two sources, 5-minute carry-forward), full resolution against five-minute medians at window start 0. Minutes are summed over elementary time intervals, not rounded to whole minutes; per-patient values are mean; median (IQR).",
  "The table describes how much hypotension the algorithm records and at which step the classification changes; it does not say which classification is physiologically true. No tests are made.")
b4 <- T[T$part == "B_b4_detail", ]
ex <- c("**Decomposition of the effect of five-minute median aggregation (U30, post hoc; exposure data only).**", "", build(FALSE), "", paste0("*", NOTE, "*"),
        if (nrow(b4)) c("", "b4 (other) detail:", sprintf("- %s: %s: %.1f minutes", b4$pop, b4$row, b4$value)))
writeLines(ex, file.path("manuscript", "_supp_parts", "U30_results_exact.md"), useBytes = TRUE)
writeLines(c("# U30：五分钟中位数聚合效应的分解（output_safe 版：病例计数 1–10 显示为 <11）", "", "两次独立运行逐字节相同（见 `output_safe/U30_runs_compare.md`）。登记结果不变，仍以 v3-real-r1 为准。", "", build(TRUE), "", paste0("*", NOTE, "*")),
           file.path("output_safe", "U30_results.md"), useBytes = TRUE)
lost <- vapply(names(POP), function(p) get("B_cause", "B→non-B total", pop = p)$value, 0); b4v <- vapply(names(POP), function(p) get("B_cause", "b4", pop = p)$value, 0)
if (any(b4v > 0.05 * lost)) message("b4 exceeds 5% of B→non-B in: ", paste(names(POP)[b4v > 0.05 * lost], collapse = ", "))
cat("U30 report written; runs identical\n")
