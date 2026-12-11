# ============================================================
# U34 收尾：两次独立运行（derived_local/U34/run1、run2）的输出逐字节比较；通过后写报告
#   精确数版 → manuscript/_supp_parts/U34_results_exact.md（补充内容为单独一节）；<11 版 → output_safe/U34_results.md（计数 1–10 显示为 <11）
#   聚合一组的缺口来源只引用 U30 的 b3 分钟数（manuscript/_supp_parts/U30_results_exact.md），不重算。只描述，不设检验
#   结构同 R/U33_finalize.R。运行：Rscript --vanilla R/U34_finalize.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
R1 <- file.path("derived_local", "U34", "run1"); R2 <- file.path("derived_local", "U34", "run2")
f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE)); stopifnot(identical(f1, f2), length(f1) > 0)
m1 <- unname(tools::md5sum(file.path(R1, f1))); m2 <- unname(tools::md5sum(file.path(R2, f2))); same <- m1 == m2
writeLines(c("# U34：两次独立运行的比较", "", "| 文件 | run1 MD5 | run2 MD5 | 逐字节相同 |", "|---|---|---|---|", sprintf("| `%s` | `%s` | `%s` | %s |", f1, m1, m2, ifelse(same, "是", "**否**")), "",
             sprintf("结论：%s", if (all(same)) "PASS（两次运行逐字节相同）" else "FAIL")), file.path("output_safe", "U34_runs_compare.md"), useBytes = TRUE)
if (!all(same)) stop("两次运行不一致")
POPS <- c(R0 = "Discovery cohort (MOVER)", C = "Confirmation cohort (MOVER)", VDB = "VitalDB")
rd <- function(f) rbindlist(lapply(names(POPS), function(p) fread(file.path(R1, sprintf("U34_%s_%s.csv", p, f)), encoding = "UTF-8")))
A <- rd("A"); CK <- rd("B_check"); CR <- rd("B_cross"); STT <- rd("B_state"); KEY <- rd("B_key"); CUF <- rd("B_cuff")
stopifnot(all(A$无法判定 == A$第4项无法确定), all(CK$U相同 == CK$病例))
# U30 的 b3（只引用）：表中「b3 validity: invalid window, no cuff value (uncovered)」一行的三个分钟数
u30 <- readLines(file.path("manuscript", "_supp_parts", "U30_results_exact.md"), encoding = "UTF-8", warn = FALSE)
b3l <- grep("b3 validity: invalid window, no cuff value (uncovered)", u30, fixed = TRUE, value = TRUE); stopifnot(length(b3l) == 1)
b3 <- trimws(strsplit(b3l, "|", fixed = TRUE)[[1]])[3:5]; stopifnot(identical(sub(" .*$", "", b3), c("700.0", "411.0", "242.0")))
U30N <- c("320", "534", "745")

cnt <- function(v, mask) { if (is.na(v)) return("—"); v <- round(v); if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }
f1d <- function(x) if (is.na(x)) "—" else formatC(x, format = "f", digits = 1, big.mark = ","); f2d <- function(x) if (is.na(x)) "—" else sprintf("%.2f", x)
pc <- function(n, d) if (is.na(d) || d == 0) "—" else sprintf("%.1f%%", 100 * n / d)
np <- function(n, d, mask) if (mask && !is.na(n) && round(n) >= 1 && round(n) <= 10) "<11" else sprintf("%s (%s)", cnt(n, mask), pc(n, d))   # <11 版：被遮蔽的计数不附百分比（否则可反推）
mi <- function(m, a, b, f = f1d) if (is.na(m)) "—" else sprintf("%s (%s–%s)", f(m), f(a), f(b))
row <- function(lab, cells) sprintf("| %s | %s |", lab, paste(cells, collapse = " | "))
per <- function(fun) vapply(names(POPS), fun, "")
HEAD <- c(sprintf("| | %s |", paste(POPS, collapse = " | ")), "|---|---|---|---|")
CMB <- list(c("规格组合", "全部", "Specification combination, full resolution, >15 minutes (main analysis): all cases"),
            c("规格组合", "动脉线", "Specification combination, full resolution, >15 minutes: arterial-line cases"),
            c("规格组合", "其他", "Specification combination, full resolution, >15 minutes: other cases"),
            c("引擎组合", "全部", "Engine combination, >15 minutes: all cases"),
            c("规格组合，五分钟中位数（起点 0）", "动脉线", "Specification combination with five-minute medians (start 0), >15 minutes: arterial-line cases"))
SUBL <- c(全部 = "All cases", 动脉线 = "Arterial-line cases", 其他 = "Other cases"); STL <- c(flag = "Flagged regardless", indet = "Indeterminate", noflag = "Not flagged regardless")

build <- function(mask) {
  L <- c("**Table A. Indeterminate cases: minutes of hypotension in the uncovered time that would change the classification**", "", HEAD)
  for (cb in CMB) { g <- function(p) A[队列 == p & 组合 == cb[1] & 子集 == cb[2]]
    L <- c(L, row(sprintf("***%s***", cb[3]), c("", "", "")),
           row("Cases; indeterminate, n (% of cases)", per(function(p) { x <- g(p); sprintf("%s; %s", cnt(x$病例, mask), np(x$无法判定, x$病例, mask)) })),
           row("Minutes needed, D = 15 − H: median (IQR)", per(function(p) { x <- g(p); mi(x$D_中位数, x$D_P25, x$D_P75) })),
           row("&nbsp;&nbsp;D: minimum–maximum", per(function(p) { x <- g(p); if (is.na(x$D_最小)) "—" else sprintf("%s–%s", f1d(x$D_最小), f1d(x$D_最大)) })),
           row("&nbsp;&nbsp;D ≤ 1 minute, n (%)", per(function(p) { x <- g(p); np(x$D_le1, x$无法判定, mask) })),
           row("&nbsp;&nbsp;D ≤ 5 minutes, n (%)", per(function(p) { x <- g(p); np(x$D_le5, x$无法判定, mask) })),
           row("&nbsp;&nbsp;D ≤ 10 minutes, n (%)", per(function(p) { x <- g(p); np(x$D_le10, x$无法判定, mask) })),
           row("Uncovered minutes, U: median (IQR)", per(function(p) { x <- g(p); mi(x$U_中位数, x$U_P25, x$U_P75) })),
           row("Share of the uncovered time that must be below 65, D/U: median (IQR)", per(function(p) { x <- g(p); mi(x$DU_中位数, x$DU_P25, x$DU_P75, f2d) }))) }
  L <- c(L, row("***Source of the uncovered time***", c("", "", "")),
         row("Specification combination, full resolution", rep("All uncovered time is time beyond the 5-minute carry-forward limit with no reading (by construction)", 3)),
         row("Engine combination, arterial-line cases: time that the discarded cuff readings could have covered", rep("Not distinguishable from the existing files", 3)),
         row(sprintf("Five-minute medians: minutes below 65 that became uncovered because the window was invalid and no cuff value was available (U30, b3; arterial-line cases, n = %s / %s / %s), minutes (%% of all minutes below 65 lost on aggregation)", U30N[1], U30N[2], U30N[3]), b3))
  L <- c(L, "", "**Table B. Indeterminate classification, monitoring gaps and BP-02 (specification combination, full resolution, >15 minutes)**", "", HEAD,
         row("Per-case check: uncovered minutes recomputed from the readings equal the registered values, n / N", per(function(p) { x <- CK[队列 == p]; sprintf("%s / %s", cnt(x$U相同, mask), cnt(x$病例, mask)) })))
  for (s in names(SUBL)) {
    L <- c(L, row(sprintf("***B1. BP-03 status × BP-02 gap (>10 minutes between consecutive readings): %s***", tolower(SUBL[[s]])), c("", "", "")))
    for (k in names(STL)) L <- c(L, row(sprintf("%s: cases; with a >10-minute gap, n (%%); without", STL[[k]]),
      per(function(p) { x <- CR[队列 == p & 子集 == s & 状态 == k]; sprintf("%s; %s; %s", cnt(x$病例, mask), np(x$有10分钟以上缺口, x$病例, mask), cnt(x$无, mask)) }))) }
  for (s in names(SUBL)) {
    L <- c(L, row(sprintf("***B2. Longest interval between consecutive readings (L) and number of intervals >5 minutes (N5): %s***", tolower(SUBL[[s]])), c("", "", "")))
    for (k in names(STL)) L <- c(L, row(sprintf("%s: L, minutes, median (IQR); N5, median (IQR)", STL[[k]]),
      per(function(p) { x <- STT[队列 == p & 子集 == s & 状态 == k]; sprintf("%s; %s", mi(x$L_中位数, x$L_P25, x$L_P75), mi(x$N5_中位数, x$N5_P25, x$N5_P75)) })),
      row("&nbsp;&nbsp;time after the last reading (T), minutes, median (IQR); T >5 minutes, n", per(function(p) { x <- STT[队列 == p & 子集 == s & 状态 == k]; sprintf("%s; %s", mi(x$T_中位数, x$T_P25, x$T_P75), cnt(x$T_gt5, mask)) }))) }
  L <- c(L, row("***B3. Indeterminate cases by the longest interval between consecutive readings***", c("", "", "")))
  for (s in names(SUBL)) { g <- function(p) KEY[队列 == p & 子集 == s]
    L <- c(L, row(sprintf("%s: indeterminate, n", SUBL[[s]]), per(function(p) cnt(g(p)$无法判定, mask))),
           row("&nbsp;&nbsp;longest interval ≤5 minutes (uncovered time only after the last reading), n (%)", per(function(p) { x <- g(p); np(x$L_le5, x$无法判定, mask) })),
           row("&nbsp;&nbsp;**longest interval >5 and ≤10 minutes (not detected by BP-02), n (%)**", per(function(p) { x <- g(p); np(x$L_5_10, x$无法判定, mask) })),
           row("&nbsp;&nbsp;longest interval >10 minutes (detected by BP-02), n (%)", per(function(p) { x <- g(p); np(x$L_gt10, x$无法判定, mask) }))) }
  L <- c(L, row("***B4. Intervals between consecutive cuff readings, other (non-arterial-line) cases***", c("", "", "")))
  for (gp in c("无法判定", "可以判定")) { g <- function(p) CUF[队列 == p & 组 == gp]
    L <- c(L, row(sprintf("%s: cases; cases with ≥1 cuff interval; intervals", if (gp == "无法判定") "Indeterminate" else "Determinable (flagged or not flagged regardless)"),
                  per(function(p) { x <- g(p); sprintf("%s; %s; %s", cnt(x$病例, mask), cnt(x$有袖带间隔的病例, mask), cnt(x$间隔个数, mask)) })),
           row("&nbsp;&nbsp;interval, minutes, median (IQR)", per(function(p) { x <- g(p); mi(x$间隔_中位数, x$间隔_P25, x$间隔_P75) })),
           row("&nbsp;&nbsp;intervals >5 minutes, n (% of intervals)", per(function(p) { x <- g(p); np(x$间隔_gt5, x$间隔个数, mask) }))) }
  L }
NOTE <- c("Post hoc description (plan protocol/U34_plan.md, tag u34-plan-r1); exposure data only; no tests. Table A uses the registered per-case results of module M (v3-real-r1) without recomputing exposure; the number of indeterminate cases equals module M item 4 in every row. Indeterminate: H ≤ 15 < H + U, where H is the minutes below 65 mmHg and U the uncovered minutes in the window.",
  "D = 15 − H is the number of minutes, under the rules, by which the classification falls short of being flagged: an indeterminate case would be flagged if more than D of its uncovered minutes were below 65 mmHg. D is not the probability that hypotension actually occurred in the gaps. IQR, interquartile range. VitalDB minutes are not whole numbers (per-minute series and window limits not on whole minutes).",
  "Table B: readings and window of the specification combination (valid readings 20–200 mmHg, both sources combined; MOVER readings at whole minutes as in the registered rule; VitalDB per-minute series). BP-02 (MPOG SDF Appendix 2, Version 2020, document pages 9–10) records a gap when more than ten minutes pass between consecutive blood-pressure readings, invasive or non-invasive; its window was approximated by the specification window (no data-capture times in either database), and its exclusions were not applied (same cases as module M item 4). The time after the last reading is not a gap under BP-02 but counts towards U under BP-03.",
  "Intervals are intervals between readings as recorded in the databases; they do not represent the actual clinical measurement frequency and cannot be used to judge compliance with monitoring standards.")
writeLines(c("**Minutes needed to change the classification of indeterminate cases; monitoring gaps and BP-02 (U34, post hoc; exposure data only).**", "", build(FALSE), "", paste0("*", NOTE, "*")),
           file.path("manuscript", "_supp_parts", "U34_results_exact.md"), useBytes = TRUE)
writeLines(c("# U34：无法判定病例距离改变分类还差多少分钟；无法判定与监测缺口、BP-02（output_safe 版：计数 1–10 显示为 <11）", "",
             "两次独立运行逐字节相同（见 `output_safe/U34_runs_compare.md`）。登记结果不变，仍以 v3-real-r1 为准。", "", build(TRUE), "", paste0("*", NOTE, "*")),
           file.path("output_safe", "U34_results.md"), useBytes = TRUE)
cat("U34 report written; runs identical\n")
