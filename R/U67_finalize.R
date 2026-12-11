# ============================================================
# U67 收尾：两次运行（derived_local/U67/run1、run2）逐字节比较 → output_safe/U67_runs_compare.md；
#   写报告：manuscript/_supp_parts/U67_results_exact.md（精确数版，英文，拟为补充材料 S11.10 的草稿）与 output_safe/U67_results.md（计数 1–10 显示为 <11，被遮蔽的计数不附百分比）
#   只读 R/U67_run.R 写出的汇总 CSV；不读取任何结局字段，不打印逐行数据。两次运行不是逐字节相同时只写比较报告，不写结果（停下条件）
#   运行：Rscript --vanilla R/U67_finalize.R（调试：Rscript --vanilla R/U67_finalize.R dev<k>，两次都读 dev<k>，报告另存到 manuscript/_u67_build/）
# ============================================================
suppressPackageStartupMessages(library(data.table))
md5 <- function(f) unname(tools::md5sum(f)); POPS <- c("C", "R0", "VDB")
TEST <- commandArgs(TRUE)[1]; TEST <- if (is.na(TEST)) "" else TEST; stopifnot(TEST == "" || grepl("^dev[0-9]+$", TEST))
R1 <- file.path("derived_local", "U67", if (nzchar(TEST)) TEST else "run1"); R2 <- file.path("derived_local", "U67", if (nzchar(TEST)) TEST else "run2")
for (p in POPS) stopifnot(file.exists(file.path(R1, paste0(".done_", p))), file.exists(file.path(R2, paste0(".done_", p))))
f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE))
same_set <- identical(f1, f2); m1 <- md5(file.path(R1, f1)); m2 <- if (same_set) md5(file.path(R2, f2)) else character()
same <- same_set && identical(unname(m1), unname(m2))
CMPF <- if (nzchar(TEST)) file.path("manuscript", "_u67_build", "U67_runs_compare_devtest.md") else file.path("output_safe", "U67_runs_compare.md")
writeLines(c("# U67：两次独立运行的比较（R/U67_finalize.R 自动生成）", "", sprintf("生成：%s。run1：`%s`；run2：`%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), R1, R2), "",
  sprintf("结论：%s", if (same) "两次运行的全部输出文件逐字节相同" else "**两次运行不是逐字节相同（停下）**"), "",
  sprintf("- 文件：run1 %d 个，run2 %d 个；文件名相同：%s", length(f1), length(f2), if (same_set) "是" else "**否**"), "",
  "| 文件 | run1 MD5 | run2 MD5 | 相同 |", "|---|---|---|---|",
  sprintf("| %s | %s | %s | %s |", f1, unname(m1), if (same_set) unname(m2) else "—", if (same_set) ifelse(unname(m1) == unname(m2), "是", "**否**") else "—")), CMPF, useBytes = TRUE)
if (!same) stop("两次运行不是逐字节相同")
rdc <- function(p, k) fread(file.path(R1, sprintf("U67_%s_%s.csv", p, k)), encoding = "UTF-8")
FL <- lapply(setNames(POPS, POPS), rdc, k = "flow"); A <- lapply(setNames(POPS, POPS), rdc, k = "A"); B <- lapply(setNames(POPS, POPS), rdc, k = "B"); CK <- lapply(setNames(POPS, POPS), rdc, k = "checks")
CT <- rdc("C", "C")
gv <- function(p, item) { x <- CK[[p]]; v <- x$value[x$item == item]; stopifnot(length(v) == 1); v }
stopifnot(gv("C", "C_final_cohort_metrics_equal_C0b3") == "1690 cases", gv("R0", "R0_adequacy_and_metrics_equal_exposure_ioh") == "823 cases", gv("VDB", "VDB_adequate_equal_cohort_r2_ids_main") == "1363",
          all(vapply(POPS, function(p) gv(p, "B_rows_sum_consistent") == "TRUE", TRUE)), gv("C", "C_included_equal_Table1_confirmation_column") != "")
fv <- function(p, item) { x <- FL[[p]]; v <- x$n[x$item == item]; stopifnot(length(v) == 1); v }
COH <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
fn <- function(k) format(k, big.mark = ",", trim = TRUE)
f2z <- function(v) { s <- sprintf("%.2f", v); if (s == "-0.00") "0.00" else s }
build <- function(MASK) {
  small <- function(k) MASK & !is.na(k) & k >= 1 & k <= 10
  nk <- function(k) ifelse(small(k), "<11", fn(k))
  np <- function(k, d) ifelse(small(k), "<11", ifelse(d > 0, sprintf("%s (%.1f)", fn(k), 100 * k / d), fn(k)))
  pc <- function(k, d) if (small(k) || small(d) || d == 0) "—" else sprintf("%.1f", 100 * k / d)
  L <- c("### S11.10 Cases excluded for inadequate blood-pressure data (post hoc)", "",
    "Post hoc and descriptive, using exposure data and the non-outcome variables of Table 1 only (plan, public code repository: protocol/U67_plan.md, committed before running; tags u67-plan-r1 and u67-r1; two independent runs byte-identical). No outcome data were read.", "",
    if (MASK) "*This version follows the internal output rule: counts of 1 to 10 are shown as <11, without percentages, and standardized differences that depend on such counts are not shown. The exact-count version is manuscript/_supp_parts/U67_results_exact.md.*" else character(), if (MASK) "" else character(),
    "Each cohort's selection was rebuilt to the step that required adequate intraoperative blood-pressure data, with the frozen functions of the original selection: at least 10 valid readings (MAP 20–200 mmHg) in the engine window and coverage of at least 50%, where coverage is the number of minutes represented by valid readings (each carried forward for up to 15 minutes) divided by the window length, as in S11.9. The engine window is operating-room entry to exit (anesthesia start to end when either time is missing) in MOVER and anesthesia start to end in VitalDB, where the per-minute median series is used. In VitalDB, one earlier step of the original selection (excluding records whose discharge preceded the end of surgery) was not repeated, because it requires a discharge time; it had excluded no case (1,378 before and after), so the rebuilt cases are the same, as the counts below confirm.", "")
  # ---------- 流程 ----------
  L <- c(L, "**Table S11.10a.** Cases before and after the blood-pressure data step.", "", "| | Confirmation cohort (MOVER) | Discovery cohort (MOVER) | VitalDB |", "|---|---|---|---|")
  rowf <- function(lab, f) sprintf("| %s | %s | %s | %s |", lab, f("C"), f("R0"), f("VDB"))
  L <- c(L, rowf("Cases before this step, n (patients)", function(p) sprintf("%s (%s)", nk(fv(p, "before_cases")), nk(fv(p, "before_patients")))),
    rowf("Adequate blood-pressure data, n (patients)", function(p) sprintf("%s (%s)", nk(fv(p, "adequate_cases")), nk(fv(p, "adequate_patients")))),
    rowf("Excluded, n (% of cases before this step)", function(p) np(fv(p, "excluded_cases"), fv(p, "before_cases"))),
    rowf("Patients with an excluded case, n", function(p) nk(fv(p, "excluded_patients"))),
    rowf("  of whom with another case with adequate data, n", function(p) nk(fv(p, "excluded_patients_with_another_adequate_case"))),
    rowf("  of whom in the final cohort, n", function(p) nk(fv(p, "excluded_patients_in_final_cohort"))),
    rowf("Final cohort, n", function(p) nk(fv(p, "final_cohort"))), "",
    "*Cases are operations (MOVER) or recordings (VitalDB); patients are counted by medical record number (MOVER) or subject identifier (VitalDB). Between this step and the final cohort, the MOVER cohorts also excluded dialysis or end-stage renal disease and kept the first eligible operation per patient (discovery cohort: also complete covariates; Fig. 1). In VitalDB, patients with two or more operations had been excluded before this step.*", "")
  # ---------- A ----------
  RL <- c(no_valid_reading = "No valid reading in the engine window", readings_1_9 = "1–9 valid readings", `coverage_lt_0.50` = "10 or more valid readings, coverage below 50%", window_undefined = "Engine window undefined")
  ga <- function(p, k_, i_) { x <- A[[p]]; x <- x[x$kind == k_ & x$item == i_]; stopifnot(nrow(x) == 1); x }                    # 参数名不与列名相同（data.table 的作用域）
  exc <- function(p) fv(p, "excluded_cases")
  L <- c(L, "**Table S11.10b.** Reasons for exclusion (mutually exclusive, assigned in this order) and description of the excluded cases.", "", "| | Confirmation cohort (MOVER) | Discovery cohort (MOVER) | VitalDB |", "|---|---|---|---|",
    rowf("Excluded cases, n", function(p) nk(exc(p))))
  for (r in names(RL)) if (r != "window_undefined" || any(vapply(POPS, function(p) ga(p, "reason", r)$n > 0, TRUE))) L <- c(L, rowf(paste0("  ", RL[[r]], ", n (%)"), function(p) np(ga(p, "reason", r)$n, exc(p))))
  qd <- function(x, d) if (x$n == 0 || small(x$n)) "—" else sprintf(sprintf("%%.%df (%%.%df–%%.%df)", d, d, d), x$median, x$q1, x$q3)
  L <- c(L, rowf("Window length, min, median (IQR)", function(p) qd(ga(p, "describe", "window_min"), 0)),
    rowf("Valid readings in the window, n, median (IQR)", function(p) qd(ga(p, "describe", "valid_readings"), 0)),
    rowf("Coverage, %, median (IQR)", function(p) { x <- ga(p, "describe", "coverage"); if (x$n == 0 || small(x$n)) "—" else sprintf("%.1f (%.1f–%.1f)", 100 * x$median, 100 * x$q1, 100 * x$q3) }),
    rowf("Arterial line (Table 1 definition), n (%)", function(p) np(ga(p, "count", "arterial_line_table1_definition")$n, exc(p))),
    rowf("Any valid arterial reading in the window, n (%)", function(p) np(ga(p, "count", "any_valid_arterial_reading_in_window")$n, exc(p))), "",
    "*Coverage is undefined, and not included in its median, for cases without a valid reading. The Table 1 definition of an arterial line requires at least 10 valid arterial readings in the window, so it cannot apply to cases with fewer than 10 readings; the last row counts cases with at least one valid arterial reading.*", "")
  # ---------- B ----------
  CAT <- c("flag", "indet", "noflag", "uncomputable"); CL <- c(flag = "Flagged", indet = "Indeterminate", noflag = "Not flagged", uncomputable = "Not computable")
  RW <- c(adequate = "Adequate data", excluded = "Excluded", total = "Total")
  bt <- function(bb, u, tab, title) {
    out <- c(sprintf("**Table S11.10%s.** %s", tab, title), "", "| Cohort | Cases | n | Flagged, n (%) | Indeterminate, n (%) | Not flagged, n (%) | Not computable, n (%) | Indeterminate, % | Indeterminate or not computable, % |", "|---|---|---|---|---|---|---|---|---|")
    for (p in POPS) for (r in names(RW)) { x <- B[[p]][boundary == bb & subset == u & row == r]; stopifnot(nrow(x) == 1)
      out <- c(out, sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s |", if (r == "adequate") COH[[p]] else "", RW[[r]], nk(x$N), np(x$flag, x$N), np(x$indet, x$N), np(x$noflag, x$N), np(x$uncomputable, x$N),
        pc(x$indet, x$N), pc(x$indet + x$uncomputable, x$N))) }
    c(out, "") }
  L <- c(L, "**Classification under the specification approximation.** All cases before the blood-pressure step were classified with the frozen functions of the registered module M (specification approximation at full resolution, 5-minute carry-forward, the higher of the two sources). H is the number of minutes with MAP below 65 mmHg and U the number of minutes in the specification window not covered by any valid value after carry-forward. Under the primary rule (>15 minutes) a case is flagged if H > 15, indeterminate if H ≤ 15 < H + U and not flagged if H + U ≤ 15; under the sensitivity rule (≥15 minutes) flagged if H ≥ 15, indeterminate if H < 15 ≤ H + U and not flagged if H + U < 15. A case is not computable when its specification window is undefined (for example, no valid reading at or after the window start). Arterial-line cases are those with at least 10 valid arterial records in the engine window (the condition of module M). For the cases of each final cohort, the classifications equal the registered module M results after the correction described in Supplementary Material S2 (tag u42-d3fix-r1) case by case.", "",
    bt("gt", "all", "c", "Classification of all cases before the blood-pressure step, primary rule (more than 15 minutes)."),
    bt("ge", "all", "d", "Classification of all cases before the blood-pressure step, sensitivity rule (15 minutes or more)."),
    bt("gt", "arterial", "e", "Arterial-line cases, primary rule (more than 15 minutes)."),
    bt("gt", "other", "f", "Other cases (cuff only), primary rule (more than 15 minutes)."),
    bt("ge", "arterial", "g", "Arterial-line cases, sensitivity rule (15 minutes or more)."),
    bt("ge", "other", "h", "Other cases (cuff only), sensitivity rule (15 minutes or more)."),
    "*Not computable is not a classification result. The classification of excluded cases shows only where they would fall if they were included; it does not represent their true exposure to hypotension.*", "")
  # ---------- C ----------
  ng <- CT[variable == "Age, yr"]; nE <- ng[group == "excluded"]$n_group; nI <- ng[group == "included"]$n_group
  L <- c(L, "**Characteristics of excluded and included cases (confirmation cohort).** Variables are the non-outcome rows of Table 1 with the same definitions; comorbidities of the excluded operations were coded with the covariate functions of the confirmation-cohort selection, which read no outcome. Values are n (%) or median (IQR); percentages use the non-missing values of each group. Standardized differences are the excluded group minus the included group (continuous: difference in means divided by the pooled standard deviation; binary and each level of a categorical variable: difference in proportions divided by √[(p₁(1 − p₁) + p₂(1 − p₂))/2]).", "",
    sprintf("**Table S11.10i.** Confirmation cohort (MOVER): operations excluded at the blood-pressure step and patients of the final cohort."), "",
    sprintf("| Characteristic | Excluded operations (n = %s) | Final cohort (n = %s) | Standardized difference, excluded minus included |", nk(nE), nk(nI)), "|---|---|---|---|")
  keys <- unique(CT[, .(variable, level, type)])
  for (i in seq_len(nrow(keys))) { k <- keys[i]; r <- CT[variable == k$variable & level == k$level][match(c("excluded", "included"), group)]
    lab <- if (nzchar(k$level)) sprintf("%s: %s", k$variable, k$level) else k$variable
    if (k$type == "continuous") { d <- 0
      cell <- function(j) { if (r$n_nonmiss[j] == 0) return("—"); s <- sprintf("%.0f (%.0f–%.0f)", r$median[j], r$q1[j], r$q3[j]); if (r$n_nonmiss[j] < r$n_group[j]) paste0(s, sprintf("; n = %s", nk(r$n_nonmiss[j]))) else s }
      sd0 <- sqrt((r$sd[1]^2 + r$sd[2]^2) / 2); smd <- if (is.na(sd0) || sd0 == 0 || small(r$n_nonmiss[1])) "—" else f2z((r$mean[1] - r$mean[2]) / sd0)
    } else {
      cell <- function(j) { s <- if (small(r$count[j])) "<11" else sprintf("%s (%.1f)", fn(r$count[j]), 100 * r$p[j]); if (r$n_nonmiss[j] < r$n_group[j]) paste0(s, sprintf("; n = %s", nk(r$n_nonmiss[j]))) else s }
      smd <- if (small(r$count[1]) || small(r$count[2]) || small(r$n_nonmiss[1] - r$count[1]) || small(r$n_nonmiss[2] - r$count[2])) "—" else {
        s <- sqrt((r$p[1] * (1 - r$p[1]) + r$p[2] * (1 - r$p[2])) / 2); if (is.na(s) || s == 0) "—" else f2z((r$p[1] - r$p[2]) / s) } }
    L <- c(L, sprintf("| %s | %s | %s | %s |", lab, cell(1), cell(2), smd)) }
  L <- c(L, "", sprintf("*The two groups differ in scope: the excluded group consists of operations at the blood-pressure step, before the dialysis exclusion and the first-operation-per-patient step, whereas the final cohort is the population of Table 1 (as in S3.2 for the discovery cohort). Arterial line and engine minutes are not available for excluded operations without a valid reading; where values are missing, the number of non-missing values is shown. The final-cohort column reproduces Table 1.*"), "",
    sprintf("The %s excluded VitalDB cases are listed by number only; their characteristics were not compared. Supplementary Material S3.2 compares the %s operations excluded at this step in the discovery cohort with the analyzed operations.", nk(exc("VDB")), nk(exc("R0"))), "",
    "*Post hoc descriptive analysis; exposure data and the non-outcome variables of Table 1 only; no outcome data were read.*")
  L }
EX <- build(FALSE); MK <- build(TRUE)
writeLines(EX, if (nzchar(TEST)) file.path("manuscript", "_u67_build", "U67_results_exact_devtest.md") else file.path("manuscript", "_supp_parts", "U67_results_exact.md"), useBytes = TRUE)
writeLines(c("# U67：因血压数据不足而被排除的病例（<11 版；R/U67_finalize.R 自动生成）", "", sprintf("生成：%s。两次运行逐字节相同（output_safe/U67_runs_compare.md）。", format(Sys.time(), "%Y-%m-%d %H:%M")), "", MK),
  if (nzchar(TEST)) file.path("manuscript", "_u67_build", "U67_results_devtest.md") else file.path("output_safe", "U67_results.md"), useBytes = TRUE)
cat(sprintf("U67 finalize: runs identical; exact report %d lines; masked report %d lines\n", length(EX), length(MK)))
