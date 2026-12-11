# ============================================================
# U65 收尾：两次运行（derived_local/U65/run1、run2）逐字节比较 → output_safe/U65_runs_compare.md；
#   写报告：manuscript/_supp_parts/U65_results_exact.md（精确数版，英文，拟为补充材料 S11.9 的草稿）与 output_safe/U65_results.md（计数 1–10 显示为 <11，被遮蔽的计数不附百分比）
#   只读 R/U65_run.R 写出的汇总 CSV；不读取任何结局字段，不打印逐行数据。两次运行不是逐字节相同时只写比较报告，不写结果（停下条件）
#   运行：Rscript --vanilla R/U65_finalize.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
md5 <- function(f) unname(tools::md5sum(f)); POPS <- c("C", "R0", "VDB")
TEST <- commandArgs(TRUE)[1]; TEST <- if (is.na(TEST)) "" else TEST; stopifnot(TEST == "" || grepl("^dev[0-9]+$", TEST))   # 调试：Rscript R/U65_finalize.R dev<k>（两次都读 dev<k>，报告另存为 *_devtest.md，不写正式文件）
R1 <- file.path("derived_local", "U65", if (nzchar(TEST)) TEST else "run1"); R2 <- file.path("derived_local", "U65", if (nzchar(TEST)) TEST else "run2")
OUTN <- function(f) if (nzchar(TEST)) sub("[.]md$", "_devtest.md", f) else f
for (p in POPS) stopifnot(file.exists(file.path(R1, paste0(".done_", p))), file.exists(file.path(R2, paste0(".done_", p))))
f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE))
same_set <- identical(f1, f2); m1 <- md5(file.path(R1, f1)); m2 <- if (same_set) md5(file.path(R2, f2)) else character()
same <- same_set && identical(unname(m1), unname(m2))
writeLines(c("# U65：两次独立运行的比较（R/U65_finalize.R 自动生成）", "", sprintf("生成：%s。run1：`%s`；run2：`%s`", format(Sys.time(), "%Y-%m-%d %H:%M"), R1, R2), "",
  sprintf("结论：%s", if (same) "两次运行的全部输出文件逐字节相同" else "**两次运行不是逐字节相同（停下）**"), "",
  sprintf("- 文件：run1 %d 个，run2 %d 个；文件名相同：%s", length(f1), length(f2), if (same_set) "是" else "**否**"), "",
  "| 文件 | run1 MD5 | run2 MD5 | 相同 |", "|---|---|---|---|",
  sprintf("| %s | %s | %s | %s |", f1, unname(m1), if (same_set) unname(m2) else "—", if (same_set) ifelse(unname(m1) == unname(m2), "是", "**否**") else "—")),
  OUTN(file.path("output_safe", "U65_runs_compare.md")), useBytes = TRUE)
if (!same) stop("两次运行不是逐字节相同")
rdc <- function(p, k) fread(file.path(R1, sprintf("U65_%s_%s.csv", p, k)), encoding = "UTF-8")
A <- lapply(setNames(POPS, POPS), rdc, k = "A"); B <- lapply(setNames(POPS, POPS), rdc, k = "B"); CT <- lapply(setNames(POPS, POPS), rdc, k = "C"); CK <- lapply(setNames(POPS, POPS), rdc, k = "checks")
gv <- function(p, item) { x <- CK[[p]]; v <- x$value[x$item == item]; stopifnot(length(v) == 1); v }
for (p in POPS) stopifnot(gv(p, "A_gt15_cells_equal_S11_3_A") == "TRUE", gv(p, "A_margins_equal_item4") == "TRUE", gv(p, "B_strata_sums_equal_cohort_and_item4") == "TRUE",
                          gv(p, "coverage_all_ge_0.50") == "TRUE", gv(p, "unaffected_columns_identical_to_v3_real_r1") == "TRUE")
COH <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
NCOH <- c(C = 1690L, R0 = 730L, VDB = 1363L); NART <- c(C = 534L, R0 = 320L, VDB = 745L)
ST <- c("flag", "indet", "noflag")
STL <- c(flag = "Flagged", indet = "Indeterminate", noflag = "Not flagged")
STD <- list(gt15 = c(flag = "H > 15", indet = "H ≤ 15 < H + U", noflag = "H + U ≤ 15"), ge15 = c(flag = "H ≥ 15", indet = "H < 15 ≤ H + U", noflag = "H + U < 15"))
fn <- function(k) format(k, big.mark = ",", trim = TRUE)
f2z <- function(v) { s <- sprintf("%.2f", v); if (s == "-0.00") "0.00" else s }                  # 标准化差两位小数；不写 -0.00

build <- function(MASK) {
  small <- function(k) MASK & !is.na(k) & k >= 1 & k <= 10
  nk <- function(k) ifelse(small(k), "<11", fn(k))
  np <- function(k, d) ifelse(small(k), "<11", ifelse(d > 0, sprintf("%s (%.1f%%)", fn(k), 100 * k / d), fn(k)))
  L <- c("### S11.9 Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc)", "",
    "Post hoc and descriptive, using exposure data and baseline covariates only (plan, public code repository: protocol/U65_plan.md, committed before running; tags u65-plan-r1 and u65-r1; two independent runs byte-identical). No outcome data were used.", "",
    if (MASK) "*This version follows the internal output rule: counts of 1 to 10 are shown as <11, without percentages, and standardized differences that depend on such counts are not shown. The exact-count version is manuscript/_supp_parts/U65_results_exact.md.*" else character(), if (MASK) "" else character(),
    "Classifications use the specification approximation (5-minute carry-forward, the higher of the two sources) unless stated. H is the number of minutes with MAP below 65 mmHg and U the number of minutes in the window not covered by any valid value after carry-forward. Under the primary rule (>15 minutes), a case is flagged if H > 15, indeterminate if H ≤ 15 < H + U and not flagged if H + U ≤ 15; under the sensitivity rule (≥15 minutes), flagged if H ≥ 15, indeterminate if H < 15 ≤ H + U and not flagged if H + U < 15. Five-minute median results are those after the correction described in Supplementary Material S2 (tag u42-d3fix-r1).", "")
  # ---------- A ----------
  L <- c(L, "**A. Arterial-line cases: classification at full resolution and with five-minute medians.**", "",
    "The same arterial-line cases as in item 2 of S11.1 and in S11.3 (discovery cohort 320, confirmation cohort 534, VitalDB 745). Reference: specification approximation at full resolution; comparison: the same rules with five-minute medians of the arterial series (window start 0). The counts for the primary rule are those of S11.3 A; row percentages are added here.", "")
  for (b in c("gt15", "ge15")) {
    L <- c(L, sprintf("**Table S11.9%s.** Arterial-line cases by classification at full resolution (rows) and with five-minute medians (columns), %s; n (row %%).", if (b == "gt15") "a" else "b", if (b == "gt15") "primary rule, more than 15 minutes" else "sensitivity rule, 15 minutes or more"), "",
      "| Cohort | Full resolution | Flagged | Indeterminate | Not flagged | Row total |", "|---|---|---|---|---|---|")
    for (p in POPS) { a <- A[[p]][boundary == b]; tot <- a[, .(n = sum(n)), by = from]
      for (s in ST) { r <- a[from == s][match(ST, to)]; d <- tot[from == s]$n
        L <- c(L, sprintf("| %s | %s (%s) | %s | %s | %s | %s |", if (s == "flag") sprintf("%s (n = %s)", COH[[p]], fn(NART[[p]])) else "", STL[[s]], STD[[b]][[s]], np(r$n[1], d), np(r$n[2], d), np(r$n[3], d), nk(d))) }
      cm <- a[, .(n = sum(n)), by = to][match(ST, to)]$n
      L <- c(L, sprintf("| | Column total | %s | %s | %s | %s |", nk(cm[1]), nk(cm[2]), nk(cm[3]), nk(sum(cm)))) }
    L <- c(L, "") }
  L <- c(L, "**Table S11.9c.** Arterial-line cases flagged at full resolution that were no longer flagged with five-minute medians.", "",
    "| Cohort | Rule | Flagged at full resolution | Flagged → not flagged, n | % of flagged | % of those losing the flag | Flagged → indeterminate, n | % of flagged | % of those losing the flag |", "|---|---|---|---|---|---|---|---|---|")
  for (p in POPS) for (b in c("gt15", "ge15")) { a <- A[[p]][boundary == b]; F <- sum(a[from == "flag"]$n); kn <- a[from == "flag" & to == "noflag"]$n; ki <- a[from == "flag" & to == "indet"]$n; lo <- kn + ki
    pc <- function(k, d) if (small(k) || d == 0) "—" else sprintf("%.1f", 100 * k / d)
    L <- c(L, sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s |", if (b == "gt15") COH[[p]] else "", if (b == "gt15") ">15" else "≥15", nk(F), nk(kn), pc(kn, F), if (small(lo)) "—" else pc(kn, lo), nk(ki), pc(ki, F), if (small(lo)) "—" else pc(ki, lo))) }
  L <- c(L, "", "*Indeterminate cases count as not flagged under the binary indicator. A move from flagged to indeterminate means that, under the aggregated rules, the record no longer determines the classification; it does not mean that the patient was at lower or higher risk.*", "",
    "*Post hoc descriptive analysis; exposure data only.*", "")
  # ---------- B ----------
  neq <- vapply(POPS, function(p) as.integer(gv(p, "coverage_equals_1_minus_engU_over_engdur_cases")), 0L); all_eq <- all(neq == NCOH[POPS])
  L <- c(L, "**B. Indeterminate classifications by record coverage.**", "",
    "**Coverage.** Coverage is the proportion used for eligibility (at least 10 readings and coverage of at least 50%). It is the number of minutes represented by valid readings divided by the length of the engine window. Valid readings are MAP values of 20–200 mmHg within the window; one source is used for the whole case (arterial if the window contains at least 10 valid arterial readings, otherwise the cuff), and at a time point with several readings a directly recorded MAP is preferred and the median taken. Each reading represents the time to the next reading, for at most 15 minutes and not beyond the end of the window. The window is operating-room entry to exit (anesthesia start to end when either time is missing) in MOVER and anesthesia start to end in VitalDB, where the per-minute median series is used. Code: 03_intraop_bp_exposure.R lines 29–32 and 125–183; R/UC0b3_exposure.R lines 56–59 and R/UC0_lib.R lines 83–89; U3b_vitaldb_cohort_r2.R lines 107–115; R_exposure_engine.R lines 14–43. Values were read from the existing case-level exposure files (discovery and confirmation cohorts) or recomputed with the frozen function (VitalDB).", "",
    sprintf("**Coverage and the classification.** %s", if (all_eq) sprintf("In every case of the three cohorts (%s), coverage equalled 1 − U/window length, where U is the uncovered time of the engine combination of the registered module M (tolerance 10⁻⁶). Coverage and the engine classification therefore share the same U: the larger U, the lower the coverage and the more easily H + U exceeds 15.", paste(sprintf("%s %s of %s", c(C = "confirmation", R0 = "discovery", VDB = "VitalDB")[POPS], fn(neq), fn(NCOH[POPS])), collapse = "; "))
      else sprintf("Coverage equalled 1 − U/window length of the engine combination of the registered module M in %s cases (tolerance 10⁻⁶); %s.", paste(sprintf("%s of %s (%s)", fn(neq), fn(NCOH[POPS]), c(C = "confirmation", R0 = "discovery", VDB = "VitalDB")[POPS]), collapse = ", "),
                   paste(sprintf("%s: maximum absolute difference %s; windows equal in %s and covered minutes equal in %s cases", c(C = "confirmation", R0 = "discovery", VDB = "VitalDB")[POPS], vapply(POPS, gv, "", item = "coverage_minus_engine_max_abs_diff"),
                                 vapply(POPS, gv, "", item = "window_equals_eng_dur_cases"), vapply(POPS, gv, "", item = "monitored_equals_engdur_minus_engU_cases")), collapse = "; "))), "",
    "The uncovered time of the specification approximation is not the same quantity: its window starts at the first valid reading at or after the later of anesthesia start and room entry and ends at room exit (VitalDB: the later of anesthesia and recording start to recording end), its carry-forward limit is 5 minutes, and it uses the higher of the two sources at each time. It is computed from the same readings, so the two remain related; the median (IQR) of the specification U is shown for each stratum.", "")
  hdr <- c("| Cohort | Coverage | N | Flagged, n (%) | Indeterminate, n/N (%) | Not flagged, n (%) | Specification U, min, median (IQR) | Engine combination: flagged / indeterminate / not flagged, n |", "|---|---|---|---|---|---|---|---|")
  qq <- function(r) if (small(r$N) || is.na(r$specU_med)) "—" else sprintf("%.1f (%.1f–%.1f)", r$specU_med, r$specU_q1, r$specU_q3)
  indn <- function(k, N) if (small(k) || small(N)) sprintf("%s/%s", nk(k), nk(N)) else if (N > 0) sprintf("%s/%s (%.1f%%)", fn(k), fn(N), 100 * k / N) else "0/0"
  srow <- function(p, r, lab) sprintf("| %s | %s | %s | %s | %s | %s | %s | %s / %s / %s |", p, lab, nk(r$N), np(r$spec_flag, r$N), indn(r$spec_indet, r$N), np(r$spec_noflag, r$N), qq(r), nk(r$eng_flag), nk(r$eng_indet), nk(r$eng_noflag))
  SL <- c("[0.50, 0.70)", "[0.70, 0.90)", "[0.90, 1.00]")
  for (u in c("all", "arterial", "other")) {
    L <- c(L, sprintf("**Table S11.9%s.** Classification by coverage stratum, %s (specification approximation at full resolution, more than 15 minutes).", c(all = "d", arterial = "e", other = "f")[[u]], c(all = "all cases", arterial = "arterial-line cases", other = "other cases (cuff only)")[[u]]), "", hdr)
    for (p in POPS) { b <- B[[p]][kind == "coverage" & subset == u]
      for (s in c(SL, "= 1.00")) { r <- b[stratum == s]; stopifnot(nrow(r) == 1); L <- c(L, srow(if (s == SL[1]) COH[[p]] else "", r, if (s == "= 1.00") "of which 1.00" else s)) }
      tt <- b[stratum %in% SL]; tr <- tt[, lapply(.SD, sum), .SDcols = c("N", "spec_flag", "spec_indet", "spec_noflag", "eng_flag", "eng_indet", "eng_noflag")]
      L <- c(L, sprintf("| | All | %s | %s | %s | %s | — | %s / %s / %s |", nk(tr$N), np(tr$spec_flag, tr$N), indn(tr$spec_indet, tr$N), np(tr$spec_noflag, tr$N), nk(tr$eng_flag), nk(tr$eng_indet), nk(tr$eng_noflag))) }
    L <- c(L, "") }
  L <- c(L, sprintf("*Coverage is the proportion used for eligibility (minutes represented by valid readings, each carried forward for up to 15 minutes, divided by the engine window; one source per case). It is computed from the same readings as the indeterminate classification, and %s the uncovered time U used to classify cases under the engine rules; it does not share U with the specification rules, which differ in window, carry-forward limit and source rule. Differences between strata are therefore partly definitional.*", if (all_eq) "shares" else "does not exactly share"), "",
    "*Post hoc descriptive analysis; exposure data only. Estimates apply only to cases with at least 50% coverage.*", "")
  L <- c(L, "**Table S11.9g.** Classification by coverage of the specification window (1 − specification U / specification window length), all cases. This auxiliary measure shares the uncovered time U with the specification classification, so differences between strata are largely definitional.", "", hdr)
  for (p in POPS) { b <- B[[p]][kind == "spec_window_coverage"]
    for (s in c("<0.50", SL, "= 1.00")) { r <- b[stratum == s]; stopifnot(nrow(r) == 1); L <- c(L, srow(if (s == "<0.50") COH[[p]] else "", r, if (s == "= 1.00") "of which 1.00" else s)) } }
  L <- c(L, "", "*Post hoc descriptive analysis; exposure data only.*", "",
    "Case pools (MOVER 49,956 anesthetics and 3,544 VitalDB cases with an arterial channel, S11.6) were not stratified: their case-level results do not include coverage, which would require a new scan of the databases.", "")
  # ---------- C ----------
  L <- c(L, "**C. Characteristics of flagged, indeterminate and not flagged cases.**", "",
    "All cases of each cohort, grouped by the specification approximation at full resolution (more than 15 minutes). Variables are the non-outcome rows of Table 1 (same definitions), and descriptions of monitoring. Values are n (%) or median (IQR); percentages use the non-missing values of each group. Standardized differences compare the indeterminate group with each of the other two groups (continuous: difference in means divided by the pooled standard deviation; binary and each level of a categorical variable: difference in proportions divided by √[(p₁(1 − p₁) + p₂(1 − p₂))/2]).", "")
  dg <- function(lab) if (grepl("Coverage", lab, fixed = TRUE)) 1 else if (grepl("minutes|Minutes|U\\)", lab)) 1 else 0
  for (p in POPS) { x <- CT[[p]]; ng <- x[variable == "Age, yr"][match(ST, group)]$n_group
    L <- c(L, sprintf("**Table S11.9%s.** %s: characteristics by classification.", c(C = "h", R0 = "i", VDB = "j")[[p]], COH[[p]]), "",
      sprintf("| Characteristic | Flagged (n = %s) | Indeterminate (n = %s) | Not flagged (n = %s) | Standardized difference, indeterminate vs flagged | Standardized difference, indeterminate vs not flagged |", nk(ng[1]), nk(ng[2]), nk(ng[3])), "|---|---|---|---|---|---|")
    keys <- unique(x[, .(variable, level, type)])
    for (i in seq_len(nrow(keys))) { k <- keys[i]; r <- x[variable == k$variable & level == k$level][match(ST, group)]
      lab <- if (nzchar(k$level)) sprintf("%s: %s", k$variable, k$level) else k$variable
      if (k$type == "continuous") { cov100 <- grepl("^Coverage", k$variable); sc <- if (cov100) 100 else 1; d <- dg(k$variable)
        cell <- function(j) if (r$n_nonmiss[j] == 0) "—" else sprintf(sprintf("%%.%df (%%.%df–%%.%df)", d, d, d), sc * r$median[j], sc * r$q1[j], sc * r$q3[j])
        smd <- function(j) { s <- sqrt((r$sd[2]^2 + r$sd[j]^2) / 2); if (is.na(s) || s == 0) "—" else f2z((r$mean[2] - r$mean[j]) / s) }
        if (cov100) lab <- paste0(lab, ", %")
        L <- c(L, sprintf("| %s | %s | %s | %s | %s | %s |", lab, cell(1), cell(2), cell(3), smd(1), smd(3)))
      } else {
        cell <- function(j) if (small(r$count[j])) "<11" else sprintf("%s (%.1f)", fn(r$count[j]), 100 * r$p[j])
        smd <- function(j) { if (small(r$count[2]) || small(r$count[j]) || small(r$n_nonmiss[2] - r$count[2]) || small(r$n_nonmiss[j] - r$count[j])) return("—")
          s <- sqrt((r$p[2] * (1 - r$p[2]) + r$p[j] * (1 - r$p[j])) / 2); if (is.na(s) || s == 0) "—" else f2z((r$p[2] - r$p[j]) / s) }
        L <- c(L, sprintf("| %s | %s | %s | %s | %s | %s |", lab, cell(1), cell(2), cell(3), smd(1), smd(3))) } }
    mi <- x[, .(m = sum(n_group - n_nonmiss)), by = .(variable, group)][m > 0]
    L <- c(L, "", if (nrow(mi)) sprintf("*Missing values (flagged / indeterminate / not flagged): %s.*", paste(vapply(unique(mi$variable), function(v) { z <- x[variable == v, .(m = n_group[1] - n_nonmiss[1]), by = group][match(ST, group)]$m
      sprintf("%s %s", sub(",.*$", "", v), paste(nk(z), collapse = " / ")) }, ""), collapse = "; ")) else "*No missing values.*", "") }
  L <- c(L, "*Post hoc descriptive comparison of baseline characteristics; no outcome data were read. Groups are defined by the specification approximation at full resolution (>15 minutes).*", "",
    "*Hypertension, diabetes, chronic kidney disease and anemia are coded from diagnoses in MOVER and not shown for VitalDB, as in Table 1. The longest interval between readings was not described: the earlier post hoc analysis (S11.5) kept only summaries, not case-level values.*")
  L }
EX <- build(FALSE); MK <- build(TRUE)
writeLines(EX, if (nzchar(TEST)) file.path("manuscript", "_u65_build", "U65_results_exact_devtest.md") else file.path("manuscript", "_supp_parts", "U65_results_exact.md"), useBytes = TRUE)
writeLines(c("# U65：「无法判定」的补充描述（<11 版；R/U65_finalize.R 自动生成）", "", sprintf("生成：%s。两次运行逐字节相同（output_safe/U65_runs_compare.md）。", format(Sys.time(), "%Y-%m-%d %H:%M")), "", MK),
  OUTN(file.path("output_safe", "U65_results.md")), useBytes = TRUE)
cat(sprintf("U65 finalize: runs identical; exact report %d lines; masked report %d lines\n", length(EX), length(MK)))
