# ============================================================
# U32 第 4 项收尾：两次独立运行（derived_local/U32/run1、run2）逐字节比较；通过后写报告（计划 protocol/U32_plan.md，tag u32-plan-r1）
#   精确数版 → manuscript/_supp_parts/U32_S10_unadjusted_exact.md（补充材料 S10 的新一节）、U32_table1_los_exact.md（Table 1 的新一行与脚注）
#   <11 版 → output_safe/U32_results.md（计数 1–10 显示为 <11；天数照写）
#   事后、描述性：不加 Holm，不作确认性解读
#   运行：Rscript --vanilla R/U32_finalize.R
# ============================================================
R1 <- file.path("derived_local", "U32", "run1"); R2 <- file.path("derived_local", "U32", "run2")
f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE)); stopifnot(identical(f1, f2), c("U32_unadjusted.csv", "U32_los.csv") %in% f1)
m1 <- unname(tools::md5sum(file.path(R1, f1))); m2 <- unname(tools::md5sum(file.path(R2, f2))); same <- m1 == m2
writeLines(c("# U32 第 4 项：两次独立运行的比较", "", "| 文件 | run1 MD5 | run2 MD5 | 逐字节相同 |", "|---|---|---|---|", sprintf("| `%s` | `%s` | `%s` | %s |", f1, m1, m2, ifelse(same, "是", "**否**")), "",
             sprintf("结论：%s", if (all(same)) "PASS（两次运行逐字节相同）" else "FAIL")), file.path("output_safe", "U32_runs_compare.md"), useBytes = TRUE)
if (!all(same)) stop("两次运行不一致")
U <- read.csv(file.path(R1, "U32_unadjusted.csv"), stringsAsFactors = FALSE, encoding = "UTF-8"); L <- read.csv(file.path(R1, "U32_los.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
stopifnot(identical(U$hyp, c("CH1", "CH2", "CH3a", "CH3b", "O4")), identical(L$cohort, c("C", "R0", "VDB")))
cnt <- function(v, mask) { v <- round(v); if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }
f2d <- function(x) sprintf("%.2f", x); pv <- function(p) if (is.na(p)) "—" else if (p < 0.001) sprintf("%.2e", p) else sprintf("%.3f", p)
ci <- function(o, l, h, ok = TRUE) if (!ok || is.na(o)) "not estimable" else sprintf("%s (%s–%s)", f2d(o), f2d(l), f2d(h))
OUTC <- c(CH1 = "O1", CH2 = "O1", CH3a = "O2", CH3b = "O3", O4 = "O4")
MODEL <- c(CH1 = "exposure only", CH2 = "≥15-minute indicator + minutes; likelihood-ratio test", CH3a = "exposure only", CH3b = "exposure only (Firth, as in the registered analysis)", O4 = "exposure only")
METH <- function(m, fb) paste0(m, if (isTRUE(fb)) " (fallback)" else "")
s10 <- function(mask) c("### S10.6 Unadjusted estimates (post hoc, descriptive)", "",
  "Added post hoc for STROBE item 16(a) (plan protocol/U32_plan.md, tag u32-plan-r1). For each confirmatory hypothesis and for O4, the confirmation cohort was refitted with the same outcome, the same patients and the same exposure (OR per 10 minutes below 65 mmHg, engine) but without covariates; CH2 contains only the ≥15-minute indicator and the minutes, with the likelihood-ratio test; CH3b uses Firth regression as in the registered analysis. The adjusted estimates of the registered analysis (S10.2) are shown alongside. No Holm correction is applied and the unadjusted estimates are not interpreted as confirmatory.", "",
  "| Hypothesis | Outcome | Unadjusted model | n | Events | Unadjusted OR per 10 min (95% CI) | P | Method | Registered adjusted OR (95% CI) | P | Adjustment set |",
  "| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |",
  sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", U$hyp, OUTC[U$hyp], MODEL[U$hyp], vapply(U$n, cnt, "", mask), vapply(U$events, cnt, "", mask),
          mapply(ci, U$or, U$lo, U$hi, U$fit_ok), vapply(U$p, pv, ""), mapply(METH, U$method, U$fallback), mapply(ci, U$adj_or, U$adj_lo, U$adj_hi), vapply(U$adj_p, pv, ""), U$adj_set), "",
  "*CH2: the OR is for the minutes term; P is from the likelihood-ratio test of the minutes term given the indicator (the same construction as the registered CH2). The registered analysis of CH3b was skipped by event count and its exploratory estimate used Firth regression with the core set.*")
COH <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
los_cell <- function(i) sprintf("%.1f (%.1f–%.1f)", L$median[i], L$q1[i], L$q3[i])
t1 <- function(mask) c("| Characteristic | Confirmation cohort (MOVER) | Discovery cohort (MOVER) | VitalDB |", "|---|---|---|---|",
  sprintf("|   Postoperative length of stay among survivors, days (post hoc) | %s |", paste(vapply(seq_len(nrow(L)), los_cell, ""), collapse = " | ")),
  sprintf("|   In-hospital deaths | %s |", paste(vapply(seq_len(nrow(L)), function(i) sprintf("%s (%.1f)", cnt(L$deaths[i], mask), 100 * L$deaths[i] / L$n[i]), ""), collapse = " | ")), "",
  paste0("*Postoperative length of stay (added post hoc for STROBE item 14(c); plan protocol/U32_plan.md): days from leaving the operating room to hospital discharge in MOVER, and from the end of surgery (opend) to discharge in VitalDB, the same start points as O1; median (interquartile range) among patients discharged alive with a calculable stay (",
         paste(sprintf("%s %s", c("confirmation cohort", "discovery cohort", "VitalDB"), vapply(L$survivors_with_stay, cnt, "", mask)), collapse = ", "), "). In-hospital deaths are counted separately.",
         if (any(L$stay_missing_survivors > 0)) paste0(" Survivors without a calculable stay: ", paste(sprintf("%s %s", c("confirmation cohort", "discovery cohort", "VitalDB"), vapply(L$stay_missing_survivors, cnt, "", mask)), collapse = ", "), ".") else "", "*"))
writeLines(s10(FALSE), file.path("manuscript", "_supp_parts", "U32_S10_unadjusted_exact.md"), useBytes = TRUE)
writeLines(t1(FALSE), file.path("manuscript", "_supp_parts", "U32_table1_los_exact.md"), useBytes = TRUE)
writeLines(c("# U32 第 4 项：事后描述性补充（output_safe 版：计数 1–10 显示为 <11）", "", "两次独立运行逐字节相同（见 `output_safe/U32_runs_compare.md`）。登记结果不变，仍以 v3-real-r1 为准。", "",
             "## 4a 未调整的估计（补充材料 S10 的新一节）", "", s10(TRUE)[-1], "", "## 4b 住院时间（Table 1 的新一行）", "", t1(TRUE)), file.path("output_safe", "U32_results.md"), useBytes = TRUE)
cat("U32 report written; runs identical\n")
