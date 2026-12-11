# ============================================================
# U35 收尾：两次独立运行（derived_local/U35/run1、run2）的全部输出逐字节比较；通过后汇总并写报告（计划 protocol/U35_plan.md 第 4–8 节）
#   精确数版 → manuscript/_supp_parts/U35_results_exact.md；<11 版 → output_safe/U35_results.md；比较 → output_safe/U35_runs_compare.md
#   CI：达标率与下界用 Wilson 法；与第 1 种的配对差用 Newcombe (1998) 方法 10（φ 不做连续性校正）；两库之差用 Newcombe 独立比例差的混合得分法
#   第 4 种的实现检查：研究队列的三种状态人数对照 U33 G2 的第 4 项。只描述，不设检验。运行：Rscript --vanilla R/U35_finalize.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
R1 <- file.path("derived_local", "U35", "run1"); R2 <- file.path("derived_local", "U35", "run2"); REG <- file.path("derived_local", "U29_real", "run1"); U33 <- file.path("derived_local", "U33", "run1")
f1 <- sort(list.files(R1, recursive = TRUE, all.files = TRUE)); f2 <- sort(list.files(R2, recursive = TRUE, all.files = TRUE)); stopifnot(identical(f1, f2), length(f1) > 0)
m1 <- unname(tools::md5sum(file.path(R1, f1))); m2 <- unname(tools::md5sum(file.path(R2, f2))); same <- m1 == m2
writeLines(c("# U35：两次独立运行的比较", "", sprintf("文件 %d 个；逐字节相同 %d 个；不同 %d 个。", length(f1), sum(same), sum(!same)), "",
             "| 文件 | run1 MD5 | run2 MD5 | 逐字节相同 |", "|---|---|---|---|", sprintf("| `%s` | `%s` | `%s` | %s |", f1, m1, m2, ifelse(same, "是", "**否**")), "",
             sprintf("结论：%s", if (all(same)) "PASS（两次运行逐字节相同）" else "FAIL")), file.path("output_safe", "U35_runs_compare.md"), useBytes = TRUE)
if (!all(same)) stop("两次运行不一致")
DBS <- c(MOVER = "MOVER", VDB = "VitalDB"); MET <- paste0("m", 1:6)
MLAB <- c(m1 = "1. Specification combination (registered approximation)", m2 = "2. Engine combination",
          m3 = "3. Specification combination; sources carried forward separately, then the higher value", m4 = "4. Specification combination; 2020 public artefact rules (U33 G2)",
          m5 = "5. Specification combination; five-minute medians for arterial series (start 0)", m6 = "6. Specification combination; carry-forward limit 15 minutes")
rd <- function(...) fread(file.path(R1, ...), encoding = "UTF-8", colClasses = list(character = "LOG_ID"))
DAT <- lapply(setNames(names(DBS), names(DBS)), function(db) {
  pop <- rd(sprintf("%s_pop.csv", db)); cs <- rbindlist(lapply(sort(list.files(file.path(R1, db), "^c_.*[.]csv$")), function(f) rd(db, f)))
  stopifnot(setequal(pop$LOG_ID, cs$LOG_ID), nrow(pop) == nrow(cs)); x <- merge(pop, cs, by = "LOG_ID")
  ck <- rbindlist(lapply(sort(list.files(file.path(R1, db), "^check_.*[.]csv$")), function(f) fread(file.path(R1, db, f), encoding = "UTF-8")))
  stopifnot(all(is.na(ck$不符的项) | ck$不符的项 == ""))
  list(x = x, flow = fread(file.path(R1, sprintf("%s_flow.csv", db)), encoding = "UTF-8"), ck = ck) })

# ---------- 排除流程（计划第 2.3 节的顺序） ----------
EXC <- list(c("x_anes", "Anaesthesia type not general, neuraxial, MAC or regional (inclusion)"), c("x_asa", "ASA 5 or 6"),
            c("x_base", "Highest preoperative MAP <65 mmHg (MOVER only; U33 G1)"), c("x_labor", "Labour analgesia (name rule)"), c("x_proc", "Organ procurement (name rule, U31F)"),
            c("x_card", "Cardiac surgery (name rule, U31F)"), c("x_tx", "Heart, liver or lung transplant (name rule)"),
            c("nospec", "Specification window not defined (measure end before start, or no reading)"), c("nospec2", "Specification window not defined with the 2020 artefact rules (method 4)"))
FLOW <- lapply(DAT, function(D) { x <- copy(D$x); x[, `:=`(nospec = !spec_def, nospec2 = spec_def & !spec_def2)]; keep <- rep(TRUE, nrow(x)); out <- list()
  for (e in EXC) { hit <- x[[e[1]]]; keep2 <- keep & !hit
    out[[length(out) + 1]] <- data.table(k = e[1], label = e[2], meet = sum(hit), removed = sum(keep & hit), cases = sum(keep2), patients = uniqueN(x$pid[keep2])); keep <- keep2 }
  list(tab = rbindlist(out), keep = keep, x = x) })
AN <- lapply(FLOW, function(F) F$x[F$keep])
for (db in names(AN)) { a <- AN[[db]]; for (m in MET) stopifnot(!anyNA(a[[paste0(m, "_H")]]), !anyNA(a[[paste0(m, "_U")]]), all(a[[paste0(m, "_gt_bound")]] %in% c("flag", "indet", "noflag"))) }

# ---------- 估计 ----------
Z <- qnorm(0.975)
wil <- function(x, n) { p <- x / n; c0 <- (p + Z^2 / (2 * n)) / (1 + Z^2 / n); h <- Z * sqrt(p * (1 - p) / n + Z^2 / (4 * n^2)) / (1 + Z^2 / n); c(p, c0 - h, c0 + h) }
newc_paired <- function(A, B) { n <- length(A); n11 <- sum(A & B); n10 <- sum(A & !B); n01 <- sum(!A & B); n00 <- sum(!A & !B)   # A：第 k 种达标；B：第 1 种达标；差 = A − B
  wa <- wil(n11 + n10, n); wb <- wil(n11 + n01, n); den <- sqrt(as.numeric(n11 + n10) * (n01 + n00) * (n11 + n01) * (n10 + n00)); phi <- if (den == 0) 0 else (as.numeric(n11) * n00 - as.numeric(n10) * n01) / den
  th <- wa[1] - wb[1]; dl <- sqrt(max(0, (wa[1] - wa[2])^2 - 2 * phi * (wa[1] - wa[2]) * (wb[3] - wb[1]) + (wb[3] - wb[1])^2))
  eu <- sqrt(max(0, (wa[3] - wa[1])^2 - 2 * phi * (wa[3] - wa[1]) * (wb[1] - wb[2]) + (wb[1] - wb[2])^2)); c(th, th - dl, th + eu) }
newc_indep <- function(x1, n1, x2, n2) { w1 <- wil(x1, n1); w2 <- wil(x2, n2); d <- w1[1] - w2[1]
  c(d, d - sqrt((w1[1] - w1[2])^2 + (w2[3] - w2[1])^2), d + sqrt((w1[3] - w1[1])^2 + (w2[1] - w2[2])^2)) }
EST <- rbindlist(lapply(names(AN), function(db) { a <- AN[[db]]; n <- nrow(a); ref <- a$m1_gt_bound != "flag"
  rbindlist(lapply(MET, function(m) { b <- a[[paste0(m, "_gt_bound")]]; ok <- b != "flag"; w <- wil(sum(ok), n); lb <- wil(sum(b == "noflag"), n); dp <- newc_paired(ok, ref)
    data.table(db = db, method = m, n = n, pass = sum(ok), rate = w[1], lo = w[2], hi = w[3], flag = sum(b == "flag"), indet = sum(b == "indet"), noflag = sum(b == "noflag"),
               lb = lb[1], lb_lo = lb[2], lb_hi = lb[3], diff = dp[1], diff_lo = dp[2], diff_hi = dp[3], reclass = sum(ok != ref), per1000 = 1000 * mean(ok != ref),
               to_pass = sum(ok & !ref), to_fail = sum(!ok & ref), cross = w[1] >= 0.9, cross_lb = lb[1] >= 0.9) })) }))
BTW <- rbindlist(lapply(MET, function(m) { a <- EST[db == "MOVER" & method == m]; b <- EST[db == "VDB" & method == m]; d <- newc_indep(a$pass, a$n, b$pass, b$n)
  data.table(method = m, mover = a$rate, vdb = b$rate, diff = d[1], lo = d[2], hi = d[3]) }))
PAT <- rbindlist(lapply(names(AN), function(db) { t <- table(AN[[db]]$pid); data.table(db = db, cases = nrow(AN[[db]]), patients = length(t), multi = sum(t > 1), multi_cases = sum(t[t > 1])) }))

# ---------- 实现检查 3 的汇总与第 4 种对照 U33 ----------
COHL <- c(R0 = "Discovery cohort (MOVER)", C = "Confirmation cohort (MOVER)", VDB = "VitalDB main cohort")
CHK <- rbindlist(lapply(names(COHL), function(p) { db <- if (p == "VDB") "VDB" else "MOVER"; reg <- fread(file.path(REG, sprintf("M_%s_cases.csv", p)), colClasses = list(character = "LOG_ID"), select = c("LOG_ID", "art"))
  ck <- DAT[[db]]$ck[队列 == p]; x <- DAT[[db]]$x[LOG_ID %in% reg$LOG_ID]; allin <- nrow(x) == nrow(reg)
  st <- fread(file.path(U33, sprintf("U33_%s_G2_status.csv", p)), encoding = "UTF-8")
  i4 <- if (isTRUE(st$重算)) fread(file.path(U33, sprintf("U33_%s_G2_item4.csv", p)), encoding = "UTF-8") else fread(file.path(REG, sprintf("M_%s_item4.csv", p)), encoding = "UTF-8")
  g4 <- if (allin) { x <- merge(x[, .(LOG_ID, spec_def2, m4_gt_bound)], reg, by = "LOG_ID")[spec_def2 == TRUE]
    all(vapply(list(c("全部"), c("动脉线"), c("其他")), function(s) { y <- if (s == "全部") x else if (s == "动脉线") x[art == TRUE] else x[art == FALSE]
      r <- i4[规则 == "规格组合" & 子集 == s & 边界 == ">15"]; nrow(r) == 1 && r$n == nrow(y) && r$一定标记 == sum(y$m4_gt_bound == "flag") && r$无法确定 == sum(y$m4_gt_bound == "indet") && r$一定不标记 == sum(y$m4_gt_bound == "noflag") }, TRUE)) } else NA
  data.table(cohort = p, reg_n = nrow(reg), in_pop = sum(ck$病例), in_pop_art = sum(ck$动脉线), m4_same = g4) }))
if (any(CHK$m4_same %in% FALSE)) stop("实现检查 3（第 4 种对照 U33）不符")

# ---------- 报告 ----------
cnt <- function(v, mask) { if (is.na(v)) return("—"); v <- round(v); if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }
p1 <- function(x) sprintf("%.1f", 100 * x); p2 <- function(x) sprintf("%+.2f", 100 * x)
ci1 <- function(e, l, h) sprintf("%s (%s–%s)", p1(e), p1(l), p1(h)); ci2 <- function(e, l, h) sprintf("%s (%s to %s)", p2(e), p2(l), p2(h))
build <- function(mask) {
  L <- c("**Table A. Population: eligible cases (U9b definition) and the approximate BP-03 exclusions, applied in order**", "",
         "| Step | MOVER: cases; patients | VitalDB: cases; patients |", "|---|---|---|")
  fl <- lapply(DAT, function(D) D$flow); stopifnot(nrow(fl$MOVER) == 5, nrow(fl$VDB) == 7)
  KEY <- c("EPIC 部分全部手术（LOG_ID 去重）" = "all", "VitalDB 全部病例" = "all", "有 Solar8000/ART_MBP 通道" = "track", "ART_MBP 通道已下载且可解析" = "readable", "年龄 ≥18 岁" = "age",
           "有有效时间窗（入／出手术室，或麻醉起止）" = "window", "有有效麻醉时间窗" = "window", "时间窗内有血压读数" = "readings", "血压数据合格（≥10 个读数且覆盖 ≥50%）" = "adequate")
  stopifnot(all(c(fl$MOVER$步骤, fl$VDB$步骤) %in% names(KEY)))
  FLE <- c(all = "All cases in the database (MOVER: EPIC cases, unique LOG_ID)", track = "With an arterial-pressure track, Solar8000/ART_MBP (VitalDB only)",
           readable = "Arterial track downloaded and readable (VitalDB only)", age = "Age ≥18 years",
           window = "Valid time window (MOVER: in/out of room, else anaesthesia start/end; VitalDB: anaesthesia start/end)", readings = "Blood-pressure readings in the window",
           adequate = "Adequate blood-pressure data (≥10 readings, ≥50% coverage): eligible")
  for (s in names(FLE)) { g <- function(D) { r <- fl[[D]][KEY[步骤] == s]; if (!nrow(r)) "—" else sprintf("%s; %s", cnt(r$病例, mask), cnt(r$患者, mask)) }
    L <- c(L, sprintf("| %s | %s | %s |", FLE[[s]], g("MOVER"), g("VDB"))) }
  for (e in EXC) { g <- function(db) { r <- FLOW[[db]]$tab[k == e[1]]; sprintf("meet %s; removed %s; left %s; %s", cnt(r$meet, mask), cnt(r$removed, mask), cnt(r$cases, mask), cnt(r$patients, mask)) }
    L <- c(L, sprintf("| Excluded: %s | %s | %s |", e[2], g("MOVER"), g("VDB"))) }
  L <- c(L, sprintf("| Analysed cases; patients; patients with ≥2 operations (their operations) | %s | %s |",
                    PAT[db == "MOVER", sprintf("%s; %s; %s (%s)", cnt(cases, mask), cnt(patients, mask), cnt(multi, mask), cnt(multi_cases, mask))],
                    PAT[db == "VDB", sprintf("%s; %s; %s (%s)", cnt(cases, mask), cnt(patients, mask), cnt(multi, mask), cnt(multi_cases, mask))]))
  for (D in names(DBS)) {
    L <- c(L, "", sprintf("**Table B (%s). Database-wide BP-03 pass rate by implementation, >15 minutes (n = %s)**", DBS[[D]], cnt(EST[db == D & method == "m1"]$n, mask)), "",
           "| Implementation | Pass rate, % (95% CI) | Flagged regardless / indeterminate / not flagged regardless | Lower bound (indeterminate counted as flagged), % (95% CI) | Difference from 1, percentage points (95% CI) | Cases whose pass status differs from 1: n (per 1,000); to pass / to fail | Pass rate ≥90%: rate; lower bound |",
           "|---|---|---|---|---|---|---|")
    for (m in MET) { e <- EST[db == D & method == m]
      sm <- mask && e$reclass >= 1 && e$reclass <= 10                                  # <11 版：被遮蔽时不附每 1,000 例的数（否则可反推）
      L <- c(L, sprintf("| %s | %s | %s / %s / %s | %s | %s | %s | %s; %s |", MLAB[[m]], ci1(e$rate, e$lo, e$hi), cnt(e$flag, mask), cnt(e$indet, mask), cnt(e$noflag, mask), ci1(e$lb, e$lb_lo, e$lb_hi),
                        if (m == "m1") "reference" else ci2(e$diff, e$diff_lo, e$diff_hi),
                        if (m == "m1") "reference" else sprintf("%s (%s); %s / %s", cnt(e$reclass, mask), if (sm) "—" else sprintf("%.1f", e$per1000), cnt(e$to_pass, mask), cnt(e$to_fail, mask)),
                        if (e$cross) "yes" else "no", if (e$cross_lb) "yes" else "no")) } }
  L <- c(L, "", "**Table C. MOVER minus VitalDB, by implementation (description only; the populations differ)**", "", "| Implementation | MOVER, % | VitalDB, % | Difference, percentage points (95% CI) |", "|---|---|---|---|")
  for (m in MET) { b <- BTW[method == m]; L <- c(L, sprintf("| %s | %s | %s | %s |", MLAB[[m]], p1(b$mover), p1(b$vdb), ci2(b$diff, b$lo, b$hi))) }
  L <- c(L, sprintf("| Range of the difference across implementations | | | %s to %s |", p2(min(BTW$diff)), p2(max(BTW$diff))))
  L <- c(L, "", "**Table D. Implementation checks**", "", "| Check | Result |", "|---|---|",
         "| Eligible population rebuilt with the U9b definition: every step equals the U9b flow | MOVER 52,461 cases; VitalDB 3,653 cases (identical at every step) |",
         "| Engine combination reproduces the frozen engine (bp_metrics, carry-forward 15) case by case, minutes below 65 and arterial source | all eligible cases (MOVER 52,461; VitalDB 3,653) |")
  for (i in seq_len(nrow(CHK))) { r <- CHK[i]
    L <- c(L, sprintf("| %s: cases in the eligible population, of %s (arterial line); methods 1, 2, 3, 5 and 6 identical to the registered per-case results (5 and 6: arterial-line cases) | %s (%s); identical |", COHL[[r$cohort]], cnt(r$reg_n, mask), cnt(r$in_pop, mask), cnt(r$in_pop_art, mask)),
           sprintf("| %s: method 4, three-state counts equal U33 G2 (item 4, specification combination, all / arterial / other) | %s |", COHL[[r$cohort]], if (is.na(r$m4_same)) "not comparable: not all cohort cases are in the eligible population" else "identical")) }
  L }
mv <- PAT[db == "MOVER"]
NOTE <- c("Post hoc measurement-level demonstration (plan protocol/U35_plan.md, tag u35-plan-r1); exposure data only; no tests. It does not evaluate the quality of care of any institution; dates are shifted per patient and the specification is approximated. Results refer to the databases (database-wide), not to a hospital.",
  "Pass: cumulative time with MAP <65 mmHg not exceeding 15 minutes (not flagged). Flagged regardless: H > 15; indeterminate: H ≤ 15 < H + U; not flagged regardless: H + U ≤ 15 (H, minutes below 65; U, uncovered minutes). Every implementation uses the frozen module M functions; method 3 uses the frozen order-sensitivity option, method 4 the 2020 public artefact rules as in U33 (VitalDB: applicable parts only), method 5 changes arterial-line cases only.",
  "Threshold: the 2020 public specification lists \"Threshold\" \"90%\" for BP-03 (MPOG SDF Appendix 2, Version 2020, document page 14); a pass rate ≥90% is read as reaching it. Crossing is described, not tested.",
  sprintf("95%% CIs: Wilson for rates; Newcombe (1998) method 10 for paired differences; Newcombe hybrid score for the difference between databases. In MOVER, %s of %s patients (%.1f%%) had two or more analysed operations; the CIs ignore the correlation within patients.", format(mv$multi, big.mark = ","), format(mv$patients, big.mark = ","), 100 * mv$multi / mv$patients),
  "VitalDB: local blood-pressure data exist only for cases with an arterial-pressure track (downloaded in U9b), so the VitalDB population is adequate adult cases with an arterial track; MOVER includes all monitoring methods. The two databases differ in case mix and population definition; differences between them are not quality comparisons.",
  "Stratification by surgical service unit was not possible: MOVER has no department or service field.")
writeLines(c("**Database-wide BP-03 pass rates by implementation (U35, post hoc; exposure data only).**", "", build(FALSE), "", paste0("*", NOTE, "*")),
           file.path("manuscript", "_supp_parts", "U35_results_exact.md"), useBytes = TRUE)
writeLines(c("# U35：全库层面的 BP-03 达标率随实现方式的变化（output_safe 版：计数 1–10 显示为 <11）", "",
             "两次独立运行逐字节相同（见 `output_safe/U35_runs_compare.md`）。登记结果不变，仍以 v3-real-r1 为准。", "", build(TRUE), "", paste0("*", NOTE, "*")),
           file.path("output_safe", "U35_results.md"), useBytes = TRUE)
cat("U35 report written; runs identical\n")
