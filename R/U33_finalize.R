# ============================================================
# U33 收尾：两次独立运行（derived_local/U33/run1、run2）的输出逐字节比较；通过后与登记结果（v3-real-r1：derived_local/U29_real/run1/M_<队列>_item{1,2,4}.csv）并列写报告
#   精确数版 → manuscript/_supp_parts/U33_results_exact.md 与 U33_full_exact.csv（全部行）；<11 版 → output_safe/U33_results.md（计数 1–10 显示为 <11）
#   差值 = 变体减登记；只描述，不设检验。没有重算的变体：「同 G2」取 G2 的结果，其余即登记结果
#   结构同 R/U31F_finalize.R（表 B 的行相同）。运行：Rscript --vanilla R/U33_finalize.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
R1 <- file.path("derived_local", "U33", "run1"); R2 <- file.path("derived_local", "U33", "run2"); REG <- file.path("derived_local", "U29_real", "run1")
f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE)); stopifnot(identical(f1, f2), length(f1) > 0)
m1 <- unname(tools::md5sum(file.path(R1, f1))); m2 <- unname(tools::md5sum(file.path(R2, f2))); same <- m1 == m2
writeLines(c("# U33：两次独立运行的比较", "", "| 文件 | run1 MD5 | run2 MD5 | 逐字节相同 |", "|---|---|---|---|", sprintf("| `%s` | `%s` | `%s` | %s |", f1, m1, m2, ifelse(same, "是", "**否**")), "",
             sprintf("结论：%s", if (all(same)) "PASS（两次运行逐字节相同）" else "FAIL")), file.path("output_safe", "U33_runs_compare.md"), useBytes = TRUE)
if (!all(same)) stop("两次运行不一致")
POPS <- c(R0 = "Discovery cohort (MOVER)", C = "Confirmation cohort (MOVER)", VDB = "VitalDB"); VARS <- c("G1", "G2", "G3")
rd <- function(d, f) fread(file.path(d, f), encoding = "UTF-8")
CNT <- rbindlist(lapply(names(POPS), function(p) rd(R1, sprintf("U33_%s_counts.csv", p))))
CNT[, 项 := { x <- 项; i <- which(x == "G2：同上，在规格时间窗界限内"); x[i] <- paste0(x[i - 1L], "｜在规格时间窗界限内"); x }, by = 队列]   # 「同上」指上一行
stopifnot(!anyDuplicated(CNT[, .(队列, 项)]))
ST <- rbindlist(lapply(names(POPS), function(p) rbindlist(lapply(VARS, function(v) rd(R1, sprintf("U33_%s_%s_status.csv", p, v))))))
ST[, 同 := as.character(同)][is.na(同), 同 := ""]
src_of <- function(p, v) { s <- ST[队列 == p & 变体 == v]; if (nzchar(s$同)) src_of(p, s$同) else if (s$重算) v else "REG" }
item <- function(p, v, it) { s <- if (v == "REG") "REG" else src_of(p, v); if (s == "REG") rd(REG, sprintf("M_%s_%s.csv", p, it)) else rd(R1, sprintf("U33_%s_%s_%s.csv", p, s, it)) }
# ---------- 全部行（长表） ----------
FULL <- rbindlist(lapply(names(POPS), function(p) { reg1 <- item(p, "REG", "item1"); reg2 <- item(p, "REG", "item2"); reg4 <- item(p, "REG", "item4")
  rbindlist(lapply(VARS, function(v) { a <- item(p, v, "item1"); b <- item(p, v, "item2"); c4 <- item(p, v, "item4")
    k12 <- function(r, x, lab) { stopifnot(identical(r$比较, x$比较), identical(r$子集, x$子集))
      data.table(cohort = p, variant = v, source = src_of(p, v), item = lab, comparison = r$比较, subset = r$子集, boundary = "", n_reg = r$n, n_var = x$n,
                 net_reg = r$net_diff, lo_reg = r$net_lo, hi_reg = r$net_hi, net_var = x$net_diff, lo_var = x$net_lo, hi_var = x$net_hi, net_diff_change = x$net_diff - r$net_diff,
                 kappa_reg = r$kappa, kappa_var = x$kappa, kappa_change = x$kappa - r$kappa) }
    stopifnot(identical(reg4$规则, c4$规则), identical(reg4$子集, c4$子集), identical(reg4$边界, c4$边界))
    i4 <- data.table(cohort = p, variant = v, source = src_of(p, v), item = "item4", comparison = reg4$规则, subset = reg4$子集, boundary = reg4$边界, n_reg = reg4$n, n_var = c4$n,
                     flag_reg = reg4$一定标记, indet_reg = reg4$无法确定, noflag_reg = reg4$一定不标记, flag_var = c4$一定标记, indet_var = c4$无法确定, noflag_var = c4$一定不标记,
                     indet_prop_reg = reg4$无法确定比例, indet_prop_var = c4$无法确定比例, indet_prop_change = c4$无法确定比例 - reg4$无法确定比例)
    rbind(k12(reg1, a, "item1"), k12(reg2, b, "item2"), i4, fill = TRUE) })) }), fill = TRUE)
setcolorder(FULL, c("cohort", "variant", "source", "item", "comparison", "subset", "boundary"))
fwrite(FULL, file.path("manuscript", "_supp_parts", "U33_full_exact.csv"))
# ---------- 报告 ----------
cnt <- function(v, mask) { if (is.na(v)) return("not applicable"); v <- round(v); if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }
nz <- function(s) sub("^[-+]?(0[.]0+)$", "\\1", s); pp <- function(x) nz(sprintf("%.1f", 100 * x)); dpp <- function(x) nz(sprintf("%+.1f", 100 * x)); k3 <- function(x) sprintf("%.3f", x); dk <- function(x) nz(sprintf("%+.3f", x))
EXL <- c("病例" = "Cases",
  "G1：有术前 PRE-OP 基线" = "G1: preoperative (PRE-OP) baseline available",
  "G1：没有术前基线（不排除）" = "G1: no preoperative baseline (not excluded)",
  "G1：基线 <65，排除" = "G1: highest preoperative MAP <65, excluded",
  "G2：因收缩压与舒张压相差 <5 mmHg 而剔除的读数（同一病例、来源、时刻）" = "G2: readings removed because systolic and diastolic differ by <5 mmHg (same case, source and time)",
  "G2：因收缩压与舒张压相差 <5 mmHg 而剔除的读数（同一病例、来源、时刻）｜在规格时间窗界限内" = "G2: same readings, within the specification-window limits",
  "G2：多剔除的读数行（登记保留、G2 剔除）" = "G2: reading rows removed additionally (kept by the registered rule)",
  "G2：多剔除的读数行（登记保留、G2 剔除）｜在规格时间窗界限内" = "G2: same rows, within the specification-window limits",
  "G2：少剔除的读数行，MAP 10–19（登记剔除、G2 保留）" = "G2: reading rows kept additionally, MAP 10–19 (removed by the registered rule)",
  "G2：少剔除的读数行，MAP >200" = "G2: reading rows kept additionally, MAP >200",
  "G2：少剔除的读数行，在规格时间窗界限内" = "G2: reading rows kept additionally, within the specification-window limits",
  "G2：少剔除的原始值，10–19（登记剔除、G2 保留；没有成对的收缩压与舒张压，相差 5 mmHg 一条不适用）" = "G2: raw values kept additionally, 10–19 (no paired systolic and diastolic values; the 5-mmHg rule does not apply)",
  "G2：少剔除的原始值，>200" = "G2: raw values kept additionally, >200",
  "G2：每分钟序列中只在登记读数里的行" = "G2: per-minute rows only in the registered readings",
  "G2：每分钟序列中只在 G2 读数里的行" = "G2: per-minute rows only in the G2 readings",
  "G2：读数改变的病例" = "G2: cases whose readings changed")
stopifnot(all(CNT$项 %in% names(EXL)))
VNOTE <- function(p, v) { s <- ST[队列 == p & 变体 == v]; if (nzchar(s$同)) sprintf(" (same as %s)", s$同) else if (!s$重算) " (nothing changed; registered result)" else "" }
build <- function(mask) {
  L <- c("**Table A. Cases excluded and readings affected, by cohort (all cases; arterial-line cases)**", "", sprintf("| | %s |", paste(POPS, collapse = " | ")), paste0("|", strrep("---|", 4)))
  for (it in names(EXL)[names(EXL) %in% CNT$项]) L <- c(L, sprintf("| %s | %s |", EXL[[it]], paste(vapply(names(POPS), function(p) { r <- CNT[队列 == p & 项 == it]
    if (!nrow(r)) "—" else if (is.na(r$全部)) "not applicable" else sprintf("%s; %s", cnt(r$全部, mask), cnt(r$动脉线, mask)) }, ""), collapse = " | ")))
  for (p in names(POPS)) {
    L <- c(L, "", sprintf("**Table B (%s). Module M items 1, 2 and 4: registered result and each variant (change from registered in brackets)**", POPS[[p]]), "",
           "| | Registered (v3-real-r1) | G1 | G2 | G3 |", "|---|---|---|---|---|")
    g <- function(it, cmp, sub, bd = "") FULL[cohort == p & item == it & comparison == cmp & subset == sub & boundary == bd]
    row <- function(lab, regf, varf) sprintf("| %s | %s | %s |", lab, regf(), paste(vapply(VARS, function(v) varf(v), ""), collapse = " | "))
    L <- c(L, row("Cases analysed: all; arterial line", function() { r <- CNT[队列 == p & 项 == "病例"]; sprintf("%s; %s", cnt(r$全部, mask), cnt(r$动脉线, mask)) },
                  function(v) { s <- ST[队列 == p & 变体 == v]; sprintf("%s; %s%s", cnt(s$剩下, mask), cnt(s$剩下动脉线, mask), VNOTE(p, v)) }))
    I1 <- list(c("引擎 >15 vs 规格 >15", "全部", "Item 1, engine >15 vs specification >15, all cases"), c("引擎 >15 vs 规格 >15", "动脉线", "Item 1, same, arterial-line cases"),
               c("引擎 >15 vs 规格 >15", "其他", "Item 1, same, other cases"), c("引擎 ≥15 vs 规格 ≥15（敏感性）", "全部", "Item 1, ≥15 minutes (sensitivity), all cases"),
               c("引擎 >15 vs 规格 >15（先各自沿用、再取较高值）", "全部", "Item 1, sources carried forward separately, all cases"),
               c("引擎 >15 vs 规格 >15（排除规格时间窗内第一个有效 MAP <65 的病例）", "全部", "Item 1, excluding first valid MAP <65 (registered approximation), all cases"))
    for (q in I1) { r <- g("item1", q[1], q[2]); stopifnot(nrow(r) == 3)
      L <- c(L, row(paste0(q[3], ": net difference in flagged proportion, percentage points (95% CI)"), function() sprintf("%s (%s to %s)", pp(r$net_reg[1]), pp(r$lo_reg[1]), pp(r$hi_reg[1])),
                    function(v) { x <- r[variant == v]; sprintf("%s (%s to %s) [%s]", pp(x$net_var), pp(x$lo_var), pp(x$hi_var), dpp(x$net_diff_change)) }),
             row("&nbsp;&nbsp;kappa", function() k3(r$kappa_reg[1]), function(v) { x <- r[variant == v]; sprintf("%s [%s]", k3(x$kappa_var), dk(x$kappa_change)) })) }
    for (ph in 0:4) { r <- g("item2", sprintf("规格全分辨率 vs 五分钟中位数（起点 %d 分钟）", ph), "动脉线"); stopifnot(nrow(r) == 3)
      L <- c(L, row(sprintf("Item 2, full resolution vs five-minute medians (start %d), arterial line: net difference, percentage points (95%% CI)", ph), function() sprintf("%s (%s to %s)", pp(r$net_reg[1]), pp(r$lo_reg[1]), pp(r$hi_reg[1])),
                    function(v) { x <- r[variant == v]; sprintf("%s (%s to %s) [%s]", pp(x$net_var), pp(x$lo_var), pp(x$hi_var), dpp(x$net_diff_change)) }),
             row("&nbsp;&nbsp;kappa", function() k3(r$kappa_reg[1]), function(v) { x <- r[variant == v]; sprintf("%s [%s]", k3(x$kappa_var), dk(x$kappa_change)) })) }
    I4 <- list(c("引擎组合", "全部", ">15", "Item 4, engine combination, >15, all cases"), c("规格组合", "全部", ">15", "Item 4, specification combination, >15, all cases"),
               c("规格组合", "全部", "≥15", "Item 4, specification combination, ≥15, all cases"), c("规格组合", "动脉线", ">15", "Item 4, specification combination, >15, arterial line"),
               c("规格组合，五分钟中位数（起点 0）", "动脉线", ">15", "Item 4, specification combination with five-minute medians (start 0), >15, arterial line"))
    for (q in I4) { r <- g("item4", q[1], q[2], q[3]); stopifnot(nrow(r) == 3)
      L <- c(L, row(paste0(q[4], ": flagged regardless / indeterminate / not flagged regardless"), function() sprintf("%s / %s / %s", cnt(r$flag_reg[1], mask), cnt(r$indet_reg[1], mask), cnt(r$noflag_reg[1], mask)),
                    function(v) { x <- r[variant == v]; sprintf("%s / %s / %s", cnt(x$flag_var, mask), cnt(x$indet_var, mask), cnt(x$noflag_var, mask)) }),
             row("&nbsp;&nbsp;indeterminate proportion, %", function() pp(r$indet_prop_reg[1]), function(v) { x <- r[variant == v]; sprintf("%s [%s]", pp(x$indet_prop_var), dpp(x$indet_prop_change)) })) } }
  L }
NOTE <- c("Post hoc robustness check (plan protocol/U33_plan.md, tag u33-plan-r1); exposure data only. Rules from the most recent public BP-03 specification: MPOG Standardized Data File – Appendix 2, Measure Specifications, Version 2020 (updated 5 October 2021; BP-03 last updated 20 September 2021), downloaded without sign-in (protocol/external/SOURCES.md). The current specification moved artefact handling and the baseline to phenotypes that require sign-in and could not be checked. The registered results (v3-real-r1) are unchanged.",
  "G1 excludes cases whose highest preoperative MAP (PRE-OP flowsheet records within 24 hours before entering the room, 20–200 mmHg) is <65 mmHg; cases without preoperative records are kept (no fallback is specified); not applicable to VitalDB, which has no preoperative blood-pressure field. G2 applies the public artefact rule to the specification side only: a reading (same case, source and time) is removed when its systolic and diastolic values differ by <5 mmHg, and MAP values <10 are removed with no upper limit (registered rule: 20–200 mmHg); in VitalDB only the MAP <10 part applies because only mean pressures were downloaded. The engine side keeps the registered readings. G3 combines G1 and G2.",
  "Each variant recomputes module M with the frozen functions; per-case results of cases not affected by a variant were identical to the registered ones. Differences are variant minus registered and are descriptive; no tests are made.")
writeLines(c("**Robustness check against the most recent public BP-03 rules (U33, post hoc; exposure data only).**", "", build(FALSE), "", paste0("*", NOTE, "*")),
           file.path("manuscript", "_supp_parts", "U33_results_exact.md"), useBytes = TRUE)
writeLines(c("# U33：按 BP-03 最近一份公开版本的规则做的稳健性检查（output_safe 版：计数 1–10 显示为 <11）", "", "两次独立运行逐字节相同（见 `output_safe/U33_runs_compare.md`）。登记结果不变，仍以 v3-real-r1 为准。", "", build(TRUE), "", paste0("*", NOTE, "*")),
           file.path("output_safe", "U33_results.md"), useBytes = TRUE)
cat("U33 report written; runs identical\n")
