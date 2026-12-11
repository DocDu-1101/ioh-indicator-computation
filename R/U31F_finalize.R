# ============================================================
# U31F 收尾：两次独立运行（derived_local/U31F/run1、run2）的输出逐字节比较；通过后与登记结果（v3-real-r1：derived_local/U29_real/run1/M_<队列>_item{1,2,4}.csv）并列写报告
#   精确数版 → manuscript/_supp_parts/U31F_results_exact.md 与 U31F_full_exact.csv（全部行）；<11 版 → output_safe/U31F_results.md（病例计数 1–10 显示为 <11）
#   差值 = 变体减登记；只描述，不设检验。没有排除任何病例的变体不重算，该格即登记结果
#   运行：Rscript --vanilla R/U31F_finalize.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
R1 <- file.path("derived_local", "U31F", "run1"); R2 <- file.path("derived_local", "U31F", "run2"); REG <- file.path("derived_local", "U29_real", "run1")
f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE)); stopifnot(identical(f1, f2), length(f1) > 0)
m1 <- unname(tools::md5sum(file.path(R1, f1))); m2 <- unname(tools::md5sum(file.path(R2, f2))); same <- m1 == m2
writeLines(c("# U31F：两次独立运行的比较", "", "| 文件 | run1 MD5 | run2 MD5 | 逐字节相同 |", "|---|---|---|---|", sprintf("| `%s` | `%s` | `%s` | %s |", f1, m1, m2, ifelse(same, "是", "**否**")), "",
             sprintf("结论：%s", if (all(same)) "PASS（两次运行逐字节相同）" else "FAIL")), file.path("output_safe", "U31F_runs_compare.md"), useBytes = TRUE)
if (!all(same)) stop("两次运行不一致")
POPS <- c(R0 = "Discovery cohort (MOVER)", C = "Confirmation cohort (MOVER)", VDB = "VitalDB"); VARS <- c("F1", "F2", "F3")
rd <- function(d, f) fread(file.path(d, f), encoding = "UTF-8")
EXC <- rbindlist(lapply(names(POPS), function(p) rd(R1, sprintf("U31F_%s_exclusions.csv", p))))
ST <- rbindlist(lapply(names(POPS), function(p) rbindlist(lapply(VARS, function(v) rd(R1, sprintf("U31F_%s_%s_status.csv", p, v))))))
item <- function(p, v, it) if (v == "REG") rd(REG, sprintf("M_%s_%s.csv", p, it)) else if (ST[队列 == p & 变体 == v]$重算) rd(R1, sprintf("U31F_%s_%s_%s.csv", p, v, it)) else rd(REG, sprintf("M_%s_%s.csv", p, it))
# ---------- 全部行（长表） ----------
FULL <- rbindlist(lapply(names(POPS), function(p) { reg1 <- item(p, "REG", "item1"); reg2 <- item(p, "REG", "item2"); reg4 <- item(p, "REG", "item4")
  rbindlist(lapply(VARS, function(v) { a <- item(p, v, "item1"); b <- item(p, v, "item2"); c4 <- item(p, v, "item4")
    k12 <- function(r, x, lab) { stopifnot(identical(r$比较, x$比较), identical(r$子集, x$子集))
      data.table(cohort = p, variant = v, item = lab, comparison = r$比较, subset = r$子集, boundary = "", n_reg = r$n, n_var = x$n,
                 net_reg = r$net_diff, lo_reg = r$net_lo, hi_reg = r$net_hi, net_var = x$net_diff, lo_var = x$net_lo, hi_var = x$net_hi, net_diff_change = x$net_diff - r$net_diff,
                 kappa_reg = r$kappa, kappa_var = x$kappa, kappa_change = x$kappa - r$kappa) }
    stopifnot(identical(reg4$规则, c4$规则), identical(reg4$子集, c4$子集), identical(reg4$边界, c4$边界))
    i4 <- data.table(cohort = p, variant = v, item = "item4", comparison = reg4$规则, subset = reg4$子集, boundary = reg4$边界, n_reg = reg4$n, n_var = c4$n,
                     flag_reg = reg4$一定标记, indet_reg = reg4$无法确定, noflag_reg = reg4$一定不标记, flag_var = c4$一定标记, indet_var = c4$无法确定, noflag_var = c4$一定不标记,
                     indet_prop_reg = reg4$无法确定比例, indet_prop_var = c4$无法确定比例, indet_prop_change = c4$无法确定比例 - reg4$无法确定比例)
    rbind(k12(reg1, a, "item1"), k12(reg2, b, "item2"), i4, fill = TRUE) })) }), fill = TRUE)
setcolorder(FULL, c("cohort", "variant", "item", "comparison", "subset", "boundary"))
fwrite(FULL, file.path("manuscript", "_supp_parts", "U31F_full_exact.csv"))
# ---------- 报告 ----------
cnt <- function(v, mask) { v <- round(v); if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }
nz <- function(s) sub("^[-+]?(0[.]0+)$", "\\1", s); pp <- function(x) nz(sprintf("%.1f", 100 * x)); dpp <- function(x) nz(sprintf("%+.1f", 100 * x)); k3 <- function(x) sprintf("%.3f", x); dk <- function(x) nz(sprintf("%+.3f", x))   # 四舍五入为 0 时不显示正负号
EXL <- c("病例" = "Cases", "F1：ASA ≥5" = "F1: ASA physical status ≥5", "F1：ASA 缺失（不排除）" = "F1: ASA missing (not excluded)", "F1：器官获取（名称规则）" = "F1: organ procurement (name rule)",
         "F1：排除合计" = "F1: excluded in total", "F2：基线第 1 级（术前 PRE-OP 记录）" = "F2: baseline from level 1 (preoperative PRE-OP records)",
         "F2：基线第 2 级（进室后第一个 MAP）" = "F2: baseline from level 2 (first MAP in room)", "F2：基线第 3 级（规格时间窗内第一个有效 MAP，近似）" = "F2: baseline from level 3 (first valid MAP in the specification window; approximation)",
         "F2：三级都没有（不排除）" = "F2: no baseline at any level (not excluded)", "F2：基线 <60，第 1 级" = "F2: baseline <60, level 1", "F2：基线 <60，第 2 级" = "F2: baseline <60, level 2",
         "F2：基线 <60，第 3 级" = "F2: baseline <60, level 3", "F2：排除合计" = "F2: excluded in total", "F3：排除合计（F1 或 F2）" = "F3: excluded in total (F1 or F2)", "F3：两条都符合" = "F3: meeting both",
         "核对：年龄 <18" = "Check: age <18 years", "核对：年龄无法转为数值" = "Check: age not numeric", "核对：心脏手术（名称规则）" = "Check: cardiac surgery (name rule)",
         "核对：科室不是 General surgery（只适用于 VitalDB）" = "Check: department other than General surgery (VitalDB only)")
stopifnot(all(EXC$项 %in% names(EXL)))
build <- function(mask) {
  L <- c("**Table A. Cases meeting each exclusion, by cohort (all cases; arterial-line cases)**", "", sprintf("| | %s |", paste(POPS, collapse = " | ")), paste0("|", strrep("---|", 4)))
  for (it in unique(EXC$项)) L <- c(L, sprintf("| %s | %s |", EXL[[it]], paste(vapply(names(POPS), function(p) { r <- EXC[队列 == p & 项 == it]; sprintf("%s; %s", cnt(r$全部, mask), cnt(r$动脉线, mask)) }, ""), collapse = " | ")))
  for (p in names(POPS)) {
    L <- c(L, "", sprintf("**Table B (%s). Module M items 1, 2 and 4: registered result and each exclusion variant (change from registered in brackets)**", POPS[[p]]), "",
           "| | Registered (v3-real-r1) | F1 | F2 | F3 |", "|---|---|---|---|---|")
    g <- function(it, cmp, sub, bd = "") FULL[cohort == p & item == it & comparison == cmp & subset == sub & boundary == bd]
    row <- function(lab, regf, varf) { cells <- vapply(VARS, function(v) varf(v), "")
      sprintf("| %s | %s | %s |", lab, regf(), paste(cells, collapse = " | ")) }
    L <- c(L, row("Cases analysed: all; arterial line", function() { r <- EXC[队列 == p & 项 == "病例"]; sprintf("%s; %s", cnt(r$全部, mask), cnt(r$动脉线, mask)) },
                  function(v) { s <- ST[队列 == p & 变体 == v]; sprintf("%s; %s%s", cnt(s$剩下, mask), cnt(s$剩下动脉线, mask), if (s$重算) "" else " (none excluded; registered result)") }))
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
NOTE <- c("Post hoc robustness check (plan protocol/U31F_plan.md, tag u31f-plan-r1); exposure data only. The exclusion thresholds come from a secondary description of the MPOG BP-03 logic that could not be verified from public sources (the public specification page lists no exclusions and the flowchart requires sign-in); they are not the official MPOG definition.",
  "F1 excludes ASA physical status 5–6 and organ procurement identified from procedure names (neither database has a CPT field). F2 excludes a baseline MAP <60 mmHg, taking the baseline from the highest available level: (1) preoperative PRE-OP flowsheet records within 24 hours before entering the room (median; MOVER only; VitalDB has no preoperative blood-pressure field), (2) the first MAP in the room (VitalDB: from the start of recording, as it has no in-room time), (3) the first valid MAP in the specification window (approximation). F3 applies both. Cases without ASA or without a baseline at any level were kept.",
  "Age <18 years, cardiac surgery and labour epidurals are excluded by the cohort definitions; the counts in Table A confirm this where a field exists. Each variant recomputes module M with the frozen function on the remaining cases; per-case results were identical to the registered ones. Differences are variant minus registered and are descriptive; no tests are made.")
writeLines(c("**Robustness check against an unverified description of the BP-03 exclusions (U31F, post hoc; exposure data only).**", "", build(FALSE), "", paste0("*", NOTE, "*")),
           file.path("manuscript", "_supp_parts", "U31F_results_exact.md"), useBytes = TRUE)
writeLines(c("# U31F：按无法核实的 BP-03 排除标准做的稳健性检查（output_safe 版：病例计数 1–10 显示为 <11）", "", "两次独立运行逐字节相同（见 `output_safe/U31F_runs_compare.md`）。登记结果不变，仍以 v3-real-r1 为准。", "", build(TRUE), "", paste0("*", NOTE, "*")),
           file.path("output_safe", "U31F_results.md"), useBytes = TRUE)
cat("U31F report written; runs identical\n")
