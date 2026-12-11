# ============================================================
# U25f 第 2 项：补充材料 v6 的 S11.3、S11.4 两个部分文件 → manuscript/_supp_parts/U25f_S11_3.md、U25f_S11_4.md
#   S11.3 Decomposition of the aggregation effect (post hoc)：U30 的结果表（U30_results_exact.md）与合成示例（U30_examples.md）原样收入，另加表注（指令第 2 节：
#         82%–89% 的分母是聚合后不再记为低血压的单向损失分钟，并给出反方向的分钟数；D-a、D-b 不是可以相加的分解）；表注中的数字由脚本从 U30 表中取出
#   S11.4 Compatibility with the 2020 public version of BP-03 (post hoc)：U33 的结果表（U33_results_exact.md）原样收入；protocol/external/BP-03_2020_public_rules.md
#         第 4 节对照表的英译（每行的数字多重集合与原文相同，脚本核对）；来源（正文文献 19，SHA-256 取自 protocol/external/SOURCES.md 并重算核对）
#   运行：Rscript --vanilla R/U25f_s11_parts.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
PP <- file.path("manuscript", "_supp_parts")
digits <- function(s) sort(unlist(regmatches(s, gregexpr("[0-9]+", s))))
# ---------- S11.3 ----------
U30 <- rd(file.path(PP, "U30_results_exact.md")); EX <- rd(file.path(PP, "U30_examples.md"))
cell <- function(lab, k) { l <- U30[startsWith(U30, paste0("| ", lab, " |"))]; stopifnot(length(l) == 1); trimws(strsplit(l, "|", fixed = TRUE)[[1]][k + 2]) }
lost <- vapply(1:3, function(k) cell("Minutes below 65 lost on aggregation (B → non-B)", k), "")
rev_ <- vapply(1:3, function(k) cell("Reverse direction: minutes not below 65 at full resolution but below 65 after aggregation", k), "")
b1 <- vapply(1:3, function(k) as.numeric(sub("^.*\\(([0-9.]+)%\\)$", "\\1", cell("&nbsp;&nbsp;b1 median: a valid median ≥65 was used", k))), 0)
fmtm <- function(v) format(round(as.numeric(v)), big.mark = ",", trim = TRUE)
NOTE3 <- sprintf(paste0("*Denominator of the cause percentages: minutes below 65 mmHg at full resolution that are no longer below 65 mmHg after aggregation, a one-directional loss ",
  "(discovery cohort %s, confirmation cohort %s, VitalDB %s minutes); b1 accounted for %s%%–%s%% of it. Time also moved the other way: minutes not below 65 mmHg at full resolution but below 65 mmHg ",
  "after aggregation were %s, %s and %s. The two variants D-a and D-b are alternative rules applied to the same cases, not components of an additive decomposition, and their results should not be added to those of panels A–C.*"),
  fmtm(lost[1]), fmtm(lost[2]), fmtm(lost[3]), sprintf("%.0f", min(b1)), sprintf("%.0f", max(b1)), fmtm(rev_[1]), fmtm(rev_[2]), fmtm(rev_[3]))
S113 <- c("### S11.3 Decomposition of the aggregation effect (post hoc)", "",
  "Post hoc and descriptive, using exposure data only (plan protocol/U30_plan.md, committed before running; tags u30-plan-r1 and u30-r1; two independent runs byte-identical). It describes how much hypotension the algorithm records and at which step the classification changes under five-minute median aggregation; it does not say which classification is physiologically true. The registered results (S11.1) are unchanged.", "",
  U30, "", NOTE3, "", EX, "")
writeLines(S113, file.path(PP, "U25f_S11_3.md"), useBytes = TRUE)
# ---------- S11.4 ----------
U33 <- rd(file.path(PP, "U33_results_exact.md"))
R <- rd(file.path("protocol", "external", "BP-03_2020_public_rules.md")); a <- which(startsWith(R, "## 4.")); tb <- R[(a + 1):length(R)]; tb <- tb[startsWith(tb, "|")]
stopifnot(length(tb) == 13)                                                         # 表头、分隔行与 11 行
EN <- c("| Element | Public version | Approximation in protocol v3.0 | Assessment |", "|---|---|---|---|",
  "| Age <18 years | Excluded | All three cohorts are adults (count 0 in U31F) | Consistent (by cohort definition) |",
  "| ASA 5–6 | Excluded | Not excluded; count 0 in U31F | Same result (no such case in the three cohorts) |",
  "| Baseline MAP | Highest preoperative MAP <65 excluded | Sensitivity analysis: first valid MAP <65 in the specification window excluded | **Not consistent** (recomputed under the public version as G1 of U33) |",
  "| CPT 01996, 01958, labour epidurals | Excluded | The cohorts include only surgical anaesthesia cases | Consistent (by cohort definition) |",
  "| Organ harvest, cardiac surgery, heart, liver and lung transplants, 01999 | Excluded | The cohorts are gastrointestinal and other non-cardiac operations; count 0 by name rules in U31F | Consistent (by cohort definition; neither MOVER nor VitalDB has a CPT field) |",
  "| Invalid times | Excluded | Cases with an undefined specification window are left out of the specification-side comparisons and counted separately | Broadly consistent |",
  "| Artefacts | Systolic and diastolic at least 5 apart; MAP ≥10; no upper limit | MAP 20–200 mmHg, artefact rules of R0; systolic > diastolic required when MAP is computed from them | **Not consistent** (specification side recomputed under the public version as G2 of U33) |",
  "| Higher of two methods | Yes | Yes (specification combination) | Consistent |",
  "| Carry-forward | Up to 5 minutes | 5 minutes on the specification side | Consistent |",
  "| Window start | First reading after the latest of anaesthesia start, patient in room and data-capture start | First reading after the later of anaesthesia start and patient in room (MOVER has no data-capture start; VitalDB uses the recording start in place of patient in room) | Approximate (stated in the protocol) |",
  "| Window end | Patient out of room, else data-capture end, else anaesthesia end | Patient out of room, else anaesthesia end | Approximate (stated in the protocol) |")
stopifnot(length(EN) == length(tb), all(mapply(function(z, e) identical(digits(z), digits(e)), tb, EN)))   # 逐行数字不变
S <- rd(file.path("protocol", "external", "SOURCES.md")); sha <- regmatches(S, regexpr("[0-9a-f]{64}", S)); stopifnot(length(sha) >= 1); sha <- sha[1]
pdf <- file.path("protocol", "external", "MPOG_SDF_MeasureAppendix2020.pdf")
sha_now <- tolower(gsub(" ", "", system2("certutil", c("-hashfile", shQuote(normalizePath(pdf)), "SHA256"), stdout = TRUE)[2])); stopifnot(identical(sha_now, sha))
S114 <- c("### S11.4 Compatibility with the 2020 public version of BP-03 (post hoc)", "",
  sprintf("Source: reference 19 of the main text, the most recent public specification of BP-03 that needs no sign-in (Multicenter Perioperative Outcomes Group, Standardized Data File, Appendix 2: measure specifications, version 2020, updated 5 October 2021; BP-03 last updated 20 September 2021). It was downloaded without sign-in on 24 October 2026; SHA-256 `%s`. The baseline exclusion and the artefact rule used below were checked word for word against the downloaded text. The current specification moved artefact handling and the baseline to phenotypes that require sign-in, so this section checks robustness to the public version and does not represent MPOG's current measure.", sha), "",
  "Post hoc and descriptive, using exposure data only (plan protocol/U33_plan.md, committed before running; tags u33-plan-r1 and u33-r1; two independent runs byte-identical). The registered results (S11.1) are unchanged.", "",
  "**Table S11.4a. Rules of the 2020 public version compared with the approximation of protocol version 3.0.**", "", EN, "",
  U33, "")
writeLines(S114, file.path(PP, "U25f_S11_4.md"), useBytes = TRUE)
cat(sprintf("S11.3 %d lines; S11.4 %d lines; comparison rows %d with identical digits\n", length(S113), length(S114), length(EN) - 2))
