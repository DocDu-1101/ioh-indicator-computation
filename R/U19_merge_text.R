# ============================================================
# U19（2026-10-16）：把作者放入的草稿 manuscript/manuscript_supp_draft.md 的英文段落逐字并入 manuscript.md 与 supplement.md
# 依据：manuscript/U19_给ClaudeCode的指令.md 第 1–3、5、6 步；作者确认「按指令全部执行」（删改原文记在 output_safe/U19_progress.md）
# 做法：从草稿按行号取段落（逐行断言段首文字，草稿若改动即停止），只做指令规定的占位符替换；新文献先写成占位符
#       <sup>HUBER</sup> 等，由 R/U19_renumber_refs.R 按正文首次引用顺序统一编号。只运行一次（已并入则停止）
# 只处理文本，不读任何数据
# ============================================================
MS <- "manuscript"
rd <- function(f) readLines(file.path(MS, f), encoding = "UTF-8", warn = FALSE)
wr <- function(x, f) { con <- file(file.path(MS, f), open = "wb"); writeLines(enc2utf8(x), con, useBytes = TRUE); close(con) }
dr <- rd("manuscript_supp_draft.md"); ms <- rd("manuscript.md"); sp <- rd("supplement.md")
NEW_TITLE <- "# Intraoperative hypotension and prolonged stay after major gastrointestinal cancer surgery: association in two databases and the effect of blood-pressure data processing"
if (any(grepl("^### Supplementary analyses registered after the primary results", ms))) stop("已并入，不再运行")

L <- function(i, prefix) { if (!startsWith(dr[i], prefix)) stop("草稿第 ", i, " 行与预期不符：", substr(dr[i], 1, 60)); dr[i] }
sub1 <- function(x, old, new) { n <- lengths(regmatches(x, gregexpr(old, x, fixed = TRUE))); if (sum(n) != 1) stop("替换次数不是 1：", old, "（", sum(n), "）")
  sub(old, new, x, fixed = TRUE) }
one <- function(x, prefix) { i <- which(startsWith(x, prefix)); if (length(i) != 1) stop("定位不唯一：", prefix); i }
ins_before <- function(x, i, block) c(x[seq_len(i - 1)], block, x[i:length(x)])

# ---------- 第 1 步：题目与 Abstract ----------
stopifnot(L(189, "Intraoperative hypotension and prolonged stay after major") == sub("^# ", "", NEW_TITLE))
ms[1] <- NEW_TITLE   # 第 1 行已在本脚本运行前由 Edit 改为新题目时也成立（幂等）
for (k in c("Background", "Methods", "Results", "Conclusions")) {
  new <- dr[which(startsWith(dr, paste0("**", k, ":**")))]; if (length(new) != 1) stop("草稿 Abstract 缺：", k)
  ab <- seq(one(ms, "## Abstract"), one(ms, "## Introduction"))
  i <- ab[startsWith(ms[ab], paste0("**", k, ":**"))]; if (length(i) != 1) stop("Abstract 定位：", k)
  ms[i] <- new
}

# ---------- 第 1 步：Introduction ----------
# INSPIRE 一句之后加 Huber 2025（草稿 §3.2「Measurement processing」段中那句的前半句）
huber_first <- "A previous report compared intraoperative blood pressure and hypotension between the INSPIRE and MOVER databases<sup>HUBER</sup>."
i <- one(ms, "Less is known about how intraoperative hypotension relates")
ms[i] <- sub1(ms[i], "(OR for 30 minutes or more 4.88 before and 1.78 [1.36-2.33] after this adjustment)<sup>7</sup>. ",
              paste0("(OR for 30 minutes or more 4.88 before and 1.78 [1.36-2.33] after this adjustment)<sup>7</sup>. ", huber_first, " "))
# 研究目的段末：草稿 Methods 第一段没有列出 VitalDB、同一患者实验与模拟，故用草稿 Abstract Methods 中列出这三项的那一句（逐字）
abs_m <- dr[which(startsWith(dr, "**Methods:**"))]
plans <- regmatches(abs_m, regexpr("Two further plans, registered on the Open Science Framework before their real-outcome analyses, added [^.]*\\.", abs_m))
stopifnot(length(plans) == 1)
i <- one(ms, "We used a publicly accessible perioperative database")
ms[i] <- paste(ms[i], plans)

# ---------- 第 2 步：Methods ----------
meth <- c("### Supplementary analyses registered after the primary results", "",
  "#### Registration, timing and safeguards", "", L(23, "The supplementary analyses were planned"), "",
  sub1(L(25, "Until registration, all association code"), "(Supplementary Material [S-reg])", "(Supplementary Material S12)"), "",
  "#### Module A: within-patient measurement-processing experiment", "", L(29, "To examine whether the way blood pressure"), "",
  sub1(L(31, "For each version we described the measurement error"), "by g-computation.", "by g-computation (Supplementary Material S11)."), "",
  "#### Module B: replication in VitalDB", "",
  sub1(L(35, "VitalDB is a public database"), " [ref: Lee 2022 Sci Data 9:279; PhysioNet dataset doi:10.13026/czw8-9p62; PhysioNet standard citation, Pollard 2026]",
       "<sup>LEE22,PHYSIONET,POLLARD</sup>"), "",
  sub1(L(37, "The primary analysis used a restricted cubic spline"), "Supplementary Material [S-v11]", "Supplementary Material S13"), "",
  "#### Module E: the measurement-processing comparison on clinically used scales", "", L(41, "Because the ORs per 10 minutes were small"), "",
  L(43, "Each E1 ratio was classified on two questions"), "",
  "#### Module H: which summary of intraoperative hypotension fits best", "", L(47, "In response to the question of which component"), "",
  "#### Module I: association within tumour types", "", L(51, "The association was estimated within tumour types"), "",
  "#### Sensitivity models without case duration or without ASA class", "",
  sub1(L(55, "Case duration may lie partly on the pathway"), "(Supplementary Material [S-diag])", "(Supplementary Material S15)"), "",
  "#### Module F: plasmode simulation study", "",
  sub1(sub1(L(59, "To learn under which assumptions"), " [ref: Franklin 2014]", "<sup>FRANKLIN</sup>"), " [ref: Morris 2019]", "<sup>MORRIS</sup>"), "",
  L(61, "The main descriptive quantity was the true attenuation"), "")
stopifnot(L(19, "### Supplementary analyses registered after the primary results [MAIN]") != "", L(57, "#### Module F: plasmode simulation study") != "")
i <- which(ms == "### Specification curve analysis"); i <- i[i > one(ms, "## Methods") & i < one(ms, "## Results")]; stopifnot(length(i) == 1)
ms <- ins_before(ms, i, meth)
# 「Missing data and software」最后一句 → 草稿 §1「Reporting of small counts」的句子
small <- "Counts below 11 were suppressed in internal analysis outputs as a project safeguard; tables in this manuscript report exact counts."
stopifnot(any(grepl(small, dr, fixed = TRUE)))
i <- one(ms, "No covariate in the primary model had missing values")
ms[i] <- sub1(ms[i], "Results in internal reports suppressed cells with fewer than 11 patients; tables in this manuscript report exact counts.", small)

# ---------- 第 3 步：Results（Post hoc analyses 之后）与 Table 3、Table 4 ----------
t3 <- c(paste0("**", sub(" \\[MAIN\\]$", "", sub("^### ", "", L(131, "### Table 3. Measurement processing"))), "**"), "", dr[133:139], "", L(141, "Ratios are processed version / reference"))
stopifnot(all(startsWith(dr[133:139], "|")))
t4 <- c(paste0("**", sub(" \\[MAIN\\]$", "", sub("^### ", "", L(143, "### Table 4. Comparison of hypotension metrics"))), "**"), "", dr[145:154], "",
        sub1(L(156, "ΔAIC is the AIC of the metric"), "Supplementary Table [H]", "Supplementary Table S5"))
stopifnot(all(startsWith(dr[145:154], "|")))
res <- c("### Supplementary analyses", "",
  "#### Measurement error introduced by processing", "", sub1(L(87, "In the Module A populations, sparse sampling"), "(Supplementary Material [S-T8a])", "(Supplementary Material S14)"), "",
  "#### Module A: association under processed exposures", "", L(91, "The reference ORs per 10 minutes were 1.08"), "", L(93, "Post hoc, we note that the pre-specified margin"), "",
  "#### Module B: replication in VitalDB", "", L(97, "In the VitalDB primary population (n = 1,326; 339 events)"), "",
  "#### Module E: comparison on clinically used scales", "", sub1(L(101, "The support rule was met"), "(Table 3; Figure [E3])", "(Table 3; Supplementary Figure S6)"), "",
  L(103, "Under the reference series, the standardised risk"), "", t3, "",
  "#### Module H: comparison of hypotension metrics", "", L(107, "No metric met the pre-specified criteria"), "", t4, "",
  "#### Module I: association within tumour types", "", sub1(L(111, "The interaction between exposure and tumour type"), "(Supplementary Figure [I])", "(Supplementary Figure S7)"), "",
  "#### Sensitivity models without case duration or ASA class", "", L(115, "Removing ASA class from the full model"), "",
  "#### Module F: simulation study", "", L(119, "All 64 scenarios were completed"), "",
  sub1(sub1(L(121, "Unless stated otherwise, the ranges below refer to D3"), "Supplementary Table [F]", "Supplementary Table S6"), "(Figure [F])", "(Figure 5)"), "",
  L(123, "Under M1, five-minute medians retained"), "")
stopifnot(L(117, "#### Module F: simulation study [MAIN, short]") != "")
i_disc <- one(ms, "## Discussion"); stopifnot(ms[i_disc - 2] == "---")
ms <- ins_before(ms, i_disc - 2, res)

# ---------- 第 5 步：Discussion ----------
mp <- L(174, "**Measurement processing.**")
mp <- sub1(mp, " A previous report compared intraoperative blood pressure and hypotension between the INSPIRE and MOVER databases [ref: Huber 2025]; to our knowledge, no previous study has compared processed and full-resolution exposures within the same patients.",
           " To our knowledge, no previous study has compared processed and full-resolution exposures within the same patients.")
mp <- sub(" \\[核对：Huber 2025[^]]*\\]", "", mp); stopifnot(!grepl("[核对", mp, fixed = TRUE))
cd <- sub1(L(178, "**Case duration.**"), " [ref 7].", "<sup>7</sup>.")
wh <- sub1(sub1(L(180, "**Which hypotension matters.**"), " [ref 2] [核对：Walsh 2013 的表述]", "<sup>2</sup>"), " [ref 8].", "<sup>8</sup>.")
disc <- c(mp, "", L(176, "**External cohort.**"), "", cd, "", wh, "", L(182, "**Tumour types.**"), "", L(184, "**Simulation.**"), "")
stopifnot(!any(grepl("\\[(ref|核对|S-|E3|F|H|I)", c(meth, res, disc))))
# 现稿「Post hoc, modelling case duration…」几句压缩为一句，不重复数字
i <- one(ms, "These findings do not establish causation.")
ms[i] <- sub1(ms[i], "Post hoc, modelling case duration with a restricted cubic spline (OR per 10 minutes 1.10, 1.04-1.16) or adding a procedure type by duration interaction (1.10, 1.04-1.16; interaction P = 0.33) did not change the estimate; within procedure types, the OR was 1.09 (0.98-1.22) for colorectal, 1.12 (1.04-1.21) for pancreatic, and 1.04 (0.82-1.33) for other resections.",
              "Post hoc, modelling case duration with a spline or a procedure type by duration interaction did not change the estimate, and estimates within procedure types are given in Supplementary Material S6 (see below).")
ms <- ins_before(ms, i + 2, disc)
# 删除倒数第三段（INSPIRE、尚未申请）
i <- one(ms, "These findings come from one centre and need replication in an independent cohort")
stopifnot(ms[i + 1] == ""); ms <- ms[-c(i, i + 1)]
# Limitations 两句
i <- one(ms, "*Outcome definition.*")
ms[i] <- paste(ms[i], "Postoperative stay was measured from operating-room exit in MOVER and from the end of surgery in VitalDB, a difference of minutes to about an hour; because the prolonged-stay cut-offs are cohort-specific, this affects the comparison of absolute stay only.")
i <- one(ms, "*Measurement.*")
ms[i] <- paste(ms[i], "In VitalDB, about 6% of non-invasive cuff readings may have been merged when consecutive values were identical; the arterial-line analyses are unaffected.")
# Strengths
i <- one(ms, "The study also has strengths.")
ms[i] <- paste(ms[i], "Two further analysis plans were registered on the Open Science Framework before any of their real-outcome analyses (https://osf.io/4dp58; https://osf.io/dujma), with the code frozen under version-control tags, every real-outcome analysis run twice in independent processes, and all deviations dated; the association was examined in an independent public database, and the effect of blood-pressure data processing was tested within the same patients and in a registered simulation study.")
# Conclusions：草稿 Abstract 的 Conclusions，正文版把第一句展开为两句（Abstract 版无数字）
ac <- sub("^\\*\\*Conclusions:\\*\\* ", "", dr[which(startsWith(dr, "**Conclusions:**"))])
s1 <- "Longer time with MAP below 65 mmHg was associated with prolonged stay in MOVER, with a smaller and imprecise estimate in VitalDB and strong sensitivity to adjustment for case duration."
stopifnot(startsWith(ac, s1))
concl <- paste("Longer time with MAP below 65 mmHg was associated with prolonged stay after major gastrointestinal cancer surgery in MOVER.",
               "The estimate in VitalDB was smaller and imprecise, and the association was strongly sensitive to adjustment for case duration.",
               sub(s1, "", ac, fixed = TRUE) |> trimws())
i <- one(ms, "### Conclusions"); stopifnot(ms[i + 1] == "", startsWith(ms[i + 2], "Cumulative intraoperative time with MAP below 65 mmHg"))
ms[i + 2] <- concl

# ---------- 第 6 步：Data availability ----------
i <- one(ms, "**Data availability:**")
ms[i] <- sub1(ms[i], "; we do not redistribute the data.", paste0("; we do not redistribute the data. VitalDB is available from PhysioNet under the Creative Commons Attribution 4.0 International licence<sup>PHYSIONET,POLLARD</sup>."))
ms[i] <- paste(ms[i], "The two registered supplementary analysis plans are at https://osf.io/4dp58 and https://osf.io/dujma (embargoed until publication).")

# ---------- 图注：Figure 5 ----------
fig5 <- paste0("**Figure 5.** Module F plasmode simulation: five-minute medians (D3) in the main scenarios (target OR 1.10 per 10 minutes, covariate effects as specified; 1,000 replicates per scenario). ",
  "Rows: mechanism through which simulated outcomes depended on the reference blood-pressure series (M1, cumulative minutes with MAP below 65 mmHg; M2, minutes beyond 15; M3, a saturating function of minutes; M4, area under 65 mmHg; M5, minutes in episodes shorter than 3 minutes; M6, minutes in episodes of at least 10 minutes; M7, minutes below 65 mmHg in the first 30 minutes of arterial monitoring). ",
  "Columns: base populations (P1, MOVER arterial-line population of Module A; P2, VitalDB arterial-line population of Module A; P3 and P4, full arterial-line populations of MOVER and VitalDB; P3s and P4s, random subsamples of 750 patients drawn afresh from P3 and P4 in each replicate). ",
  "(A) True attenuation of the log OR per 10 minutes, κ = θ_D3 / θ_reference (upper number), and the proportion of replicates in which the version 1.1 rule declared a negligible change (lower number). ",
  "(B) Relative efficiency, RE_lin: ratio of the expected Wald χ² statistics for the association, D3 over reference. ",
  "Colours follow a diverging scale centred on 1 (A, 0.75–1.10; B, 0.70–1.10). * The cap on β bound, so the achieved OR was below 1.10 (Supplementary Table S6a). ",
  "Scenarios without an effect (M0) are not shown because κ and RE_lin are undefined. The simulation describes agreement between processed and full-resolution analyses under each assumed mechanism; it was not used to infer which mechanism operates in MOVER or VitalDB. All scenarios and versions are in Supplementary Table S6.")
i <- one(ms, "**Figure 4.**"); stopifnot(ms[i + 1] == "")
ms <- ins_before(ms, i + 2, c(fig5, ""))

# ---------- 参考文献：6 条新文献（占位键；R/U19_renumber_refs.R 统一编号） ----------
newrefs <- c(
  "HUBER. Huber M, Cannesson M, Lee HC, Wuethrich PY. Intraoperative blood pressure and hypotension in two public anesthesiology datasets. Anesth Analg. 2025;141(4):911-914. doi:10.1213/ANE.0000000000007505",
  "LEE22. Lee HC, Park Y, Yoon SB, Yang SM, Park D, Jung CW. VitalDB, a high-fidelity multi-parameter vital signs database in surgical patients. Sci Data. 2022;9:279. doi:10.1038/s41597-022-01411-5",
  "PHYSIONET. Lee H, Jung C. VitalDB, a high-fidelity multi-parameter vital signs database in surgical patients (version 1.0.0). PhysioNet. 2022. RRID:SCR_007345. doi:10.13026/czw8-9p62",
  "POLLARD. Pollard T, Moody BE, Lehman L, Gow B, Fernandes C, Xie C, Johnson A, Mark RG, Heldt T. PhysioNet as a global platform for biomedical research. Nat Health. 2026;1(8):792-795. doi:10.1038/s44360-026-00096-z",
  "FRANKLIN. Franklin JM, Schneeweiss S, Polinski JM, Rassen JA. Plasmode simulation for the evaluation of pharmacoepidemiologic methods in complex healthcare databases. Comput Stat Data Anal. 2014;72:219-226. doi:10.1016/j.csda.2013.10.018",
  "MORRIS. Morris TP, White IR, Crowther MJ. Using simulation studies to evaluate statistical methods. Stat Med. 2019;38(11):2074-2102. doi:10.1002/sim.8086")
i <- max(which(grepl("^[0-9]+\\. ", ms))); stopifnot(startsWith(ms[i], "24. "))
ms <- append(ms, newrefs, after = i)

wr(ms, "manuscript.md")
message("manuscript.md 已并入：", length(ms), " 行")
