# ---------- U72（v18 试组装第 8 步）：V8e 预设按 v18-pre（r30b）的句子改（由 R/U72_check_wrap.R v8e 在 U38 … U69 的增改之后读入；原脚本不改） ----------
# 先把 U69 之后生效的预设（节、提示语与关键语句）写到 manuscript/_v18_build/U72_v8e_exp_before.txt，供逐条核对
writeLines(vapply(EXP, function(e) paste(e$s, e$cue, paste(e$kw, collapse = " ｜ "), sep = "\t"), ""), file.path("manuscript", "_v18_build", "U72_v8e_exp_before.txt"), useBytes = TRUE)
# 按 U69 为止的预设在 v18-pre 上先跑一次（manuscript/_v18_build/U72_v8e_firstrun_without_exp.txt）：48 处引用中 39 处对不上预设——作者改写（r28–r30）换了引用所在的句子；关键语句都找到
# 规则不变：每处引用对上一条预设（提示语在引用所在句中），关键语句取被引节中支持这句的标题或表、段的原文。做法：
#   (a) 句子改写、所引的节与关键语句不变的：只换提示语（cueset）；
#   (b) r30b 新加的引用（S11.1 的两种聚合估计、S7 的 VitalDB 提取、S10.2、S11.2、S7 的完整病例）：加预设，关键语句取所引节的原文；
#   (c) r30b 中已没有对应引用的预设：去掉（方法末句改写后不再引 S2；AI 声明不再引 S2 的登记状态；Box S1 的另一处提法；v17 图 4 图注的 S10 引用，图 4 已移入 S10.2）
cs <- function(old, new, s) cueset(old, new, s)
cs("Reporting follows STROBE and RECORD", "We followed the STROBE and RECORD reporting guidelines", "S1")
cs("The study had three stages", "followed a locally committed, unregistered protocol", "S2")
cs("33 patients in an unrelated screening of time of day", "A separate time-of-day analysis had included 33 confirmation-cohort patients", "S6")
cs("Deviations are listed in", "lists deviations from the protocols", "S2")
cs("Definitions and codes are in", "give the definitions and codes", "S7")
cs("Definitions and codes are in", "give the definitions and codes", "S8")
cs("The discovery references were chosen after that cohort's results were seen", "We chose the discovery reference estimates after seeing the results", "S3")
cs("and E-values", "or calculated E-values", "S10")
cs("one error in the five-minute median branch was corrected, and affected analyses were rerun", "We corrected it and reran the affected analyses", "S2")
cs("We then compared outputs from the frozen analysis code with expected values", "Further checks compared frozen-code outputs with expected values", "S2")
cs("or 3.4–4.5 points among all cohort cases (Supplementary Material S11)", "the reductions were 3.4–4.5 points", "S11")
cs("keeping one reading every 5 minutes lowered the flagged proportion in arterial-line cases much less than aggregation (by", "retaining one reading every 5 minutes reduced the flagged proportion less than median aggregation", "S11")
cs("Across cohorts, 17%–21% of cases with ≥90% coverage", "Even with ≥90% coverage under the engine rules, 17%–21% of cases across cohorts", "S11")
cs("our approximation of MPOG's gap measure BP-02", "our approximation of MPOG's BP-02 measure", "S11")
cs("In the two MOVER cohorts, 172 of 2,010 (8.6%) and 57 of 823 (6.9%) operations", "would have raised the indeterminate proportion by 1.5 and 0.6 percentage points", "S11")
cs("These descriptive analyses were post hoc outside the confirmation cohort", "These descriptive comparisons were post hoc outside the confirmation cohort", "S12")
cs("resampling that kept every patient", "retaining every patient in each resample", "S12")
cs("Ratios of confirmation to discovery ORs were", "Confirmation-to-discovery OR ratios ranged from 0.92 to 1.02", "S10")
cs("linear minutes had a small in-sample AIC advantage", "The confirmation cohort showed little difference in fit", "S10")
cs("unadjusted ORs were larger", "Unadjusted ORs were larger in post hoc analyses", "S10")
cs("as did five-minute medians for our per-10-minute association", "five-minute medians likewise had little effect on the association per 10 minutes", "S4")
cs("whereas the per-10-minute association was similar in the two MOVER cohorts and smaller in VitalDB", "Estimates per 10 minutes were similar in the MOVER cohorts and somewhat smaller in VitalDB", "S4")
cs("pancreatic resections: 49% of flagged and 12% of unflagged discovery-cohort patients", "pancreatic resections accounted for 49% of flagged and 12% of unflagged discovery cases", "S11")
cs("48 of 1,690 non-elective, derived", "48 of 1,690 were non-elective by a derived definition", "S6")
cs("checklist in Supplementary Material S11", "Users should report three counts with the same denominator", "S11")
cs("Specifications could also come with test cases", "Testing our code with AI-generated synthetic cases revealed one defect", "S2")
cs("simulations and synthetic verification cases are identified as such", "simulations and synthetic test cases are identified as such", "S2")
cs("simulations and synthetic verification cases are identified as such", "simulations and synthetic test cases are identified as such", "S11")
cs("Detailed procedure groups are in", "details the procedure groups", "S8")
cs("outcomes O3 and O4 were not computed for the discovery cohort", "its reference estimates for O2–O4 came from post hoc analogues", "S7")
cs("with the operations and patients excluded for inadequate blood-pressure data", "including operations and patients excluded for inadequate blood-pressure data", "S11")
cs("Repository tags, and the post hoc analyses after the confirmatory analysis", "lists repository tags and documents post hoc work after the confirmatory analysis", "S2")
cs("Full factorial results are in", "gives the full factorial results", "S11")
cs("Odds ratios of each rule's flag, crude risks and the fractional-random-weight intervals are in", "reports the OR for each rule's flag, crude risks and fractional-random-weight intervals", "S12")
# (b) r30b 新加的引用
EXP <- c(EXP, list(
  list(s = "S11", cue = "An earlier post hoc rule set gave a reduction of 5.9 points", kw = c("### S11.1 Module M results (v3-real-r1)", "*Note.* Two estimates of aggregation in the same 320 arterial-line patients of the discovery cohort.")),
  list(s = "S7", cue = "retaining cuff values only when they changed may have added uncovered time", kw = c("## S7. Definitions by cohort", "| Data source: VitalDB blood-pressure tracks |", "our extraction kept one row per change of value")),
  list(s = "S10", cue = "confirming CH1", kw = c("### S10.2 Module C1: the four confirmatory hypotheses (CH1 gatekeeper, then Holm) and O4", "| CH1 | 1.12 (1.06–1.19) | 4.70e-05 | 0.05 (gatekeeper) |", "**Figure S10.2a.**")),
  list(s = "S11", cue = "its full-resolution series consists of per-minute medians", kw = c("### S11.2 Post-registration checks (U29b; tag u29b-checks-r1)", "| B2. Code path of the assignment to minutes on the specification side |", "its readings are already per-minute medians")),
  list(s = "S7", cue = "used complete cases (1,326 of 1,363 in C; 725 of 745 in F", kw = c("## S7. Definitions by cohort", "Of 1,363 VitalDB cases, 1,326 were included in the adjusted analysis.", "Of 745 VitalDB arterial-line cases, 725 were included in the adjusted analysis."))))
# (c) r30b 中已没有对应引用的预设
for (q in list(c("S2", "All analytic decisions were made or approved by the authors"), c("S2", "drafted the study protocols, whose registration status is given in"),
               c("S11", "the checklist (Box S1) is in"), c("S10", "Ratios of confirmation to discovery ORs are in"))) {
  k <- which(vapply(EXP, function(e) e$s == q[1] && identical(e$cue, q[2]), TRUE)); stopifnot(length(k) == 1); EXP <- EXP[-k] }
