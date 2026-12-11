# ---------- U48（R18b）：V8e 预设按 r18b 的句子增改（由 R/U48_check_wrap.R v8e 在 U38 的增改之后读入；原脚本不改） ----------
# r15–r18 改写了引用所在的句子。原则：所引的节与关键语句不变的，只换提示语；所述内容变了的，关键语句换成补充材料 v9b 中支持该句的文字；r18b 中已没有的句子，删去其预设
cueset <- function(old, new, s, kw = NULL) { j <- which(vapply(EXP, function(e) e$s == s && e$cue == old, TRUE)); stopifnot(length(j) == 1); EXP[[j]]$cue <<- new; if (!is.null(kw)) EXP[[j]]$kw <<- kw }
cuedrop <- function(old, s) { j <- which(vapply(EXP, function(e) e$s == s && e$cue == old, TRUE)); stopifnot(length(j) == 1); EXP <<- EXP[-j] }
kwset <- function(old, new) { n <- 0; for (j in seq_along(EXP)) { k <- EXP[[j]]$kw == old; n <- n + sum(k); EXP[[j]]$kw[k] <<- new }; stopifnot(n >= 1) }
# 1. 只换提示语（节与关键语句照旧）
cueset("Deviations are summarized in", "Deviations are listed in", "S2")
cueset("Definitions are in", "Definitions and codes are in", "S7")
cueset("codes in Supplementary Material S8", "Definitions and codes are in", "S8")
cueset("we used to approximate MPOG's gap measure BP-02", "our approximation of MPOG's gap measure BP-02", "S11")
cueset("fractional-random-weight bootstrap", "Resampling that kept every patient", "S12")
cueset("its baseline exclusion, applicable only in MOVER", "the 2020 public artifact rule lowered the specification's flagged proportion", "S11")
# 2. 句子所述的内容变了：关键语句换成支持 r18b 句子的文字
cueset("of the hypotensive minutes lost on aggregation", "or 3.4–4.5 points across all cases (derived from counts", "S11",
  c("### S11.1 Module M results (v3-real-r1)", "[Note added in draft v8c: the change of 3.4–4.5 percentage points"))
cueset("a ≥30-minute indicator fitted better", "linear minutes had a small in-sample AIC advantage", "S10", c("### S10.3 Module C1: secondary analyses 1–7 and the AIC comparison"))
cueset("consistent with the removal of brief episodes", "a pattern also seen for the per-10-minute linear association with five-minute medians in our earlier registered analyses", "S4",
  c("## S4. Earlier registered analyses (plans v1.1 and v2.0)", "Ratio of ORs per 10 minutes, D3 (primary) against the reference: 0.995 (0.984–1.004) in MOVER and 0.997 (0.984–1.010) in VitalDB"))
# 3. Box S1 第 3 版（补充材料 S11.7）的关键语句
kwset("**Box S1.** Before comparing a 15-minute hypotension indicator", "**Box S1. Two kinds of uncertainty in a 15-minute hypotension indicator")
kwset("6. Modality: report arterial-line and cuff-monitored cases separately", "**What was observed, and what to check first:**")
# 4. r18b 中已没有的句子
cuedrop("indings were qualitatively similar across databases", "S11")
cuedrop("the difference between the two databases ranged from", "S11")
# 5. r15–r18 新写的引用
EXP <- c(EXP, list(
  list(s = "S3", cue = "The discovery reference for CH1 was the linear estimate", kw = c("## S3. Discovery cohort", "### S3.3 Linear versus spline-derived quantities")),
  list(s = "S2", cue = "Analyses added after the confirmatory analysis are labeled post hoc", kw = c("### S2.7 Deviations relevant to protocol version 3.0", "**After registration**")),
  list(s = "S2", cue = "one error found in the five-minute median branch was corrected", kw = c("### S2.8 Checks, correction and post hoc stress test after the confirmatory analysis", "**Acceptance test (28 October 2026).**", "**Correction (30 to 31 October 2026).**")),
  list(s = "S11", cue = "Extending carry-forward to 15 minutes, which by construction can only resolve indeterminate classifications", kw = c("### S11.8 Record-masking stress test (post hoc)", "**Primary measure.**", "**Table S11.8b.")),
  list(s = "S12", cue = "The pattern differed in the post hoc cohorts", kw = c("### S12.1 Module L results (v3-real-r1)", "##### Discovery cohort R0 (n = 730): primary contrast", "##### VitalDB (n = 1,363): primary contrast")),
  list(s = "S6", cue = "48 of 1,690 non-elective, derived", kw = c("### S6.3 Overlap between the confirmation cohort", "for 48 of them this was the index operation"))))
