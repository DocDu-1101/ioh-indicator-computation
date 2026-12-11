# ---------- U25g：V8e 预设的增改（由 R/U25g_v8e_check.R 在 U25f 的增改之后读入；原脚本不改） ----------
# r11 改写或新增的引用：只改提示语（cue）或关键语句，r11 新增的引用各加一条；r11 的 Methods Q1 不再引用 S11（U25f 加的那一条删去）
setcue("its baseline exclusion removed one patient", "its baseline exclusion, applicable only in MOVER")
k <- which(vapply(EXP, function(e) identical(e$cue, "post hoc applied those of the 2020 public version"), TRUE)); stopifnot(length(k) == 1); EXP <- EXP[-k]
setkw <- function(cue, old, new) { k <- which(vapply(EXP, function(e) identical(e$cue, cue), TRUE)); stopifnot(length(k) == 1); i <- which(EXP[[k]]$kw == old); stopifnot(length(i) == 1); EXP[[k]]$kw[i] <<- new }
setkw("reported according to STROBE and RECORD", "von Elm et al. (reference 15 of the main text)", "von Elm et al. (reference 18 of the main text)")
setkw("All analytic decisions were made or approved by the authors", "The authors' post hoc review of the decisions proposed by the AI tool is recorded in Supplementary File 2.",
      "The authors' post hoc review of the decisions proposed by the AI tool is recorded in Supplementary File 2, as are the limits of the identifier search (A9")
EXP <- c(EXP, list(
  list(s = "S2", cue = "Changes from the registered methods are listed in", kw = c("### S2.7 Deviations relevant to protocol version 3.0", "**After registration**")),
  list(s = "S11", cue = "the checklist (Box S1) is in", kw = c("### S11.7 Checklist before comparing the indicator across sites or record systems", "**Box S1.** Before comparing a 15-minute hypotension indicator")),
  list(s = "S8", cue = "codes in Supplementary Material S8", kw = c("## S8. Codes, procedure names, data checks and detailed procedure groups", "### S8.1 Major gastrointestinal resections", "Appendix A")),
  list(s = "S11", cue = "too short for MPOG's gap measure BP-02", kw = c("### S11.5 Minutes needed to change indeterminate classifications, and intervals between readings (post hoc)", "**Table A. Indeterminate cases: minutes of hypotension in the uncovered time that would change the classification**", "B3. Indeterminate cases by the longest interval between consecutive readings")),
  list(s = "S11", cue = "the difference between the two databases ranged from", kw = c("### S11.6 Database-wide pass rates by implementation (post hoc)", "**Table B (MOVER). Database-wide BP-03 pass rate by implementation", "**Table C. MOVER minus VitalDB, by implementation", "VitalDB sample restricted to cases with an arterial channel")),
  list(s = "S11", cue = "checklist in Supplementary Material S11", kw = c("### S11.7 Checklist before comparing the indicator across sites or record systems", "6. Modality: report arterial-line and cuff-monitored cases separately")),
  list(s = "S10", cue = "Ratios of confirmation to discovery ORs were", kw = c("### S10.5 Ratios of confirmation to discovery odds ratios", "**Figure S10.5a.**")),
  list(s = "S10", cue = "a ≥30-minute indicator fitted better", kw = c("### S10.3 Module C1: secondary analyses 1–7 and the AIC comparison", "Secondary analysis 3 (≥30-minute indicator vs linear minutes, ΔAIC)"))))
