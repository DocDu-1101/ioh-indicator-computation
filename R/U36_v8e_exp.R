# ---------- U36：V8e 预设的增改（由 R/U36_v8e_check.R 在 U25f–U25h 的增改之后读入；原脚本不改） ----------
# r13：「summarised」→「summarized」只改提示语；Table 1 的脚注换成指令第 2 节的段落（S8 的引用改写）；图 2、图 3 的图注整体替换（图 2 新增对 S11 的引用，图 3 对 S12 的引用改写）
setcue("Deviations are summarised in", "Deviations are summarized in")
setcue("detailed groups of each cohort's own analysis", "Detailed procedure groups are in")
k <- which(vapply(EXP, function(e) identical(e$cue, "post hoc fractional-random-weight intervals are shown in"), TRUE)); stopifnot(length(k) == 1); EXP <- EXP[-k]
EXP <- c(EXP, list(
  list(s = "S12", cue = "and the fractional-random-weight intervals, are in", kw = c("### S12.4 Sensitivity of the bootstrap intervals (post hoc)", "Method A: fractional-random-weight bootstrap", "**Figure S12.1a.** All six panels of Figure 3 of draft v7")),
  list(s = "S11", cue = "Full factorial results are in", kw = c("**Item 3: each of the eight combinations against the specification combination**", "**Figure S11.1a.** Figure 2 of draft v7"))))
