# ---------- U25f：V8e 预设的增改（由 R/U25f_v8e_check.R 在 R/U25e_v8e_check.R 的 EXP 定义之后读入；原脚本不改） ----------
# r8 改写了引用所在的句子：只改提示语（cue），关键语句不变；S2.5 的 AI 说明按 v6 改写；r8 删去了「codes and procedure names are in S8」的写法
#   （r8 写作「codes in S8」，没有「Supplementary Material」前缀，不算引用，记进 U25f 待决定），对应预设删去；r8 新增的引用各加一条
setcue <- function(old, new) { k <- which(vapply(EXP, function(e) identical(e$cue, old), TRUE)); stopifnot(length(k) >= 1); for (i in k) EXP[[i]]$cue <<- new }
setcue("several post hoc analyses were known", "several post hoc results were known")
setcue("Windows, processing, outcome derivation and analysis numbers", "Definitions are in")
setcue("Findings were qualitatively similar across databases", "indings were qualitatively similar across databases")
setcue("five-minute medians remove mainly brief episodes", "consistent with the removal of brief episodes")
k <- which(vapply(EXP, function(e) identical(e$cue, "Code was written and run with assistance from a large language model"), TRUE)); stopifnot(length(k) == 1)
EXP[[k]]$cue <- "under rules that prohibited displaying row-level records"
EXP[[k]]$kw <- c("### S2.5 Software", "R version 4.6.1", "Analysis code was written and run with Claude (Anthropic) through Claude Code on the author's computer")
k <- which(vapply(EXP, function(e) identical(e$cue, "codes and procedure names are in"), TRUE)); stopifnot(length(k) == 1); EXP <- EXP[-k]
EXP <- c(EXP, list(
  list(s = "S2", cue = "All analytic decisions were made or approved by the authors", kw = c("### S2.5 Software", "The authors' post hoc review of the decisions proposed by the AI tool is recorded in Supplementary File 2.")),
  list(s = "S11", cue = "post hoc applied those of the 2020 public version", kw = c("### S11.4 Compatibility with the 2020 public version of BP-03 (post hoc)", "**Table S11.4a. Rules of the 2020 public version compared with the approximation of protocol version 3.0.**")),
  list(s = "S11", cue = "its baseline exclusion removed one patient", kw = c("### S11.4 Compatibility with the 2020 public version of BP-03 (post hoc)", "G1: highest preoperative MAP <65, excluded", "G2: readings removed because systolic and diastolic differ by <5 mmHg")),
  list(s = "S11", cue = "of the hypotensive minutes lost on aggregation", kw = c("### S11.3 Decomposition of the aggregation effect (post hoc)", "*Denominator of the cause percentages: minutes below 65 mmHg at full resolution that are no longer below 65 mmHg after aggregation")),
  list(s = "S10", cue = "Unadjusted ORs were larger", kw = c("### S10.6 Unadjusted estimates (post hoc, descriptive)", "| CH1 | O1 | exposure only |"))))
