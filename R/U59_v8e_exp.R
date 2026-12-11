# ---------- U59（R21 第 4 节）：V8e 预设按 r21 的句子改（由 R/U59_check_wrap.R v8e 在 U38、U48、U49、U50 的增改之后读入；原脚本不改） ----------
# 先把 U50 之后生效的预设（节与提示语）写到 manuscript/_v12_build/U59_v8e_exp_before.txt，供逐条核对
writeLines(vapply(EXP, function(e) paste(e$s, e$cue, sep = "\t"), ""), file.path("manuscript", "_v12_build", "U59_v8e_exp_before.txt"), useBytes = TRUE)
# 1. Q2a、Q2b：两个 OR 与 S12 的引用移到结果 Q2 第 1 段（「In the post hoc cohorts, the engine flag's OR was …」）；原提示语所在的句子（第 2 段）不再引用 S12。所引的节与关键语句不变（S12.1 中两个队列的 primary contrast），只换提示语
cueset("In the post hoc cohorts, concordantly flagged and unflagged patients had similar risks", "In the post hoc cohorts, the engine flag's OR was", "S12")
# 2. AI 声明（替换表 AI 一条）新写的两处 S2 引用：关键语句取自补充材料 v12 中支持该句的文字
EXP <- c(EXP, list(
  list(s = "S2", cue = "drafted the study protocols, whose registration status is given in", kw = c("### S2.1 Registrations", "The discovery analysis was not registered")),
  list(s = "S2", cue = "simulations and synthetic verification cases are identified as such", kw = c("### S2.7 Deviations relevant to protocol version 3.0", "Only simulated outcomes were used.",
    "### S2.8 Checks, correction and post hoc stress test after the confirmatory analysis", "on synthetic test cases identified one confirmed defect"))))
