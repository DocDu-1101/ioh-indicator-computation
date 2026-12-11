# ---------- U60（R22b 指令第 3 步）：V8e 预设按 v13（r22b）的句子改（由 R/U60_check_wrap.R v8e 在 U38、U48、U49、U50、U59 的增改之后读入；原脚本不改） ----------
# 先把 U59 之后生效的预设（节与提示语）写到 manuscript/_v13_build/U60_v8e_exp_before.txt，供逐条核对
writeLines(vapply(EXP, function(e) paste(e$s, e$cue, sep = "\t"), ""), file.path("manuscript", "_v13_build", "U60_v8e_exp_before.txt"), useBytes = TRUE)
# 1. 指令第 3 步：AI 声明「simulations and synthetic verification cases are identified as such」一句的出处改为 S2 与 S11（替换表 V2）。S2 的预设照 U59；
#    另加 S11 的预设，关键语句取补充材料 S11.3 中 U30 合成示例的标题（R21_待决定 第 2 条：U30 的合成示例在 S11.3）
# 2. r22 / r22b 改写了引用所在的句子（按 U59 的预设在 v13 上先跑一次，17:47：5 条预设的提示语找不到）：所引的节与关键语句不变，只换提示语
cueset("reported according to STROBE and RECORD", "Reporting follows STROBE and RECORD", "S1")
cueset("None tested a registered hypothesis", "none tested a registered hypothesis", "S2")                                   # 冒号之后，句首改小写
cueset("one error found in the five-minute median branch was corrected", "One error in the five-minute median branch was corrected, and affected analyses were rerun", "S2")   # 替换表 E03
cueset("or 3.4–4.5 points across all cases (derived from counts", "or 3.4–4.5 points among all cohort cases (derived from counts", "S11")
cueset("as did our earlier registered analyses for the per-10-minute association with five-minute medians", "five-minute medians likewise changed the per-10-minute association little", "S4")
EXP <- c(EXP, list(list(s = "S11", cue = "simulations and synthetic verification cases are identified as such",
  kw = c("### S11.3 Decomposition of the aggregation effect (post hoc)", "**Synthetic examples of aggregation and source order (U30, post hoc; no patient data).**"))))
