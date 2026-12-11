# ---------- U69（R26 指令第 7 步）：V8e 预设按 v17（r26b）的句子改（由 R/U69_check_wrap.R v8e 在 U38、U48、U49、U50、U59、U60、U62、U64、U66 的增改之后读入；原脚本不改） ----------
# 先把 U66 之后生效的预设（节与提示语）写到 manuscript/_v17_build/U69_v8e_exp_before.txt，供逐条核对
writeLines(vapply(EXP, function(e) paste(e$s, e$cue, sep = "\t"), ""), file.path("manuscript", "_v17_build", "U69_v8e_exp_before.txt"), useBytes = TRUE)
# 按 U66 为止的预设在 v17 上先跑一次（22:54，manuscript/_v17_build/U69_v8e_firstrun_without_exp.txt）：10 处引用对不上预设，都在 r26b 改写或新加的句子中（方法 MD、结果 D1、G2、讨论 DD、图 1 图注 L1）；关键语句都找到
# 规则不变：每处引用对上一条预设（提示语在引用所在句中），关键语句取被引节中支持这句的标题或表、段的原文
S28T <- "### S2.8 Checks, correction and post hoc stress test after the confirmatory analysis (28 October to 7 November 2026)"
# 1. 方法 MD：偏离指向 S2（v16 的 M1 删去此句，r26b 的方法整节重写时恢复）
EXP <- c(EXP, list(list(s = "S2", cue = "Deviations are listed in", kw = c("### S2.7 Deviations relevant to protocol version 3.0", "**After registration**"))))
# 2. 方法 MD：Holm 程序由事前模拟选定（S9）；所引的节与关键语句不变，只换提示语（v16 "a procedure chosen by simulation before registration"）
cueset("a procedure chosen by simulation before registration", "chosen by simulation before registration", "S9")
# 3. 方法 MD：发现队列参照值的选择（S3）；所引的节与关键语句不变，只换提示语（v16 "The discovery reference for CH1 was the linear estimate"）
cueset("The discovery reference for CH1 was the linear estimate", "The discovery references were chosen after that cohort's results were seen", "S3")
# 4. 方法 MD：AI 交叉核对与更正一句（U41、U42；S2）：v16 的两句并为一句，引用 S2 不变；所引的节与关键语句不变，只换提示语（v16 "One error in the five-minute median branch was corrected, and affected analyses were rerun"）
cueset("One error in the five-minute median branch was corrected, and affected analyses were rerun", "one error in the five-minute median branch was corrected, and affected analyses were rerun", "S2")
# 4b. 方法 MD 删去了 v16 中 "none tested a registered hypothesis" 一句（S2 的引用随之不再存在）：去掉它的预设（同 U66 对 M1 删句的处理）
k <- which(vapply(EXP, function(e) e$s == "S2" && identical(e$cue, "none tested a registered hypothesis"), TRUE)); stopifnot(length(k) == 1); EXP <- EXP[-k]
# 5. 方法 D2（补充 01 第 2 节）：U68 的测例（S2.8 新段）
EXP <- c(EXP, list(list(s = "S2", cue = "We then compared outputs from the frozen analysis code with expected values", kw = c(S28T, "**Test cases with expected values derived from the written rules (7 November 2026; method check, synthetic data only).**"))))
# 6. 结果 D1（补充 01 第 2 节）：覆盖率 ≥90% 的无法判定比例（S11.9 表 S11.9d）
EXP <- c(EXP, list(list(s = "S11", cue = "Across cohorts, 17%–21% of cases with ≥90% coverage", kw = c("### S11.9 Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc)",
  "**Table S11.9d.** Classification by coverage stratum, all cases (specification approximation at full resolution, more than 15 minutes).", "254/1,491 (17.0%)", "108/644 (16.8%)", "179/853 (21.0%)"))))
# 7. 结果 G2：无法计算的手术与分母（S11.10 表 S11.10c 与分母说明 E3）
EXP <- c(EXP, list(list(s = "S11", cue = "In the two MOVER cohorts, 172 of 2,010 (8.6%) and 57 of 823 (6.9%) operations", kw = c("### S11.10 Cases excluded for inadequate blood-pressure data (post hoc)",
  "**Table S11.10c.** Classification of all cases before the blood-pressure step, primary rule (more than 15 minutes).", "*Denominators. Percentages in each row use all cases of that row, including those not computable."))))
# 8. 讨论 DD：每 10 分钟关联在 VitalDB 较小（S4）；所引的节与关键语句同 U66 的 D4 预设，只换提示语
cueset("smaller in our registered VitalDB replication", "whereas the per-10-minute association was similar in the two MOVER cohorts and smaller in VitalDB", "S4")
# 9. 讨论 DD：规格可附测例（S2.8）
EXP <- c(EXP, list(list(s = "S2", cue = "Specifications could also come with test cases", kw = c(S28T, "**Acceptance test (28 October 2026).**", "**Correction (30 to 31 October 2026).**"))))
# 10. 图 1 图注 L1：标出因血压数据不足而排除的手术与患者（S11.10 表 S11.10a 与表注 E4）
EXP <- c(EXP, list(list(s = "S11", cue = "with the operations and patients excluded for inadequate blood-pressure data", kw = c("### S11.10 Cases excluded for inadequate blood-pressure data (post hoc)",
  "**Table S11.10a.** Cases before and after the blood-pressure data step.", "A patient counts as excluded at this step when none of the patient's cases had adequate data"))))
