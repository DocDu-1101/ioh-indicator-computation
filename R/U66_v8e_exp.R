# ---------- U66（R25 指令第 6 步）：V8e 预设按 v16（r25b）的句子改（由 R/U66_check_wrap.R v8e 在 U38、U48、U49、U50、U59、U60、U62 的增改之后读入；原脚本不改） ----------
# 先把 U62 之后生效的预设（节与提示语）写到 manuscript/_v16_build/U66_v8e_exp_before.txt，供逐条核对
writeLines(vapply(EXP, function(e) paste(e$s, e$cue, sep = "\t"), ""), file.path("manuscript", "_v16_build", "U66_v8e_exp_before.txt"), useBytes = TRUE)
# 按 U62 为止的预设在 v16 上先跑一次（16:40，manuscript/_v16_build/U66_v8e_firstrun_without_exp.txt）：6 处引用对不上预设，1 句关键语句找不到（S12.1a 原图注，R25 第 4 步已换成一句）
# 1. 方法 M1 删去 "Deviations are listed in Supplementary Material S2 and Supplementary File 2."（R25b M1）：这一处引用不再存在，去掉它的预设（S2 的其他预设不变；Supplementary File 2 另由 E8 核对）
k <- which(vapply(EXP, function(e) e$s == "S2" && identical(e$cue, "Deviations are listed in"), TRUE)); stopifnot(length(k) == 1); EXP <- EXP[-k]
# 2. 结果 Q2 第 1 段（R25b Q2a）改写：原句 "In the post hoc cohorts, the engine flag's OR was … (Supplementary Material S12)" 不再存在，S12 改由新的首句引用（Fig. 3; Supplementary Material S12）；
#    关键语句取三个队列的汇总表与模块 L 全部结果两节的标题（Q2a 的数都在这两节中）
k <- which(vapply(EXP, function(e) e$s == "S12" && identical(e$cue, "In the post hoc cohorts, the engine flag's OR was"), TRUE)); stopifnot(length(k) == 1); EXP <- EXP[-k]
EXP <- c(EXP, list(list(s = "S12", cue = "These descriptive analyses were post hoc outside the confirmation cohort", kw = c("### S12.0 Summary across the three cohorts", "### S12.1 Module L results (v3-real-r1)"))))
# 3. 结果 Q1（R25b R1）：新加 "(by 0.3–4.4 points; Supplementary Material S11)"；关键语句取 S11.3 的标题与其中五分钟取点一行（数在这一行中）
EXP <- c(EXP, list(list(s = "S11", cue = "keeping one reading every 5 minutes lowered the flagged proportion in arterial-line cases much less than aggregation (by", kw = c("### S11.3 Decomposition of the aggregation effect (post hoc)", "| **D-b: five-minute point sample (>15 minutes)** | | | |"))))
# 4. 讨论 D2b（R25b）：所引的节与关键语句不变，只换提示语
cueset("five-minute medians likewise changed the per-10-minute association little", "as did five-minute medians for our per-10-minute association", "S4")
# 5. 讨论 D4（R25b）：两处新引用。S4：VitalDB 登记复现中每 10 分钟的关联（Table S4.0 的 B 一行）；S11：发现队列胰腺手术的比例（S11.9 表 S11.9i，E4 之后的表题）
EXP <- c(EXP, list(list(s = "S4", cue = "smaller in our registered VitalDB replication", kw = c("## S4. Earlier registered analyses (plans v1.1 and v2.0)", "Common minimal model, OR per 10 minutes")),
  list(s = "S11", cue = "pancreatic resections: 49% of flagged and 12% of unflagged discovery-cohort patients", kw = c("### S11.9 Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc)",
    "**Table S11.9i.** Discovery cohort (MOVER): patient, operative and monitoring characteristics by classification.", "| Procedure group: Pancreatic |"))))
# 6. 图 3 图注末句（R25b F3）：句子改为 "Odds ratios of each rule's flag, crude risks and the fractional-random-weight intervals are in Supplementary Material S12."；
#    原关键语句中的 S12.1a 原图注已按 R25 第 4 步换成一句（图移到正文），换成支持新句的 S12.1 的 OR 表题与 S12.0 的标题（粗风险在 S12.0），S12.4 的两句照旧
cueset("and the fractional-random-weight intervals, are in", "Odds ratios of each rule's flag, crude risks and the fractional-random-weight intervals are in", "S12",
  c("### S12.4 Sensitivity of the bootstrap intervals (post hoc)", "Method A: fractional-random-weight bootstrap", "**ORs of the two flags and their ratio**", "### S12.0 Summary across the three cohorts"))
