# ---------- U50（R20）：V8e 预设按 r20 的句子改（由 R/U50_check_wrap.R v8e 在 U38、U48、U49 的增改之后读入；原脚本不改） ----------
# 先把 U49 之后生效的预设（节与提示语）写到 manuscript/_v11_build/U50_v8e_exp_before.txt，供逐条核对
writeLines(vapply(EXP, function(e) paste(e$s, e$cue, sep = "\t"), ""), file.path("manuscript", "_v11_build", "U50_v8e_exp_before.txt"), useBytes = TRUE)
# r20 改写了引用所在的句子：所引的节与关键语句不变，只换提示语
cueset("a procedure chosen before registration by simulation", "a procedure chosen by simulation before registration", "S9")
cueset("Analyses added after the confirmatory analysis are labeled post hoc", "None tested a registered hypothesis", "S2")          # r20 把这一句拆成两句，引用在后一句
cueset("The pattern differed in the post hoc cohorts", "In the post hoc cohorts, concordantly flagged and unflagged patients had similar risks", "S12")
cueset("a pattern also seen for the per-10-minute linear association with five-minute medians in our earlier registered analyses", "as did our earlier registered analyses for the per-10-minute association with five-minute medians", "S4")
# J4 第 4 条：r20 删去了「2020 public artifact rule」一句（2.1–3.1，其数字在补充材料 S11.4 与表 2），删去其预设
cuedrop("the 2020 public artifact rule lowered the specification's flagged proportion", "S11")
