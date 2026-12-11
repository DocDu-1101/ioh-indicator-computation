# ---------- U62（R23 指令第 7 步）：V8e 预设按 v14（r23）的句子改（由 R/U62_check_wrap.R v8e 在 U38、U48、U49、U50、U59、U60 的增改之后读入；原脚本不改） ----------
# 先把 U60 之后生效的预设（节与提示语）写到 manuscript/_v14_build/U62_v8e_exp_before.txt，供逐条核对
writeLines(vapply(EXP, function(e) paste(e$s, e$cue, sep = "\t"), ""), file.path("manuscript", "_v14_build", "U62_v8e_exp_before.txt"), useBytes = TRUE)
# 按 U60 为止的预设在 v14 上先跑一次（23:21，manuscript/_v14_build/U62_v8e_firstrun_without_exp.txt）：2 处引用对不上预设，1 句关键语句找不到
# 1. 结果 Q1（替换表 R2，CS19-26d：删去 "derived from counts;"）：所引的节与关键语句不变，只换提示语
cueset("or 3.4–4.5 points among all cohort cases (derived from counts", "or 3.4–4.5 points among all cohort cases (Supplementary Material S11)", "S11")
# 2. 补充材料 S11.1 的注改为 *Note.* 开头的一段（R23 第 4 步，CS19 H4）：关键语句照改后的文字（内容不变）
kwset("[Note added in draft v8c: the change of 3.4–4.5 percentage points", "*Note.* The change of 3.4–4.5 percentage points")
# 3. 图 1 图注末句（替换表 L1，CS19-14）：句子所述的内容变了（另说登记后的事后分析，含 10 月 30–31 日的代码更正与遮挡压力测试，也在 S2 中列出），
#    提示语换成新句的开头；关键语句保留原有三句（S2.2 的 tag），另加支持新内容的 S2.8 标题与其中更正一段的小标题
cueset("Repository tags are listed in", "Repository tags, and the post hoc analyses after the confirmatory analysis", "S2",
  c("### S2.2 Key tags and commits of the git repository", "`v3-real-r1`", "`u23-plan-r1`", "### S2.8 Checks, correction and post hoc stress test after the confirmatory analysis", "**Correction (30 to 31 October 2026).**"))
