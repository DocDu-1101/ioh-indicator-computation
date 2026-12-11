# ============================================================
# U13 第 11 项：冻结前的清单（方案 v2 第 4 稿 §6：代码冻结 tag 之前）。只计算文件的 MD5，不读取任何数据。
# 列出模块 E、F、H、I、§2.6 敏感性模型、运行包装、γ 定义、它们依赖的共用库与测试脚本；输出 output_safe/U13_freeze_manifest.md
# 打 tag 前需要重新生成，并确认与 tag 时的文件一致（本批不打 tag）
# ============================================================
GROUPS <- list(
  `模块 E（精度计算、置换试跑、正式运行）` = c("U11_moduleE.R"),
  `模块 F（plasmode 模拟）` = c("U10_T5_lib.R", "U10_T5_components.R", "U13_T5_run.R"),
  `模块 H` = c("U12_moduleH.R"),
  `模块 I` = c("U12_moduleI.R"),
  `§2.6 敏感性模型` = c("U13_sensitivity.R"),
  `共用：人群、指标、诊断与结局保护` = c("U12_lib.R", "U10_outcome_guard.R", "U11_gamma.R"),
  `共用：上游函数库（R0 / U 系列，已在 tag v2-post-review-r1 或之前的 U 批次中）` = c("config.R", "R_exposure_engine.R", "U_moduleA_engine.R", "U_vitaldb_prep.R", "U_retry.R", "U9_tools.R", "U9b_lib.R"),
  `运行包装` = c("U11_run.ps1", "U13_chunk_run.ps1"),
  `可重复性检查` = c("U13_repro_check.R"),
  `测试` = c("tests/test_U13.R", "tests/test_U12.R", "tests/test_U11_gamma_releff.R", "tests/test_U10_T5.R", "tests/test_U10_guard.R", "tests/test_U9_fault_injection.R",
           "tests/test_U9b_T8a.R", "tests/test_U9b_v8.R", "tests/test_U_moduleA_engine.R", "tests/test_U_negative_controls.R", "tests/test_U_outcome_guard.R",
           "tests/test_U_retry.R", "tests/test_exposure_engine.R"),
  `软件环境` = c("renv.lock"))
rows <- do.call(rbind, lapply(names(GROUPS), function(g) { f <- GROUPS[[g]]
  data.frame(组 = g, 文件 = f, 存在 = file.exists(f), 行数 = vapply(f, function(x) if (file.exists(x)) length(readLines(x, warn = FALSE)) else NA_integer_, integer(1)),
             MD5 = unname(ifelse(file.exists(f), tools::md5sum(f), "缺失")), git跟踪 = vapply(f, function(x) length(system2("git", c("ls-files", "--error-unmatch", shQuote(x)), stdout = TRUE, stderr = FALSE)) > 0, logical(1)),
             stringsAsFactors = FALSE) }))
hd <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)
md <- c("# U13 冻结前清单（方案 v2 第 4 稿；尚未打 tag）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U13_freeze_manifest.R`　　生成时的 git HEAD：", hd, "（清单中的文件以工作区当前内容计算 MD5）"), "",
  sprintf("共 %d 个文件；全部存在：%s；全部已被 git 跟踪：%s（未跟踪的文件会在本批提交时加入）。", nrow(rows), if (all(rows$存在)) "是" else "否", if (all(rows$git跟踪)) "是" else "否"), "",
  "打 tag `u2-prereal-freeze-r1` 之前（方案 §6）：重新运行本脚本，确认所有文件都已提交、MD5 与 tag 中的文件相同；之后对这些文件的任何改动都记入 deviations.md。", "",
  "| 组 | 文件 | 行数 | MD5 | git 跟踪 |", "| --- | --- | --- | --- | --- |",
  sprintf("| %s | `%s` | %s | %s | %s |", rows$组, rows$文件, rows$行数, rows$MD5, ifelse(rows$git跟踪, "是", "否（本批提交）")), "",
  "尚不能冻结的部分（见 U13_待决定.md）：模块 F 的 P3、P3s、P4、P4s 人群加载尚未在 U13_T5_run.R 中实现（调用时报错）。")
writeLines(md, file.path("output_safe", "U13_freeze_manifest.md"), useBytes = FALSE); cat("完成：output_safe/U13_freeze_manifest.md；", nrow(rows), "个文件\n")
