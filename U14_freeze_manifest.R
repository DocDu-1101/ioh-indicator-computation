# ============================================================
# U14 第 12 项：冻结前的清单（方案 v2 第 5 / 6 稿 §6：代码冻结 tag 之前）。只计算文件的 MD5，不读取任何数据。
# 在 U13_freeze_manifest.R 的基础上，加入 U14 新增与修改的文件，并列出冻结后将要运行的命令及顺序
# 输出 output_safe/U14_freeze_manifest.md。打 tag 前需重新生成，确认与 tag 时的文件一致（本批不打 tag）
# ============================================================
GROUPS <- list(
  `模块 E（精度计算、置换试跑、正式运行）` = c("U11_moduleE.R"),
  `模块 F（plasmode 模拟）` = c("U10_T5_lib.R", "U10_T5_components.R", "U13_T5_run.R", "U14_T5_lib.R", "U14_P34_covariates.R"),
  `模块 H` = c("U12_moduleH.R"),
  `模块 I` = c("U12_moduleI.R"),
  `§2.6 敏感性模型` = c("U13_sensitivity.R"),
  `共用：人群、指标、诊断、结局保护与结果另存` = c("U12_lib.R", "U10_outcome_guard.R", "U11_gamma.R"),
  `共用：上游函数库（R0 / U 系列）` = c("config.R", "R_exposure_engine.R", "U_moduleA_engine.R", "U_vitaldb_prep.R", "U_retry.R", "U9_tools.R", "U9b_lib.R", "U9b_lib_analysis.R"),
  `运行包装与比较` = c("U11_run.ps1", "U13_chunk_run.ps1", "U14_double_run.ps1", "U14_compare_runs.R"),
  `可重复性检查与报告` = c("U13_repro_check.R", "U14_smoke_report.R"),
  `测试` = c("tests/test_U14.R", "tests/test_U13.R", "tests/test_U12.R", "tests/test_U11_gamma_releff.R", "tests/test_U10_T5.R", "tests/test_U10_guard.R", "tests/test_U9_fault_injection.R",
           "tests/test_U9b_T8a.R", "tests/test_U9b_v8.R", "tests/test_U_moduleA_engine.R", "tests/test_U_negative_controls.R", "tests/test_U_outcome_guard.R",
           "tests/test_U_retry.R", "tests/test_exposure_engine.R"),
  `软件环境` = c("renv.lock"))
rows <- do.call(rbind, lapply(names(GROUPS), function(g) { f <- GROUPS[[g]]
  data.frame(组 = g, 文件 = f, 存在 = file.exists(f), 行数 = vapply(f, function(x) if (file.exists(x)) length(readLines(x, warn = FALSE)) else NA_integer_, integer(1)),
             MD5 = unname(ifelse(file.exists(f), tools::md5sum(f), "缺失")), git跟踪 = vapply(f, function(x) length(system2("git", c("ls-files", "--error-unmatch", shQuote(x)), stdout = TRUE, stderr = FALSE)) > 0, logical(1)),
             stringsAsFactors = FALSE) }))
hd <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)
CMD <- c(
  "## 冻结后将要运行的命令及顺序", "",
  "前提：方案 v2 定稿、临床合作者确认；打 tag `u2-prereal-freeze-r1`（方案 §6）。以下在项目文件夹的 PowerShell 中运行；每一步的全部尝试都记在 output_safe/U9_tables/ 的运行记录中。", "",
  "### 第 1 步：模块 F 计时试跑（方案 §3.7；每个情形 20 次重复，只看用时与失败数）", "",
  "对每个情形 s = 1–64：先完成准备步骤（β 校准与叠加真值，可续跑），再跑 20 次重复。",
  "```", "$env:U13F_PARTS='U14F_pilot'; $env:U13F_LOCAL='U14F_pilot'; $env:U13F_SCEN='<s>'",
  "$env:U13F_TASK='setup'; powershell -NoProfile -ExecutionPolicy Bypass -File U13_chunk_run.ps1 -Script U13_T5_run.R -FromVar U13F_FROM -ToVar U13F_TO -First 1 -Last <步骤数> -Size <每段步骤数> -PartPattern 'output_safe\\U9_tables\\U14F_pilot\\S<s>_step_{0:000}.done'",
  "$env:U13F_TASK='reps';  powershell -NoProfile -ExecutionPolicy Bypass -File U13_chunk_run.ps1 -Script U13_T5_run.R -FromVar U13F_FROM -ToVar U13F_TO -First 1 -Last 20 -Size <每段重复数> -PartPattern 'output_safe\\U9_tables\\U14F_pilot\\S<s>_{0:0000}-{1:0000}.rds'", "```",
  "每段大小按冒烟测试与计时结果确定，使每个 R 进程平均不超过 3 分钟；预计总时间 > 48 小时时，P3、P4 全人群的 n_sim 降为 500（方案 §3.7）。", "",
  "### 第 2 步：模块 F 正式试跑（方案登记之后；每个情形 1,000 次重复，P3、P4 可能为 500）", "",
  "同第 1 步，目录改为 `U13F_parts`、`U14F_truth`（默认值），`-Last 1000`。开始前：把已完成的一段在新进程中重跑，必须逐位相同（方案 §3.7）。跑完后用 `aggregate_scen()` 汇总每个情形。", "",
  "### 第 3 步：登记后的真实结局分析（双次运行，方案 §6）", "",
  "每个脚本在两个独立的 R 进程中各运行一次，完全相同（差 ≤ 1e-12）才采用：",
  "```", "$env:U_REAL_OUTCOME='YES_AFTER_OSF_V2'",
  "$env:U10E_MODE='real'; powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U11_moduleE.R -Name E_real -Outputs <模块 E 的输出文件>",
  "$env:U12_MODE='real';  powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U12_moduleH.R -Name H_real -Outputs output_safe\\U12_moduleH_results.md",
  "$env:U13I_OUT='U14_moduleI'; powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U12_moduleI.R -Name I_real -Outputs output_safe\\U14_moduleI_results.md",
  "$env:U13S_MODE='real'; powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U13_sensitivity.R -Name S_real -Outputs output_safe\\U13_sensitivity_results.md", "```",
  "注意：模块 E 的 real 模式在 U11_moduleE.R 中目前仍被拒绝运行（登记前的保护），冻结前需要实现 real 分支的报告（见 U14_待决定.md）。")
md <- c("# U14 冻结前清单（方案 v2 第 5 / 6 稿；尚未打 tag）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U14_freeze_manifest.R`　　生成时的 git HEAD：", hd, "（MD5 按工作区当前内容计算）"), "",
  sprintf("共 %d 个文件；全部存在：%s；全部已被 git 跟踪：%s。", nrow(rows), if (all(rows$存在)) "是" else "否", if (all(rows$git跟踪)) "是" else "否（本批提交时加入）"), "",
  "| 组 | 文件 | 行数 | MD5 | git 跟踪 |", "| --- | --- | --- | --- | --- |",
  sprintf("| %s | `%s` | %s | %s | %s |", rows$组, rows$文件, rows$行数, rows$MD5, ifelse(rows$git跟踪, "是", "否（本批提交）")), "", CMD)
writeLines(md, file.path("output_safe", "U14_freeze_manifest.md")); cat("完成：output_safe/U14_freeze_manifest.md；", nrow(rows), "个文件\n")
