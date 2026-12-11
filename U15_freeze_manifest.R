# ============================================================
# U15 第 13 项：冻结前的清单（方案 v2 第 7 稿 §6：代码冻结 tag 之前）。只计算文件的 MD5，不读取任何数据。
# 在 U14_freeze_manifest.R 的基础上，加入 U15 新增与修改的文件（稳定性检查、模块 E 完整分析与运行计划、测试），并更新冻结后的运行命令
# 输出 output_safe/U15_freeze_manifest.md。U16 起：方案 v2.0 定稿；本清单在打 tag u2-prereal-freeze-r1 之前生成并随 tag 提交，打 tag 后按清单复核 MD5。
# U16 待决定第 1–3 项改动后：冻结后的命令增加 §3.4 bootstrap 验证（计时试跑中各 2 个重复，正式试跑中各 100 个重复）与跨情形汇总
# U16c：加入写后读回（U16_io.R）、每情形抽查（U16_repro_check.R）与测试 test_U16c.R；运行顺序改为 内存诊断 → 正式试跑（含每情形抽查）→ bootstrap 验证 → 登记后真实结局分析；tag 改为 u2-prereal-freeze-r2
# U17b（登记之后）：分段运行器 U13_chunk_run.ps1 改为口令白名单（只有 U11_moduleE.R 保留）；加入测试 test_U17b.R 与只读的失败计数脚本 U17_failure_counts.R；tag 改为 u2-postreg-fix-r1（r1、r2 保留）
# U18（模块 F 正式试跑之后）：加入 .renvignore（作者确认，2026-10-15）、模块 F 驱动与收尾脚本、汇总脚本 U18_moduleF_report.R；tag 改为 u2-sim-r1（此前各 tag 保留）
# ============================================================
GROUPS <- list(
  `模块 E（精度计算、置换试跑、正式运行）` = c("U11_moduleE.R", "U15_moduleE_full.R", "U15_moduleE_plan.ps1"),
  `模块 F（plasmode 模拟）` = c("U10_T5_lib.R", "U10_T5_components.R", "U13_T5_run.R", "U14_T5_lib.R", "U14_P34_covariates.R", "U16_io.R"),
  `模块 H` = c("U12_moduleH.R"),
  `模块 I` = c("U12_moduleI.R"),
  `§2.6 敏感性模型` = c("U13_sensitivity.R"),
  `共用：人群、指标、诊断、结局保护、结果另存与稳定性检查` = c("U12_lib.R", "U10_outcome_guard.R", "U11_gamma.R", "U15_stability.R"),
  `共用：上游函数库（R0 / U 系列）` = c("config.R", "R_exposure_engine.R", "U_moduleA_engine.R", "U_vitaldb_prep.R", "U_retry.R", "U9_tools.R", "U9b_lib.R", "U9b_lib_analysis.R"),
  `运行包装与比较` = c("U11_run.ps1", "U13_chunk_run.ps1", "U14_double_run.ps1", "U14_compare_runs.R", "U16_pilot_plan.ps1", "U18_moduleF_driver.ps1", "U18_post_driver.ps1"),
  `可重复性检查与报告` = c("U13_repro_check.R", "U14_smoke_report.R", "U16_pilot_repro.R", "U16_pilot_summary.R", "U16_repro_check.R", "U17_failure_counts.R", "U18_moduleF_report.R", "U18_moduleF_s38_facts.R"),
  `测试` = c("tests/test_U17b.R", "tests/test_U16c.R", "tests/test_U16.R", "tests/test_U15.R", "tests/test_U14.R", "tests/test_U13.R", "tests/test_U12.R", "tests/test_U11_gamma_releff.R", "tests/test_U10_T5.R", "tests/test_U10_guard.R", "tests/test_U9_fault_injection.R",
           "tests/test_U9b_T8a.R", "tests/test_U9b_v8.R", "tests/test_U_moduleA_engine.R", "tests/test_U_negative_controls.R", "tests/test_U_outcome_guard.R",
           "tests/test_U_retry.R", "tests/test_exposure_engine.R"),
  `软件环境` = c("renv.lock", ".renvignore"),
  `方案 v2.0（只读）` = c("protocol/U10_protocol_v2_draft.md", "protocol/U4_supplementary_protocol_v2.0.md"))
rows <- do.call(rbind, lapply(names(GROUPS), function(g) { f <- GROUPS[[g]]
  data.frame(组 = g, 文件 = f, 存在 = file.exists(f), 行数 = vapply(f, function(x) if (file.exists(x)) length(readLines(x, warn = FALSE)) else NA_integer_, integer(1)),
             MD5 = unname(ifelse(file.exists(f), tools::md5sum(f), "缺失")), git跟踪 = vapply(f, function(x) length(system2("git", c("ls-files", "--error-unmatch", shQuote(x)), stdout = TRUE, stderr = FALSE)) > 0, logical(1)),
             stringsAsFactors = FALSE) }))
hd <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)
CMD <- c(
  "## 冻结后将要运行的命令及顺序", "",
  "前提：方案 v2.0（第 9 稿）已在 OSF 登记（2026-10-14，osf.io/dujma）；tag `u2-sim-r1` 打在本清单对应的提交上（`u2-prereal-freeze-r1`、`u2-prereal-freeze-r2`、`u2-postreg-fix-r1`、`u2-real-r1` 保留不动；分析代码与 r2 相同，只改了分段运行器的口令白名单，并加了测试、只读的失败计数脚本、.renvignore、模块 F 的驱动 / 收尾 / 汇总脚本）。第 3、4 步已于 2026-10-14 至 10-16 完成（output_safe/U18_progress.md），第 5 步已于 2026-10-14 完成（tag `u2-real-r1`）。以下在项目文件夹的 PowerShell 中运行；每一步的全部尝试都记在 output_safe/U9_tables/ 的运行记录中。", "",
  "### 第 1 步（已完成）：模块 F 计时试跑（方案 §3.7）", "",
  "在 r1 上完成：64 个情形各 20 个重复，只看用时与失败数（output_safe/U16_pilot_summary.md）。按 §3.7 与作者决定：全部情形 n_sim = 1,000；保底：正式试跑累计超过 72 小时仍未完成时，剩余未开始的 P3、P4 全人群情形改为 500 个重复（deviations.md 2026-10-14）。", "",
  "### 第 2 步：Windows 内存诊断（扩展模式）", "",
  "由用户在正式试跑之前运行，结果写进 deviations.md。已于 2026-10-14 15:12 完成，未检测到错误（系统日志事件 1101、1201）。若有报错，停止正式试跑，等硬件处理。", "",
  "### 第 3 步：模块 F 正式试跑（方案登记之后、作者通知之后；每个情形 1,000 个重复，含每情形抽查）", "",
  "用运行计划 `U16_pilot_plan.ps1`，目录为 `U13F_parts`（段文件）与 `U14F_truth`（逐行真值影响量），`-Check 1`（默认）：每个情形完成后在新进程中重跑第 1 段重复与 1 步真值准备并逐位比较（U16_repro_check.R）；不一致 → 移走文件、该情形全部重跑一次、再抽查；再不一致 → 停止并写进待决定。每个 R 进程 30 分钟上限（U13_chunk_run.ps1）；所有 .rds 写后读回核对（U16_io.R）。按人群分组运行（情形序号按方案 §3.6 附表）：",
  "```",
  "powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen \"1-16,49-52,61-64\" -SetupSize 61 -RepSize 20 -Reps 1000 -Dir U13F_parts -LocalDir U14F_truth",
  "powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen \"25-32,55,56\" -SetupSize 10 -RepSize 20 -Reps 1000 -Dir U13F_parts -LocalDir U14F_truth",
  "powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen \"41-48,59,60\" -SetupSize 20 -RepSize 20 -Reps 1000 -Dir U13F_parts -LocalDir U14F_truth",
  "powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen \"17-24,53,54\" -SetupSize 10 -RepSize 20 -Reps 1000 -Dir U13F_parts -LocalDir U14F_truth",
  "powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen \"33-40,57,58\" -SetupSize 20 -RepSize 20 -Reps 1000 -Dir U13F_parts -LocalDir U14F_truth",
  "```",
  "每次坏文件、卡死（超时）、崩溃都记入运行记录（U13_chunk_attempts.tsv、U16c_write_log.tsv、U16c_repro_check.tsv、U13F_parts_status.tsv：情形、文件、时间、第几次尝试）。坏文件的处理：删除、重做该步、续跑（作者确认）。", "",
  "### 第 4 步：§3.4 bootstrap 验证（情形 2、6，各 100 个重复，每个重复 500 次配对 bootstrap）", "",
  "```", "powershell -NoProfile -ExecutionPolicy Bypass -File U16_pilot_plan.ps1 -Scen \"2,6\" -SetupSize 61 -RepSize 20 -Reps 1000 -BootReps 100 -Dir U13F_parts -LocalDir U14F_truth", "```",
  "已完成的准备与重复自动跳过。全部完成后用 `aggregate_scen()` 汇总每个情形，`cross_scenario()` 汇总 false reassurance 与 false alarm（方案 §3.5），`bootval_summary()` 汇总 bootstrap 验证。", "",
  "### 第 5 步：登记后的真实结局分析（双次运行，方案 §6）", "",
  "每个脚本在两个独立的 R 进程中各运行一次，完全相同（差 ≤ 1e-12）才采用：",
  "```", "$env:U_REAL_OUTCOME='YES_AFTER_OSF_V2'",
  "$env:U10E_MODE='real'; powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Plan U15_moduleE_plan.ps1 -Name E_real -Outputs output_safe\\U15_moduleE_results.md,output_safe\\U15_moduleE_results_E3.png,output_safe\\U15_moduleE_results_E3.csv",
  "$env:U12_MODE='real'; $env:U12H_OUT='V2_moduleH'; powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U12_moduleH.R -Name H_real -Outputs output_safe\\V2_moduleH_results.md",
  "$env:U12_MODE='real'; $env:U13I_OUT='V2_moduleI'; powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U12_moduleI.R -Name I_real -Outputs output_safe\\V2_moduleI_results.md",
  "$env:U13S_MODE='real'; $env:U13S_OUT='V2_sensitivity'; powershell -NoProfile -ExecutionPolicy Bypass -File U14_double_run.ps1 -Script U13_sensitivity.R -Name S_real -Outputs output_safe\\V2_sensitivity_results.md", "```",
  "模块 E 用计划脚本 U15_moduleE_plan.ps1：每次运行把两个队列的 2,000 次 bootstrap 分成每段 200 次（每段一个 R 进程，30 分钟上限），再汇总出报告；两次运行的分段文件与报告都参与比较。分段运行器只把口令传给 U11_moduleE.R（U17b 白名单；模块 F 与其他脚本一律清除）。U17 起 U14_double_run.ps1 在同一 PowerShell 进程中用 `&` 调用，使 -Outputs 的多个文件名作为数组传入。")
md <- c("# 冻结清单（方案 v2.0；tag `u2-sim-r1`）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U15_freeze_manifest.R`　　生成时的 git HEAD：", hd, "（MD5 按工作区当前内容计算）"), "",
  sprintf("共 %d 个文件；全部存在：%s；全部已被 git 跟踪：%s。", nrow(rows), if (all(rows$存在)) "是" else "否", if (all(rows$git跟踪)) "是" else "否（本批提交时加入）"), "",
  "| 组 | 文件 | 行数 | MD5 | git 跟踪 |", "| --- | --- | --- | --- | --- |",
  sprintf("| %s | `%s` | %s | %s | %s |", rows$组, rows$文件, rows$行数, rows$MD5, ifelse(rows$git跟踪, "是", "否（本批提交）")), "", CMD)
writeLines(md, file.path("output_safe", "U15_freeze_manifest.md")); cat("完成：output_safe/U15_freeze_manifest.md；", nrow(rows), "个文件\n")
