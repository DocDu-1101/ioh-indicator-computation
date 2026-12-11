# ============================================================
# U39：补跑复现的报告 → C:/mover/repro_20261027/U39_repro_report.md，副本 → output_safe/U39_repro_report.md（新文件；U38b 的报告不覆盖；已存在时停止，不覆盖）
#   汇总 R/U39_repro.sh 的各任务（U39_jobs.tsv，同一任务有多行时取最后一行；前面的失败行写进「过程记录」）、各任务的路径检查、
#   只读输入的出处（U39_inputs.tsv）、程序库核对（U39_lib_check.tsv）、PDF 元数据的比较（U39_pdf_meta.tsv，第 3 步），以及没有做的项。
#   只汇总计数与 MD5，不显示任何文件内容；口令的值不写进报告
#   运行：Rscript --vanilla R/U39_report.R
# ============================================================
ROOT <- "C:/mover/repro_20261027"
rt <- function(f, ...) if (file.exists(f)) read.delim(f, sep = "\t", stringsAsFactors = FALSE, colClasses = "character", check.names = FALSE, ...) else NULL
row <- function(d) if (!is.null(d) && nrow(d)) sprintf("| %s |", apply(d, 1, paste, collapse = " | ")) else "| — |"
md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_
ORD <- c("c0b", "r0", "modA", "u26", "u24c", "u24b", "r0post", "modCD", "modBV", "modBM", "v2HIS", "v2E", "u23in", "u24in", "t8a", "modF", "u27")
J0 <- rt(file.path(ROOT, "U39_jobs.tsv"))
# 同一任务有多行时：取最后一次完成并比较过的（文件计数不空）；都没有完成的取最后一行。没有完成的各次尝试另列在过程记录（第 8 节）
pick <- function(d) { ok <- d[d$files != "", , drop = FALSE]; if (nrow(ok)) ok[nrow(ok), ] else d[nrow(d), ] }
J1 <- J0[J0$job %in% ORD, ]; J <- do.call(rbind, lapply(split(J1, J1$job), pick)); J <- J[order(match(J$job, ORD)), ]
FAILS <- J0[J0$files == "", c("job", "tag", "status")]
PM <- rt(file.path(ROOT, "U39_pdf_meta.tsv")); LB <- rt(file.path(ROOT, "U39_lib_check.tsv"))
# u27-power-r2 核对过两次：第一次是 u27 结果所用的克隆（之后改名为 u27-power-r2_fail_lib），最后一次是禁止联网下载后重建、程序包被回滚的克隆
i27 <- which(LB$clone == "u27-power-r2"); if (length(i27) >= 2) { LB$clone[i27[1]] <- "u27-power-r2_fail_lib（u27 结果所用的克隆）"; LB$clone[i27[length(i27)]] <- "u27-power-r2（禁止联网下载后重建；程序包被回滚）" }
LB <- LB[!duplicated(LB$clone, fromLast = TRUE), ]
IN <- rt(file.path(ROOT, "U39_inputs.tsv"), header = FALSE, col.names = c("job", "path", "md5")); IN <- unique(IN)
# 双次运行任务的跨项目核对（U39_u14_cross.txt：「== 任务 运行名」之后是各文件的结果与一行 COMPARE）；同一任务与运行名取最后一段
XL <- if (file.exists(file.path(ROOT, "U39_u14_cross.txt"))) readLines(file.path(ROOT, "U39_u14_cross.txt"), encoding = "UTF-8", warn = FALSE) else character()
hb <- grep("^== ", XL); XC <- if (length(hb)) do.call(rbind, lapply(seq_along(hb), function(i) { e <- if (i < length(hb)) hb[i + 1] - 1 else length(XL); b <- XL[hb[i]:e]
  h <- strsplit(sub("^== ", "", b[1]), " ")[[1]]; cm <- grep("^COMPARE:", b, value = TRUE)
  data.frame(job = h[1], run = sub("（.*$", "", h[2]), result = if (length(cm)) sub("^COMPARE: ", "", cm[1]) else sub("^== [^ ]+ [^ ]+[：]?", "", b[1])) })) else NULL
if (!is.null(XC)) XC <- XC[!duplicated(paste(XC$job, XC$run), fromLast = TRUE), ]
# 哈希不同的 .rds 逐元素比较（U39_rds_check.tsv）：同一任务与文件取最后一行，按任务汇总
RC <- rt(file.path(ROOT, "U39_rds_check.tsv")); if (!is.null(RC)) RC <- RC[!duplicated(paste(RC$job, RC$file), fromLast = TRUE), ]
RCS <- if (!is.null(RC) && nrow(RC)) do.call(rbind, lapply(split(RC, RC$job), function(d) { k <- function(s) sum(d$status == s)
  dp <- unique(unlist(strsplit(d$differing_paths[d$differing_paths != ""], "; "))); md <- suppressWarnings(max(as.numeric(d$max_diff[d$status == "数值或内容不同"])))
  data.frame(job = d$job[1], files = nrow(d), same = k("逐字节相同"), attr = k("只差属性"), diag = k("只差运行诊断"), diff = k("数值或内容不同"), miss = k("缺少"),
             paths = paste(head(dp, 5), collapse = "；"), maxd = if (is.finite(md)) format(md, digits = 3) else "—") })) else NULL
# R 系统库中的推荐包（不在克隆的项目库中）：版本与锁文件是否相同
lk <- paste(readLines("renv_v4.lock", warn = FALSE), collapse = "\n"); blk <- regmatches(lk, gregexpr('"Package": "[^"]+",\\s*"Version": "[^"]+"', lk))[[1]]
LOCK <- setNames(sub('.*"Version": "([^"]+)"', "\\1", blk), sub('"Package": "([^"]+)".*', "\\1", blk))
REC <- c("MASS", "Matrix", "boot", "cluster", "codetools", "foreign", "lattice", "mgcv", "nlme", "nnet", "rpart", "survival")
recv <- vapply(REC, function(p) { f <- file.path(R.home("library"), p, "DESCRIPTION"); if (file.exists(f)) unname(read.dcf(f, "Version")[1, 1]) else NA_character_ }, "")

# ---------- 1. 路径检查 ----------
PATHS <- c(
  "| c0b | c0b-exposure-r3 | `R/UC0b3_exposure.R` | derived_local 顶层 4 个文件（uc0b3_candidate_ids.csv、C0b3_confirm_exposure.parquet、C0b3_confirm_ids.csv、C0b3_confirm_episodes.parquet）；output_safe/C0b_exposure_r3.md | 这 4 个文件与 U6_internal 不链接（在克隆中若是硬链接，写入会改到原项目） | 不需要（只算暴露与协变量） | 原始数据与 N4 的对照表（C:/mover/N1_timing_feasibility/local）只读 |",
  "| r0 | v2-post-review-r1 | `05_main_analysis.R real` | output_safe/05_results.txt、output_safe/tables/05_*.csv（图只在设置 MAKE_FIGURES 时生成，未设置） | U6_internal 不链接；用药缓存 meds_intraop_dose.parquet 已存在，只读复用 | 不需要（R0 早于结局保护） | 原始数据只读 |",
  "| modA | u-real-r1 | `U6_moduleA_assoc.R`（代码 5fcf9e0，同 U8 的真实运行） | derived_local/U6_internal/real_moduleA.rds；output_safe/U6_moduleA_assoc.md | U6_internal 不链接 | 需要（v1.1 代的口令，只在命令进程中设置） | 原始数据只读 |",
  "| u26 | u26-real-r1 | `U14_double_run.ps1 -Plan R\\U26_plan.ps1 -Name U26_real2`（同原运行；两次独立运行，比较后放回） | derived_local/U14_double/U26_real2；output_safe/U26_results.md 与 U9_tables 下的运行记录 | U14_double、U6_internal 不链接 | 需要（v2 代的口令） | 原始数据只读 |",
  "| u24c | u24c-real-r1 | `U14_double_run.ps1 -Plan R\\U24c_plan.ps1 -Name U24c_real -Outputs output_safe\\U24c_results.md` | derived_local/U14_double/U24c_real；output_safe/U24c_results.md 与运行记录 | 同上 | 需要（v2 代） | 原始数据只读 |",
  "| u24b | u24b-real-r1 | `U14_double_run.ps1 -Plan R\\U24b_plan.ps1 -Name U24b_real -Outputs output_safe\\U24b_results.md` | derived_local/U14_double/U24b_real；output_safe/U24b_results.md 与运行记录 | 同上 | 需要（v2 代） | 原始数据只读 |",
  "| r0post | v2-post-review-r1（克隆 __05bcd） | `05b_posthoc.R`、`05c_posthoc2.R`、`05d_posthoc3.R` | output_safe 下这次运行写出的全部文件 | U6_internal 不链接 | 不需要（R0 的事后分析，早于结局保护） | 原始数据只读 |",
  "| modCD | u-real-r1（克隆 __CD） | `U6_moduleC.R`、`U6_moduleD_evalue.R` | derived_local/U6_internal；output_safe/U6_moduleC.md、U6_moduleD_evalue.md | U6_internal 不链接 | 需要（v1.1 代） | 原始数据只读 |",
  "| modBV | u-real-r1（克隆 __BV） | `U6_moduleB_vitaldb.R` | derived_local/U6_internal；output_safe/U6_moduleB_vitaldb.md | U6_internal 不链接 | 需要（v1.1 代） | VitalDB 的本地数据（vitaldb_local）只读 |",
  "| modBM | u-real-r1（克隆 __BM） | `U6_moduleB_mover_spec384.R` | derived_local/U6_internal；output_safe/U6_moduleB_mover_spec384.md | U6_internal 不链接；只读输入 output_safe/tables/R9_null_replicates.csv 复制到克隆（第 3 节） | 需要（v1.1 代） | 原始数据只读 |",
  "| v2HIS | u2-real-r1（克隆 __HIS） | 3 个双次运行：`U12_moduleH.R`、`U12_moduleI.R`、`U13_sensitivity.R`（输出名 V2_moduleH、V2_moduleI、V2_sensitivity，同原运行） | derived_local/U14_double/H_real、I_real、S_real；output_safe/V2_*_results.md | U14_double、U6_internal 不链接 | 需要（v2 代） | 原始数据只读 |",
  "| v2E | u2-real-r1（克隆 __E） | `U14_double_run.ps1 -Plan U15_moduleE_plan.ps1 -Name E_real_U17b`（同 U17b 的运行） | derived_local/U14_double/E_real_U17b；output_safe/U15_moduleE_results.md、_E3.csv、_E3.png | 同上 | 需要（v2 代） | 原始数据只读 |",
  "| u23in | u23-real-r1（克隆 __in） | `U14_double_run.ps1 -Plan R\\U23_plan.ps1 -Name U23_real -Outputs output_safe\\U23_results.md` | derived_local/U14_double/U23_real；output_safe/U23_results.md | 同上；只读输入 output_safe/tables/R8_estimates.csv 复制到克隆 | 需要（v2 代） | 原始数据只读 |",
  "| u24in | u24-real-r1（克隆 __in） | `U14_double_run.ps1 -Plan R\\U24_plan.ps1 -Name U24_real -Outputs output_safe\\U24_results.md` | derived_local/U14_double/U24_real；output_safe/U24_results.md | 同上；只读输入 R8_estimates.csv 与 output_safe/U6_moduleD_evalue.md 复制到克隆 | 需要（v2 代） | 原始数据只读 |",
  "| t8a | 提交 1938a87（T8a 没有 tag；克隆 __T8a） | `bash U9b_run.sh` 依次运行 8 个 U9b_T8a 脚本（抽取、队列、模块 A、VitalDB、4 个报告） | derived_local 与 vitaldb_local 下的 U9b_* 队列与全库结果；output_safe/U9b_T8a_cohort.md、_measurement.md、_T1.md、_T2.md | derived_local 与 vitaldb_local 下 U9b_ 开头的 10 项与 U6_internal 不链接；只读输入：3 个 U9 表复制到克隆 | 不需要（U9b_run.sh 运行时去掉口令变量） | 原始流程表只读 |",
  "| modF | u2-sim-r1（克隆 __F） | `U16_pilot_plan.ps1` 情形 6（P1 M5）与情形 34（P4 M1），各 1,000 次 | output_safe/U9_tables/U13F_parts；U14F_truth（derived_local 与 vitaldb_local 两处） | U14F_truth（两处）、U6_internal 不链接 | 不需要（模拟） | 只读 |",
  "| u27 | u27-power-r2 | `R/U27r2_run.R full 100 1`、`full2 100 1 S01`、`R/U27r2_report.R` | derived_local/u27r2_full、u27r2_full2；output_safe/U27_power_v2_r2.md | 这两个文件夹与 U6_internal 不链接 | 不需要（功效模拟） | 只读 |")

# ---------- 2. 各任务的说明（数值不同或重试过的项） ----------
# T8a 的 4 个报告：原项目中的文件是否就是当时提交说明中记录 MD5 的那一份（提交 2fd0ab5、82ee6db、453b573、cfab924）
T8A_MD5 <- c(cohort = "fab8d2bfae56d4c0b2b8324bc0afb3cc", measurement = "4d8b1d77e1abe047daf00d3524dad4a3", T1 = "85b81c49b0bab6a9c022193035d5ea16", T2 = "5fe9c9165f852535677a897174d962ae")
T8A_CHECK <- paste(sprintf("%s %s", names(T8A_MD5), ifelse(vapply(names(T8A_MD5), function(k) identical(md5(file.path("output_safe", paste0("U9b_T8a_", k, ".md"))), T8A_MD5[[k]]), TRUE), "相同", "不同")), collapse = "、")
NOTE <- c(
  "- 复现的起点与 U38b 相同：从中间数据（derived_local）开始重跑分析代码，不从原始流程表重建整条流程（T8a 除外：T8a 本身就从原始流程表抽取）。c0b 的血压读数来自 C0b r1、r2 已抽取的 uc0b_bp_parts 与 uc0b2_bp_parts（r3 的代码本来就不重新抽取）。",
  "- 双次运行驱动的任务（u26、u24c、u24b、v2HIS、v2E、u23in、u24in）：克隆中同样做两次独立运行并比较，表中比较的是克隆的第 1 次运行与原项目的第 1 次运行。",
  "- modA：内部结果文件（real_moduleA.rds）去掉重试记录后 identical() 为 TRUE；报告 U6_moduleA_assoc.md 计为「不同」，是因为报告中记有本机 R 随机错误的重试次数（原运行 2 次，复跑 1 次）与生成时间，估计值逐字相同。",
  "- r0：R0 的 4 个主要输出另与 `R0_output_manifest.md` 核对，原项目的这 4 个文件就是 R0 的原始输出（见结果一栏）。",
  "- modCD：U6_moduleC.md 计为「不同」（数字个数不同），原因是原项目的这份报告在 2026-10-11 整理时做了小格子的二次隐藏：MOVER 有 3 个器官组的事件数 <11，为避免由总数减去已显示的格子推算出这 3 格之和，又隐藏了 1 个格子，并加了一条注释（只改报告，不改结果）。克隆是直接运行脚本的输出，没有这一步；除这一格与这条注释外，其余各行逐字相同。克隆中的这份文件只留在本机克隆中，不复制、不外传。U6_moduleD_evalue.md 与内部结果相同或只差生成时间。",
  "- r0post 第 1 次运行、modBV 第 1 次运行崩溃（本机 R 的随机错误：前者在 05d 中途无报错退出，后者为「cannot change value of locked binding」），第 2 次运行完成；比较只认完成的那次运行写出的文件。",
  "- modBM：第 1、2 次运行在零分布 1600 / 2000 与 600 / 2000 处无报错退出（本机 R 的随机错误）；第 3 次运行算到 1900 / 2000 时，因 Claude Code 会话结束被终止（不是 R 报错）。该脚本没有断点，第三轮在同一克隆中从头重新运行（PHASE=resume，尝试次数接着编号为第 4 次起）；用时一栏含前 3 次的约 96 分钟（第 3 次被终止的确切时刻未记录，按最后一条进度记录计）。第 4 次运行完成：内部结果（real_moduleB_mover_spec384.rds）去掉重试记录后 identical() 为 TRUE；报告 U6_moduleB_mover_spec384.md 计为「不同」，原因有二，都不涉及估计值：（1）原项目的报告在 2026-10-11 整理时加了一段更正（脚本中与 R9 存档的核对有作用域错误，当时实际上没有比较；之后用独立核对脚本确认逐次一致），克隆是直接运行脚本的输出，没有这段；（2）报告中记有本机 R 随机错误的重试次数（原运行 0 次，复跑 1 次）与生成时间。结果表逐字相同。",
  "- r0post、modCD、modBV 的比较是在第三轮补做的（PHASE=compare）：第二轮这 3 个任务都已运行完成、主项目文件运行前后相同，但比较脚本有语法错误没有执行。补做的比较同样只认运行开始标记之后写出的文件；用时一栏按第二轮控制台记录。",
  "- v2HIS、u24in：各有 1 个内部结果文件（moduleI_results.rds、U24_results.rds）的 MD5 与原项目不同；第 3 节逐个数值比较全部一致（最大差 0），差别只在 .rds 的属性上。报告只差生成时间。u23in：PASS。",
  "- v2E：第三个克隆（复制 v1.1 模块 A 的内部结果作只读输入，第 5 节）完成：26 个文件中 24 个逐字节相同（其中 23 个内部结果 .rds，第 4 节），报告只差生成时间；不同的 1 个是 E3 图的 PNG（字节不同；图所依据的 E3 表与内部结果逐个数值一致，第 3 节）。前两个克隆失败的原因见第 8 节。",
  sprintf("- t8a：PASS。MOVER 与 VitalDB 的全库队列及全库模块 A 结果（4 个文件）逐字节相同，4 个报告只差生成时间。原项目中这 4 个报告与当时提交说明中记录的 MD5：%s。用时一栏含任务层面的 4 次运行（第 8 节）。", T8A_CHECK),
  "- modF：259 个文件中 258 个逐字节相同。不同的 1 个是情形 6 第 381–400 次重复的分块（S06_0381-0400.rds）：第 381 次重复的样条对比，原运行中因本机 R 的运行错误三次都失败、按预设记为「运行错误」（reason_sp = error，样条结果为空），复跑中这次拟合成功（none）；同一次重复的线性部分两边都正常，其余 19 次重复逐元素相同（第 4 节）。模块 F 的汇总把运行错误单独计数（失败原因 none / v11 / stab / error），所以这一格的差别来自本机 R 的随机错误，不是代码或数据的差别。",
  "- u27：报告 U27_power_v2_r2.md 计为「不同」（4 个数字不同），这 4 个数字都是用时（模拟计算的分钟数、驱动的用时）；功效结果各表逐字相同，报告中自带的复现核对（S01 的 1,000 次重复重做一遍）同样为「完全相同」。140 个分块结果文件中不同的元素只有运行日期（date）与用时（sec）（第 4 节）。所用克隆的程序库有 2 个包的版本与锁文件不同（第 6 节、第 8 节）。")
LIBNOTE <- "u27 的结果所用的克隆（u27-power-r2，之后改名为 u27-power-r2_fail_lib）：125 个包版本相同，arrow 与 xfun 不同（装的是 26.0.0、0.62，锁文件为 25.0.1、0.61）——该克隆的 renv::restore 没有从本机缓存链接这两个包（缓存中有锁文件的版本），而是联网下载并装了较新的二进制包（renv 自动「修复依赖树」）。结果只差用时，这两个包的版本没有影响结果。禁止联网下载后重建的克隆程序包被 renv 回滚（第 8 节）。其余各克隆都从本机缓存链接，没有下载（各克隆的 renv 日志中都没有下载记录）。主项目的程序库不受影响（arrow 25.0.1、xfun 0.61）。表中 u2-real-r1__E、1938a87__T8a 两行是最后一个（完成的）克隆。"
PDFNOTE <- if (!is.null(PM) && nrow(PM)) sprintf("%d 个 PDF 去掉这些元数据后仍不同（每个文件 %s–%s 字节；大小相同或只差 1 字节）。没有安装工具进一步解析 PDF 的压缩内容流，所以不能判断剩下的差别是什么。U38b 中同一批图的 PNG 与 TIFF 逐字节相同。",
  sum(PM$same_after_meta != "TRUE"), min(as.integer(PM$bytes_still_different)), max(as.integer(PM$bytes_still_different))) else ""
PROC3 <- c(
  "- 2026-10-28 13:13 左右 Claude Code 会话再次结束：外层串联命令被终止，正在运行的驱动（u23in、u24in）继续完成，T8a、modF、u27 没有启动。此后剩下的任务改由收尾脚本 `R/U39_finish.sh` 至 `R/U39_finish6.sh` 在独立的隐藏进程中依次运行（每个等前一个结束，一次只有一个 R 进程），会话结束不影响。",
  "- 一度修改了正在被运行中的驱动读取的 `R/U39_repro.sh`（为重跑加一个参数），随即意识到 bash 边运行边读取脚本文件，立即恢复原样（与已提交版本相同，git diff 为空），没有影响运行；之后的重跑一律用改名与包装函数，不改驱动。",
  "- v2E（模块 E）失败原因更正：起初以为是会话结束造成的（第一个克隆在 13:12 起各段因控制台失效失败）；实际上汇总步骤读取 v1.1 模块 A 的内部结果 derived_local/U6_internal/real_moduleA.rds，U6_internal 是各模块的输出目录、按规则不链接，克隆中没有这个文件，所以第一个克隆从 12:57 起汇总一直失败，第二个克隆（14:12）同样失败，驱动都记为「未能完成（环境）」，实为缺少输入。第三个克隆把该文件作为只读输入复制后完成。失败的两个克隆改名为 u2-real-r1__E_fail_session、u2-real-r1__E_fail_input 保留。",
  "- T8a：第一个克隆（15:03）中第 3 个脚本 U9b_T8a_mover_moduleA.R 需要 output_safe/tables/U1_map_percentiles.csv（不在 git 中），缺少而失败（克隆改名为 1938a87__T8a_fail_input 保留）。随后静态检查了 T8a、modF、u27 各脚本读取的文件，只缺这一个。新克隆复制该文件后，模块 A 一步先因本机 R 的随机错误三次失败（每次失败处不同；该脚本按分块存盘，进度保留）；在同一克隆中接着运行（PHASE=resume）的第 2、3 次又都失败：某次崩溃时正在写的分块 38.rds 损坏（读取时报「ReadItem: unknown type 0」）。逐个试读 256 个分块，只有这一个读不出，改名为 38.rds.corrupt（保留）后，第 4 次接着运行完成，PASS。从原项目经硬链接读取的 U5_moduleA_mover.rds 试读正常。第 4 次是去掉损坏文件之后的一次，不是同样条件下的第 4 次重试。",
  "- u27：第一个克隆的程序库与锁文件有 2 个包不同（第 6 节）。按锁文件重跑：新克隆把 renv 的软件源指向一个不存在的本地路径（禁止联网下载），renv 报告一个不存在的包「Matrix.1」无法安装（原因未查明），随后回滚了全部已链接的 126 个包，克隆中没有程序包，3 次运行都在加载程序包时失败。没有再尝试别的办法；结果表采用第一个克隆的结果，并在这里与第 6 节说明。两个克隆都保留。",
  "- 逐元素比较脚本 `R/U39_check_rds.R` 第一版少一个右括号，收尾之四中的 3 次比较没有执行；改正后由收尾之六补做。u27 的分块结果记有运行日期（date），第一次比较时没有算作运行诊断，补上后重新比较（第 4 节取最后一次）。")

# ---------- 3. 只读输入的出处 ----------
mf <- grep("^\\| output_safe/", readLines("R0_output_manifest.md", encoding = "UTF-8", warn = FALSE), value = TRUE)
mp <- trimws(sapply(strsplit(mf, "\\|"), `[`, 2)); mh <- trimws(sapply(strsplit(mf, "\\|"), `[`, 4))
META <- "^(生成时间|Generated|生成：|Run at|Time:|运行时间|# .*生成时间)|[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}"
prov <- function(job, p, h) {
  if (p %in% mp) return(sprintf("与 R0_output_manifest.md 记录的 MD5 %s", if (h == mh[match(p, mp)]) "相同（是 R0 的原始输出）" else "不同"))
  if (p == "output_safe/U6_moduleD_evalue.md") { r <- file.path(ROOT, "u-real-r1__CD", p); if (!file.exists(r)) return("modCD 的克隆中没有这份文件")
    if (md5(r) == h) return("与 modCD 在克隆中重新生成的文件逐字节相同")
    x <- readLines(file.path(".", p), warn = FALSE); y <- readLines(r, warn = FALSE)
    return(if (identical(x[!grepl(META, x)], y[!grepl(META, y)])) "与 modCD 在克隆中重新生成的文件只差生成时间" else "与 modCD 在克隆中重新生成的文件不同") }
  if (p == "derived_local/U6_internal/real_moduleA.rds") return("v1.1 模块 A 的原始内部结果；modA 在克隆中重新生成的结果去掉重试记录后与之 identical()（第 2 节）")
  if (p == "output_safe/tables/U1_map_percentiles.csv") return("U1_feasibility.R 的输出（不在 git、不在 R0_output_manifest.md 中）；只记 MD5")
  "该提交中没有这份文件；只记 MD5（出处为原项目中 U9 的运行输出）" }
INT <- if (!is.null(IN) && nrow(IN)) data.frame(job = IN$job, path = IN$path, md5 = IN$md5, prov = mapply(prov, IN$job, IN$path, IN$md5)) else NULL

# ---------- 4. 没有做的项（运行失败的自动列出） ----------
bad <- if (!is.null(J)) J[!grepl("^(PASS|有不同)", J$status), ] else NULL
miss <- setdiff(ORD, J$job)
L <- c("# U39：补跑复现（接 U38b；2026-10-27 至 2026-10-28）", "",
  "做法与 U38 第 2 步相同：从 bundle（mover_gi_project_20261027_1446.bundle）克隆到 `C:/mover/repro_20261027/<tag>[后缀]`，每个任务一个克隆，在克隆中 checkout；主项目工作区不 checkout 任何 tag。",
  "输入（derived_local、vitaldb_local）用目录联接与硬链接只读使用；各任务的输出不链接、在克隆中重新生成（`R/U39_link_inputs2.ps1`：不链接的项在两处都适用）。程序包按 renv_v4.lock（第 4 节核对）。一次只跑一个 R 进程。",
  "每个任务运行前后各算一次主项目中被比较的路径的 MD5 清单，必须相同（全部任务都相同；不同时驱动会停止）。比较只认这次运行写出的文件（有些结果文件在该 tag 中已提交）；derived_local 只比哈希；output_safe 的报告另看是否只差生成时间。",
  "真实结局的口令只在调用驱动（或收尾脚本）的那一条命令中设置，没有写进任何文件。脚本：`R/U39_repro.sh`、`R/U39_link_inputs2.ps1`、`R/U39_compare.R`、`R/U39_lib_check.R`、`R/U39_pdf_meta.R`、`R/U39_check_rds.R`、收尾脚本 `R/U39_finish.sh` 至 `R/U39_finish5.sh`（在独立进程中依次运行，会话结束不影响）、本报告 `R/U39_report.R`。", "",
  "## 1. 路径检查（口令、输出目录、是否会写到克隆之外）", "",
  "| 任务 | tag | 运行的命令 | 输出 | 链接 | 口令 | 克隆之外 |", "|---|---|---|---|---|---|---|", PATHS, "",
  "**不运行：** `R14_clean_rerun.ps1`（R0 的干净重跑脚本）——工作目录写死为原项目（`Set-Location C:\\mover\\mover_gi_project`），而且会删除 derived_local 中的中间结果，路径检查不通过。R0 主分析改为在克隆中直接运行 `05_main_analysis.R real`。", "",
  "## 2. 结果", "",
  "| 任务 | tag | 比较的路径 | 文件 | 逐字节相同 | 只差元数据 | 不同 | 缺少 | 用时（分钟） | 结果 |", "|---|---|---|---|---|---|---|---|---|---|", row(J), "",
  "说明：", "", NOTE, "",
  "## 3. 双次运行任务的跨项目核对（`U14_compare_runs.R`：原项目的第 1 次运行对克隆的第 1 次运行）", "",
  "MD5 比较时，.rds 中的属性（例如重试记录）不同也算不同；这里用项目自带的双次运行比较器逐个数值比较（|差| ≤ 1e-12；字符、名称完全相同；不比较属性），只输出是否一致与最大差。", "",
  "| 任务 | 运行名 | 结果 |", "|---|---|---|", row(XC), "",
  "v2E 的「不一致」只来自 E3 图的 PNG（比较器对 .png 按字节比较）；其余 25 个文件（内部结果、各段自助法结果、报告与 E3 表）一致，最大差 0。", "",
  "## 4. 哈希不同的 .rds 逐元素比较（`R/U39_check_rds.R`）", "",
  "只输出不同元素的路径（名称）与数值的最大差，不输出数值本身。「只差运行诊断」= 不同的元素全部是用时、重试一类的运行记录。", "",
  "| 任务 | 文件数 | 逐字节相同 | 只差属性 | 只差运行诊断 | 数值或内容不同 | 缺少 | 不同的元素（举例） | 数值最大差 |", "|---|---|---|---|---|---|---|---|---|", row(RCS), "",
  "## 5. 只读输入的出处（复制到克隆、不链接）", "",
  "| 任务 | 文件 | MD5 | 出处核对 |", "|---|---|---|---|", row(INT), "",
  "## 6. 程序库核对（逐个核对克隆项目库中每个包的版本与 renv_v4.lock；同一克隆名取最后一次核对）", "",
  "| 克隆 | 锁文件中的包 | 版本相同 | 版本不同 | 缺少 |", "|---|---|---|---|---|", row(LB), "",
  sprintf("「缺少」的 12 个是 R 自带的推荐包（%s），装在 R 的系统库中，不在项目库里；系统库中的版本与锁文件%s。", paste(REC, collapse = "、"),
          if (all(!is.na(recv) & recv == LOCK[REC])) "全部相同" else paste0("有不同：", paste(REC[is.na(recv) | recv != LOCK[REC]], collapse = "、"))), LIBNOTE, "",
  "## 7. v8c 图的 PDF：去掉元数据后比较（第 3 步）", "",
  "只用 R 的基础函数（`R/U39_pdf_meta.R`，没有安装任何工具）：两边逐字节读入，把 /CreationDate、/ModDate、字体子集前缀（6 个大写字母加「+」）以及随之移动的交叉引用偏移换成固定占位后再比较。复跑的 PDF 来自 U38b 的 ms-draft-v8c-pre 克隆。", "",
  "| 文件 | 原文件大小 | 复跑大小 | 逐字节相同 | 去掉元数据后相同 | 仍不同的字节数 |", "|---|---|---|---|---|---|", row(PM), "", PDFNOTE, "",
  "## 8. 过程记录（出错与更正；按时间）", "",
  "没有完成的各次尝试（U39_jobs.tsv 中文件计数为空的行，按时间顺序；原因见下方各条）：", "",
  "| 任务 | tag | 记录 |", "|---|---|---|", row(FAILS), "",
  "- u26、u24c 的第一次调用设置了错误一代的口令（这两个 tag 用 v2 代的结局保护）。运行前发现：先用空的占位目录让驱动跳过，删除占位目录后用正确的口令重跑，两项都 PASS。",
  "- 驱动的路径检查把单独的 `output_safe`（整个文件夹）误判为不合格，r0post、modCD、modBV 在克隆前就被拒绝（结果表中的旧行「未运行」）；改正匹配规则后重跑。",
  "- u23（第二轮，克隆 u23-real-r1）失败：需要的 output_safe/tables/R8_estimates.csv 不在 git 中，克隆里没有。驱动当时记为「未能完成（环境）」，实际原因是缺少输入。改为把这类汇总结果文件作为只读输入复制到克隆（INPUTS，记 MD5，第 3 节），以 u23in 重跑；u24 同理改为 u24in。u23-real-r1 克隆保留作记录，不计入结果表。",
  "- `R/U39_link_inputs2.ps1` 没有 UTF-8 BOM，Windows PowerShell 5.1 按 GBK 读取，中文字符串解析失败，第二轮第二批 8 个任务都在链接这一步失败（结果表中的旧行「链接失败」）；这 8 个克隆尚未建任何链接，已用安全拆除脚本删除；加 BOM 后重跑。",
  "- 比较脚本 `R/U39_compare.R` 的一处注释放在了代码中间，吞掉了同一行后面的代码，脚本无法解析：r0post、modCD、modBV 运行完成后没有比较结果。改正后在第三轮补做比较（PHASE=compare）。",
  "- 2026-10-27 深夜 Claude Code 会话结束，后台任务被终止（当时 modBM 第 3 次运行在 1900 / 2000）。第三轮从 modBM 接着做（见第 2 节说明）。", PROC3, "",
  "## 9. 没有做的项", "",
  "- `R14_clean_rerun.ps1`：路径检查不通过（见第 1 节）。",
  "- 模块 F：按 U39 指令只做 2 个情形（6、34），不做全部 64 个情形。",
  "- 按 U38 待决定的 Claude 决定，第 15 项（公开仓库保留 `U38c_run_example.R`）在下次同步时生效、第 5 项（存档 A8.6 标题）在最终组装时改，都不在本次做。",
  if (!is.null(bad) && nrow(bad)) sprintf("- %s（%s）：%s", bad$job, bad$tag, bad$status),
  if (length(miss)) sprintf("- %s：没有结果行（未运行）", miss))
out <- file.path(ROOT, "U39_repro_report.md")
writeLines(L, out, useBytes = TRUE)
if (Sys.getenv("U39_DRY") != "1" && !file.copy(out, "output_safe/U39_repro_report.md", overwrite = FALSE)) stop("output_safe/U39_repro_report.md 已存在：不覆盖")   # U39_DRY=1：只写复跑文件夹中的一份，先检查
cat(sprintf("U39 report: %d jobs, PASS %d, differing %d, not completed %d, missing %d\n", nrow(J), sum(grepl("^PASS", J$status)), sum(grepl("^有不同", J$status)), if (is.null(bad)) 0L else nrow(bad), length(miss)))
