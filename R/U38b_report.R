# ============================================================
# U38b（第 2 步）：复跑报告 → C:/mover/repro_20261027/U38b_repro_report.md，副本 → output_safe/U38b_repro_report.md（新文件）
#   汇总：U32 复跑包（v3-real-r1、u29d-r1、u30-r1、u31f-r1、u32-r1；reproduce_result.md）与 R/U38b_repro_more.sh 的各任务（U38b_jobs.tsv）；
#   列出没有做的项与原因。只汇总计数，不显示任何文件内容。运行：Rscript --vanilla R/U38b_report.R <U32 复跑文件夹> <U32 复跑用时（分钟）>
# ============================================================
a <- commandArgs(TRUE); pk <- a[1]; pkmin <- a[2]; ROOT <- "C:/mover/repro_20261027"
rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
R32 <- rd(file.path(pk, "reproduce_result.md")); st32 <- rd(file.path(pk, "reproduce_status.txt"))
rows32 <- grep("^\\| (v3-real-r1|u29d-r1|u30-r1|u31f-r1|u32-r1) \\|", R32, value = TRUE)
J <- if (file.exists(file.path(ROOT, "U38b_jobs.tsv"))) read.delim(file.path(ROOT, "U38b_jobs.tsv"), sep = "\t", stringsAsFactors = FALSE, colClasses = "character") else NULL
NOT <- c("| c0b-exposure-r3（人群 C 的暴露，流程表全库扫描） | 未做：夜间的时间用完（U35 第一次运行被中断后从头重跑），按指令「时间不够就停在当前项」先做第 3–5 步 |",
         "| u26-real-r1、u24c-real-r1（发现队列的参照值，R0 的真实结局） | 未做：同上；这两个 tag 的运行方式（口令与输出目录）还需要先逐一做路径检查 |",
         "| Table 2 | 不需要复跑：数字写在正文中，不由脚本生成；由 R/U38_number_check.R 与结果文件逐个核对（V8c 466 / 466），核对所读的结果文件来自 v3-real-r1（上表已复现） |",
         "| Table 1 的生成（v8c） | 未单独复跑：Table 1 v8c 只由 tables_v8 改行名与脚注（R/U38_table1.R），计数来自 U25b 的生成，属于上游 |",
         "| 第二层中除 u31f-r1（已在 U32 复跑包中复现）以外的全部：R0 主分析与 05b–05d（v2-post-review-r1）、v1.1 模块 A–D 与 v2.0 模块 E、H、I、§2.6 的真实运行、u23-real-r1、u24-real-r1、u24b-real-r1、u27-power-r2、T8a 全库测量（U9b）、模块 F 抽样 | 未做：时间不够（指令：先做完第一层再做第二层） |")
L <- c("# U38b：从干净克隆复现已报告的结果（2026-10-27）", "",
  "做法：从最新的 bundle（mover_gi_project_20261027_0308.bundle）克隆到 `C:/mover/repro_20261027/` 下的新文件夹，在克隆中 checkout 各 tag；主项目工作区不 checkout 任何 tag。",
  "输入（derived_local、vitaldb_local）用目录联接与硬链接只读使用，各分析的输出目录不链接、在克隆中重新生成；原始数据（DATA_DIR、VITALDB_DIR）原地只读。",
  "运行前确认 config.R 的输出路径（OUT_DIR、LOCAL_DIR）是相对路径；U38b 的每个任务另在运行前后各算一次主项目对应输出目录的 MD5 清单，必须相同。",
  "程序包按 renv_v4.lock（U25d 生成；与各 tag 当时的 renv.lock 相比只多 9 个包，原有 130 个包版本相同）。一次只跑一个 R 进程；每项只跑一遍；比较只算哈希（derived_local），output_safe 的报告另看是否只差生成时间。", "",
  "## 1. U32 复跑包（v3-real-r1、u29d-r1、u30-r1、u31f-r1、u32-r1；同一个克隆中依次 checkout）", "",
  sprintf("复跑文件夹：`%s`；用时约 %s 分钟。", pk, pkmin), "", "| 分析（tag） | 原项目的结果文件 | 逐字节相同 | FAIL | 只在复跑中 |", "|---|---|---|---|---|", rows32, "",
  grep("^\\*\\*结论", R32, value = TRUE), "", "各任务的尝试次数：", "", paste0("- ", st32), "",
  "**前两次尝试（记录）：** 第 1 次在恢复程序包时遇到本机 R 的随机环境错误（locked binding），复跑包不重试这一步；第 2 次我把真实结局的口令写错（应为 YES_AFTER_OSF_V3），登记分析的任务都被代码中的口令检查拦下、没有读取结局。两次的复跑文件夹都用复跑包的安全拆除脚本删除（先拆链接，再删文件夹），主项目没有改动。第 3 次为正式结果。", "",
  "## 2. 其他 tag（各用一个独立的克隆；R/U38b_repro_more.sh）", "",
  "| 任务 | tag | 比较的目录 | 文件 | 逐字节相同 | 只差元数据 | 不同 | 原项目中没有 | 用时（分钟） | 结果 |", "|---|---|---|---|---|---|---|---|---|---|",
  if (!is.null(J) && nrow(J)) sprintf("| %s |", apply(J, 1, paste, collapse = " | ")) else "| — | — | — | — | — | — | — | — | — | 未运行 |", "",
  "说明：",
  "",
  "- 输出目录为 output_safe 的任务（u29b、u29c）只比较克隆中这次运行新写出的文件；「只差元数据」指去掉生成时间一类的行之后逐行相同。",
  "- u29b、u29c 的第一轮因为我的脚本先 checkout 再恢复程序包（这两个 tag 早于 renv_v4.lock）而 3 次都因缺少程序包失败，不属于环境的随机错误；改为先恢复、后 checkout（同 U32 复跑包）后在新克隆中重跑。第一轮的记录在 `C:/mover/repro_20261027/U38b_jobs_first_pass.tsv`。",
  "- u35 的第一次运行在 04:19 因 Claude Code 会话结束被中断（R 进程随之停止，未写回原项目：输出目录不是链接）；该克隆用 `-Remove` 拆除后，在新克隆中从头重跑，表中为重跑的结果。表中只比较输出目录顶层的 4 个汇总文件；另对子目录中的逐块文件做了哈希比较：克隆 532 个、原项目 532 个，532 个逐字节相同，不同 0、只在一边 0（第一次因本机 R 的随机错误 segfault，重试后完成）。",
  "- figs（v8c 的 8 张图）：PNG 与 TIFF 共 16 个文件逐字节相同；8 个 PDF 不同（各相差数百字节，文件大小相同或只差 1 字节）。推测是 cairo 写入 PDF 的生成时间与字体子集名称；本机没有 strings 一类工具，未能逐项证实，所以如实列为「不同」。", "",
  "## 3. 没有做的项", "", "| 项 | 原因 |", "|---|---|", NOT, "",
  "复跑文件夹保留在 `C:/mover/repro_20261027/` 备查；删除时请用 `R/U38b_link_inputs.ps1 -Remove`（先拆链接再删文件夹），不要直接删除。")
writeLines(L, file.path(ROOT, "U38b_repro_report.md"), useBytes = TRUE)
file.copy(file.path(ROOT, "U38b_repro_report.md"), file.path("output_safe", "U38b_repro_report.md"), overwrite = FALSE)
cat("U38b report written\n")
