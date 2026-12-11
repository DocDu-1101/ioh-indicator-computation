# ============================================================
# U44b 汇总（指令第 3 节第 3、4 条，第 4 节第 13 项）：比较两次独立运行，写正式文件
#   比较：output_safe/U44_runs/run1、run2 的 hashes.txt（遮挡表与结果文件的 SHA-256）整个文件相同；U44_results.md 与精确数版从第二行起逐字节相同（第一行只写运行标记）
#   不一致（停止条件）：只写 output_safe/U44_runs/U44_runs_compare.md，不写正式文件，退出码 3
#   一致：output_safe/U44_results.md（计数 1–10 显示为 <11）、manuscript/_supp_parts/U44_results_exact.md = 第一次运行的正文 + 第 13 节「运行记录」+ 两次运行的比较
#   运行记录取自各运行的 resources.csv 与 output_safe/U44_runs/logs/attempts.csv（R/U44_run.sh 写）；用时随机器状态变化，不参与比较
#   用法：Rscript --vanilla R/U44_finalize.R [根目录]（默认项目文件夹；冒烟测试用一个临时根目录）
# ============================================================
suppressPackageStartupMessages(library(data.table))
BASE <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else "."
O <- file.path(BASE, "output_safe", "U44_runs"); E <- file.path(BASE, "manuscript", "_supp_parts", "U44_runs")
body <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)[-1]
md5 <- function(f) unname(tools::md5sum(f))
same <- c(report = identical(body(file.path(O, "run1", "U44_results.md")), body(file.path(O, "run2", "U44_results.md"))),
          exact = identical(body(file.path(E, "run1", "U44_results_exact.md")), body(file.path(E, "run2", "U44_results_exact.md"))),
          hashes = md5(file.path(O, "run1", "hashes.txt")) == md5(file.path(O, "run2", "hashes.txt")))
yn <- function(b) if (isTRUE(b)) "是" else "**否**"
H1 <- readLines(file.path(O, "run1", "hashes.txt"), encoding = "UTF-8"); H2 <- readLines(file.path(O, "run2", "hashes.txt"), encoding = "UTF-8")
cmp <- c("# U44 两次独立运行的比较", "",
  sprintf("- 遮挡表与结果文件的 SHA-256（`hashes.txt`，%d 个文件）全部相同：%s", length(H1), yn(same[["hashes"]])),
  sprintf("- `U44_results.md` 从第二行起逐字节相同：%s；精确数版从第二行起逐字节相同：%s", yn(same[["report"]]), yn(same[["exact"]])))
if (!all(same)) { d <- setdiff(union(H1, H2), intersect(H1, H2)); files <- unique(sub("^[0-9a-f]{64}  ([^ ]+)  .*$", "\\1", d))
  writeLines(c(cmp, "", "**两次运行不一致：按方案第 8 节停下，不写正式文件，不报告任何结果。**", if (length(files)) c("", "SHA-256 不同的文件：", sprintf("- `%s`", files))),
             file.path(O, "U44_runs_compare.md"), useBytes = TRUE)
  cat("U44 finalize: runs differ\n"); quit(save = "no", status = 3L) }
writeLines(cmp, file.path(O, "U44_runs_compare.md"), useBytes = TRUE)
RS <- lapply(c("run1", "run2"), function(r) fread(file.path(O, r, "resources.csv"), encoding = "UTF-8"))
AT <- fread(file.path(O, "logs", "attempts.csv"), colClasses = "character", encoding = "UTF-8")[run %in% c("run1", "run2")]   # 开发集核对的两次记录（都是第 1 次尝试）不进正式运行的记录
AT <- merge(AT[event == "start", .(run, attempt, start = time)], AT[event == "end", .(run, attempt, end = time, exit, new_ck = new_checkpoints)], by = c("run", "attempt"), all = TRUE)
AT[, min := round(as.numeric(difftime(as.POSIXct(end), as.POSIXct(start), units = "mins")))]; setorder(AT, run, attempt)
rec <- function() { s1 <- RS[[1]]; s2 <- RS[[2]][match(s1$step, step)]
  c("## 13. 运行记录", "", "两个独立运行（`R/U44_run.sh formal`）：第 1 次运行开始；第 1 次读完病例池之后再启动第 2 次；每个运行单进程、每批 50 例，断点续跑时恢复与最后一个完成的批一起保存的随机数状态。用时随机器状态变化，不参与两次运行的比较。", "",
    "**每次尝试**（退出码 0 = 完成；其他非零退出码为本机 R 的随机错误，从断点续跑；新增断点 = 这次尝试新写的断点文件数）：", "",
    "| 运行 | 尝试 | 开始 | 结束 | 用时，分钟 | 退出码 | 新增断点 |", "|---|---|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s | %s | %s |", AT$run, AT$attempt, AT$start, AT$end, ifelse(is.na(AT$min), "—", AT$min), AT$exit, AT$new_ck), "",
    sprintf("- 重试与续跑：第 1 次运行 %d 次尝试，第 2 次运行 %d 次尝试；失败的尝试 %d 次（原因见各次日志 `output_safe/U44_runs/logs/`）。", AT[run == "run1", .N], AT[run == "run2", .N], AT[exit != "0" & !is.na(exit), .N]), "",
    "**各步用时与峰值内存**（最后一次尝试中记录的步骤；断点续跑时，已完成的步骤只计读回的时间；峰值为 R 的 gc 最大使用量）：", "",
    "| 步骤 | 第一次运行：用时，分钟 | 峰值，MB | 第二次运行：用时，分钟 | 峰值，MB |", "|---|---|---|---|---|",
    sprintf("| %s | %.1f | %.0f | %s | %s |", s1$step, s1$sec / 60, s1$peak_mb, ifelse(is.na(s2$sec), "—", sprintf("%.1f", s2$sec / 60)), ifelse(is.na(s2$peak_mb), "—", sprintf("%.0f", s2$peak_mb))), "",
    "## 14. 两次独立运行的比较", "", cmp[-(1:2)], "- 遮挡表与结果文件的 SHA-256（`derived_local/U44/<运行>/<队列>/csv/`，不进 git）：", "", "```", H1, "```") }
b1 <- readLines(file.path(O, "run1", "U44_results.md"), encoding = "UTF-8")[-(1:2)]; e1 <- readLines(file.path(E, "run1", "U44_results_exact.md"), encoding = "UTF-8")[-(1:2)]
writeLines(c("# U44 记录遮挡压力测试：结果（output_safe 版：计数 1–10 显示为 <11）", "", b1, rec()), file.path(BASE, "output_safe", "U44_results.md"), useBytes = TRUE)
writeLines(c("**U44 masking stress test: results (exact counts).**", "", e1, rec()), file.path(BASE, "manuscript", "_supp_parts", "U44_results_exact.md"), useBytes = TRUE)
cat(sprintf("U44 finalize: runs identical (hashes %d files, report, exact); wrote output_safe/U44_results.md\n", length(H1)))
