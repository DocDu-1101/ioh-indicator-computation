# ============================================================
# F19 B 部分收尾（补充 19 第 5 节第 1、3 条；方案 protocol/F19_plan.md §3 B4）：作者运行 R/F19_run_real.sh 之后由 Claude Code 运行。不读任何数据，不在真实模式下运行
#   只读 derived_local/F19/run1、run2 中 R/F19_spline_ci.R 写出的汇总文件与日志、derived_local/F19/rand_errors.txt，以及 A 部分已存的汇总 CSV（不重算）
#   1. 两次运行的输出比较 SHA-256：F19_B_guard.txt、F19_B_results_exact.md、F19_B_results_masked.md 的第一行只写运行标记，比较第 2 行起；F19_B_results.csv 整个文件比较
#   2. 日志只报告元数据：文件名、建立与修改时间、大小，以及是否含「完成」「门控拦截」「守卫不符」几句固定的程序信息；rand_errors.txt 按 R/F19_run_real.sh 写入的格式拆成时间、运行、尝试、返回码
#   3. 照报告第一部分核对（Claude，2026-12-08）第 3 节最后一条：列出 A 部分汇总 CSV（manuscript/_supp_parts/F19_runs/A_run<k>/F19_A2_<队列>.csv）中 A2 的 net_diff、net_lo、net_hi，照存储的文字原样，不重算
#   4. 全部相同时才复制正式文件：output_safe/F19/F19_B_results.md（遮挡版，= run1 的 F19_B_results_masked.md）、manuscript/_supp_parts/F19_B_results_exact.md（= run1 的精确数版）；
#      两次运行各自的副本放在 output_safe/F19/B_run<k>/ 与 manuscript/_supp_parts/F19_runs/B_run<k>/。F19_B_results.csv（含 O2 的精确 n）不复制，只留在 derived_local
#   输出：output_safe/F19/F19_B_runs_compare.md、output_safe/F19/F19_A2_stored_limits.md；已有的正式文件内容相同就不再复制，不同就停止（不覆盖）
#   用法（仓库根目录）：bash manuscript/_v18_build/rwait_r5.sh R/F19_finalize_B.R
# ============================================================
if (nzchar(Sys.getenv("U_REAL_OUTCOME")) || nzchar(Sys.getenv("U28_MODE"))) stop("已拦截：本脚本只读已写出的汇总文件，不在真实模式下运行")
suppressPackageStartupMessages(library(data.table))
STAMP <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
RUNS <- c("run1", "run2"); RD <- setNames(file.path("derived_local", "F19", RUNS), RUNS)
if (!all(dir.exists(RD))) stop("找不到 derived_local/F19/run1 或 run2")
OUTF <- c("F19_B_guard.txt", "F19_B_results_exact.md", "F19_B_results_masked.md", "F19_B_results.csv")
rb <- function(f) readBin(f, "raw", file.info(f)$size)
hs <- function(x) digest::digest(x, algo = "sha256", serialize = FALSE)
nl1 <- function(x) which(x == as.raw(10L))[1]
from2 <- function(x) { i <- nl1(x); if (is.na(i) || i >= length(x)) raw(0) else x[(i + 1L):length(x)] }
line1 <- function(x) { i <- nl1(x); y <- if (is.na(i)) x else x[seq_len(i - 1L)]; y <- y[y != as.raw(13L)]; s <- rawToChar(y); Encoding(s) <- "UTF-8"; s }
tm <- function(t) format(t, "%Y-%m-%d %H:%M:%S")
L <- c("运行：—（Claude Code 收尾，不是 R/F19_spline_ci.R 的运行）", "", sprintf("# F19 B 部分：两次运行的比较（R/F19_finalize_B.R，%s）", STAMP), "",
       "两次运行由作者在 Git Bash 中经 R/F19_run_real.sh 启动（derived_local/F19/run1、run2）。比较 SHA-256：三个文本文件的第一行只写运行标记，比较第 2 行起；CSV 比较整个文件。", "",
       sprintf("- derived_local/F19 中的项目：%s", paste(sort(list.files("derived_local/F19")), collapse = "、")),
       sprintf("- run1 中的文件：%s", paste(sort(list.files(RD[["run1"]])), collapse = "、")),
       sprintf("- run2 中的文件：%s", paste(sort(list.files(RD[["run2"]])), collapse = "、")), "",
       "| 文件 | run1（第 2 行起或整个文件） | run2 | 第一行 run1 / run2 | 结果 |", "|---|---|---|---|---|")
ok_all <- TRUE
for (f in OUTF) {
  p <- file.path(RD, f); if (!all(file.exists(p))) { L <- c(L, sprintf("| `%s` | %s | %s | — | 缺文件 |", f, file.exists(p[1]), file.exists(p[2]))); ok_all <- FALSE; next }
  x1 <- rb(p[1]); x2 <- rb(p[2]); csv <- grepl("\\.csv$", f)
  a <- if (csv) hs(x1) else hs(from2(x1)); b <- if (csv) hs(x2) else hs(from2(x2))
  l1 <- if (csv) "（无运行标记）" else sprintf("%s / %s", line1(x1), line1(x2))
  lab_ok <- csv || (identical(line1(x1), "运行：run1") && identical(line1(x2), "运行：run2"))
  same <- identical(a, b) && lab_ok; ok_all <- ok_all && same
  L <- c(L, sprintf("| `%s` | `%s…` | `%s…` | %s | %s |", f, substr(a, 1, 16), substr(b, 1, 16), l1,
                    if (same) (if (csv) "逐字节相同" else "第 2 行起相同（第一行为运行标记）") else "不同"))
}
g <- vapply(RD, function(d) { f <- file.path(d, "F19_B_guard.txt"); if (!file.exists(f)) return(NA); x <- readLines(f, encoding = "UTF-8", warn = FALSE); any(startsWith(x, "B1 重现守卫：全部通过")) }, NA)
ok_all <- ok_all && isTRUE(all(g))
L <- c(L, "", sprintf("- 重现守卫：run1 %s，run2 %s", if (isTRUE(g[["run1"]])) "全部通过" else "未通过或缺文件", if (isTRUE(g[["run2"]])) "全部通过" else "未通过或缺文件"),
       sprintf("- 结论：%s", if (ok_all) "两次运行的输出相同（第一行运行标记除外），守卫都通过" else "两次运行不一致或守卫未通过：不复制正式文件，不打 tag"), "")
# ---------- 日志（只报元数据与固定的程序信息） ----------
pat <- c(完成 = "F19 B %s done", 门控拦截 = "已拦截：真实模式须在 OSF v3.0 登记之后设置口令", 守卫不符 = "重现守卫不符", 等内存 = "RWAIT_R5")
has <- function(x, s) { u <- charToRaw(enc2utf8(s)); gb <- iconv(s, "UTF-8", "GBK", toRaw = TRUE)[[1]]; length(grepRaw(u, x, fixed = TRUE)) > 0 || (!is.null(gb) && length(grepRaw(gb, x, fixed = TRUE)) > 0) }
L <- c(L, "## 日志（derived_local/F19/run<k>/log_try<a>.txt；只报元数据与几句固定的程序信息，不录内容）", "",
       "| 运行 | 文件 | 建立时间（Windows） | 最后修改时间 | 字节 | 含「F19 B run<k> done」 | 含门控拦截信息 | 含守卫不符 | 含等内存记录 |", "|---|---|---|---|---|---|---|---|---|")
for (k in RUNS) for (f in sort(list.files(RD[[k]], "^log_try[0-9]+\\.txt$"))) { p <- file.path(RD[[k]], f); fi <- file.info(p); x <- rb(p)
  L <- c(L, sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s |", k, f, tm(fi$ctime), tm(fi$mtime), format(fi$size), if (has(x, sprintf(pat[["完成"]], k))) "是" else "否",
                    if (has(x, pat[["门控拦截"]])) "是" else "否", if (has(x, pat[["守卫不符"]])) "是" else "否", if (has(x, pat[["等内存"]])) "是" else "否")) }
L <- c(L, "", "| 运行 | 输出文件 | 最后修改时间 |", "|---|---|---|")
for (k in RUNS) for (f in OUTF) { p <- file.path(RD[[k]], f); if (file.exists(p)) L <- c(L, sprintf("| %s | %s | %s |", k, f, tm(file.info(p)$mtime))) }
RE <- "derived_local/F19/rand_errors.txt"
L <- c(L, "", "## derived_local/F19/rand_errors.txt（照 R/F19_run_real.sh 写入的格式拆开）", "")
if (!file.exists(RE)) L <- c(L, "- 没有这个文件") else {
  x <- readLines(RE, encoding = "UTF-8", warn = FALSE); x <- x[nzchar(x)]
  m <- regmatches(x, regexec("^([0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2})  (run[12]) 第 ([0-9]+) 次尝试返回码 ([0-9]+)", x))
  okm <- lengths(m) == 5L
  L <- c(L, sprintf("- 行数：%d；符合格式：%d；不符合格式：%d（不录内容）", length(x), sum(okm), sum(!okm)), "", "| 时间 | 运行 | 尝试 | 返回码 |", "|---|---|---|---|",
         vapply(m[okm], function(z) sprintf("| %s | %s | %s | %s |", z[2], z[3], z[4], z[5]), ""), "") }
# ---------- A2 存储精度（只读 A 部分汇总 CSV，不重算） ----------
POPS <- c(C = "确认", R0 = "发现", VDB = "VitalDB")
A2 <- lapply(c("A_run1", "A_run2"), function(r) rbindlist(lapply(names(POPS), function(p)
  fread(file.path("manuscript/_supp_parts/F19_runs", r, sprintf("F19_A2_%s.csv", p)), colClasses = "character", encoding = "UTF-8")[, c("队列", "子集", "n", "net_diff", "net_lo", "net_hi"), with = FALSE])))
same_a2 <- identical(A2[[1]], A2[[2]]); a <- A2[[1]]
LA <- c("运行：—（Claude Code 收尾）", "", sprintf("# F19 A2：12 个区间上下限的存储值（R/F19_finalize_B.R，%s）", STAMP), "",
        "只读 A 部分已存的汇总 CSV（manuscript/_supp_parts/F19_runs/A_run1/F19_A2_<队列>.csv；R/F19_partA.R 用 data.table::fwrite 写出），照存储的文字原样列出，不重算。",
        "单位：比例（另一顺序 − 先合并来源）；百分点 = 比例 × 100。", sprintf("A_run1 与 A_run2 的这些列逐字相同：%s", if (same_a2) "是" else "否"), "",
        "| 队列 | 子集 | n | net_diff（存储） | net_lo（存储） | net_hi（存储） |", "|---|---|---|---|---|---|",
        sprintf("| %s | %s | %s | %s | %s | %s |", POPS[a$队列], a$子集, a$n, a$net_diff, a$net_lo, a$net_hi), "")
dir.create("output_safe/F19", showWarnings = FALSE, recursive = TRUE)
writeLines(LA, "output_safe/F19/F19_A2_stored_limits.md", useBytes = TRUE)
# ---------- 正式文件 ----------
CP <- rbind(data.table(src = file.path(RD[["run1"]], "F19_B_results_masked.md"), dst = "output_safe/F19/F19_B_results.md"),
            data.table(src = file.path(RD[["run1"]], "F19_B_results_exact.md"), dst = "manuscript/_supp_parts/F19_B_results_exact.md"),
            rbindlist(lapply(RUNS, function(k) data.table(src = file.path(RD[[k]], c("F19_B_guard.txt", "F19_B_results_masked.md", "F19_B_results_exact.md")),
                                                          dst = c(file.path("output_safe/F19", paste0("B_", k), c("F19_B_guard.txt", "F19_B_results_masked.md")),
                                                                  file.path("manuscript/_supp_parts/F19_runs", paste0("B_", k), "F19_B_results_exact.md"))))))
if (ok_all) {
  for (i in seq_len(nrow(CP))) { s <- CP$src[i]; d <- CP$dst[i]
    if (file.exists(d)) { if (!identical(rb(s), rb(d))) stop("已存在且内容不同（不覆盖）：", d); next }
    dir.create(dirname(d), showWarnings = FALSE, recursive = TRUE); if (!file.copy(s, d, overwrite = FALSE)) stop("复制失败：", d)
    if (!identical(rb(s), rb(d))) stop("复制后读回不同：", d) }
  L <- c(L, "## 正式文件与副本（逐字节复制，读回相同）", "", "| 文件 | SHA-256 |", "|---|---|", sprintf("| `%s` | `%s` |", CP$dst, vapply(CP$dst, function(d) hs(rb(d)), "")), "")
} else L <- c(L, "## 正式文件", "", "- 没有复制（两次运行不一致或守卫未通过）", "")
writeLines(L, "output_safe/F19/F19_B_runs_compare.md", useBytes = TRUE)
cat(L, sep = "\n"); cat("\n"); cat(LA, sep = "\n")
message("F19 finalize B：", if (ok_all) "OK" else "NOT_OK")
