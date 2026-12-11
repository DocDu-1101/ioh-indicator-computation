# ============================================================
# U44a2 汇总：两次独立运行的核对、资源与外推正式运行（夜间指令第 2 节「资源」）
#   核对：output_safe/U44a2_runs/run1、run2 的 U44a2_devrun.md、精确数版与 hashes.txt（遮挡表与结果文件的 SHA-256）逐字节相同
#   输出：output_safe/U44a2_devrun.md（<11 隐藏）、manuscript/_supp_parts/U44a2_devrun_exact.md；不含开发集上的任何指标
#   外推的假设（写进报告）：每个场景的用时与行数正比于 病例 × 每例抽样数 × 监测期长度；S4 正比于 参考标记病例 × 监测期长度²（起点数 × 点数）；
#     读入病例池是一次性的；两个进程并行时按队列或沿用上限分块，墙钟时间减半、内存相加（同一台机器上并行时磁盘与 CPU 的争用会使实际更慢）
#   用法：Rscript --vanilla R/U44a2_finalize.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
O <- file.path("output_safe", "U44a2_runs"); E <- file.path("manuscript", "_supp_parts", "U44a2_runs")
md5 <- function(f) unname(tools::md5sum(f))
# 报告的第一行写有运行标记（run1、run2），比较第二行起的正文（逐字节）；hashes.txt 整个文件比较
body <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)[-1]
same <- c(report = identical(body(file.path(O, "run1", "U44a2_devrun.md")), body(file.path(O, "run2", "U44a2_devrun.md"))),
          exact = identical(body(file.path(E, "run1", "U44a2_devrun_exact.md")), body(file.path(E, "run2", "U44a2_devrun_exact.md"))),
          hashes = md5(file.path(O, "run1", "hashes.txt")) == md5(file.path(O, "run2", "hashes.txt")))
H <- readLines(file.path(O, "run1", "hashes.txt"), encoding = "UTF-8")
RS <- lapply(c("run1", "run2"), function(r) fread(file.path(O, r, "resources.csv"), encoding = "UTF-8")); DP <- fread(file.path(O, "run1", "devparams.csv"))
FA <- fread(file.path(O, "run1", "feasibility.csv"), encoding = "UTF-8")
RF <- data.table(pop = c("C", "R0", "VDB"), lab = c("确认队列", "发现队列", "VitalDB"), R = c(79L, 114L, 45L))   # 第 6 稿的 R（按 U43 的参考标记病例数）
RF <- merge(RF, FA[, .(pop, n, n_flag, med_len)], by = "pop")[order(match(pop, c("C", "R0", "VDB")))]
r1 <- RS[[1]]; sc <- function(pat) r1[grepl(pat, step)]
dsc <- c(S0 = 1, S1 = 8, S2 = DP$R, S2s = DP$R, S2b = DP$R, S2c = DP$R, S3 = 3 * DP$R)          # 开发集上每例的抽样数
# 内存：常驻部分（病例池的供体读数与间隔等，取「计算 S0」一步的峰值）不随工作量变化；各场景高出常驻部分的那一截按同时在内存中的行数放大
#   （S0–S3 与遮挡表：病例 × 每例抽样数 × 监测期长度；S4 一例一例计算：监测期长度²，与病例数无关）
base <- sc("^计算 S0（")$peak_mb
ext <- rbindlist(lapply(seq_len(nrow(RF)), function(i) { f <- RF[i]; fsc <- c(S0 = 1, S1 = 8, S2 = f$R, S2s = f$R, S2b = f$R, S2c = f$R, S3 = 3 * f$R)
  rows <- rbindlist(lapply(names(dsc), function(s) { x <- sc(sprintf("^计算 %s（", s)); k <- (f$n * fsc[[s]] * f$med_len) / (DP$n_elig * dsc[[s]] * DP$med_len)
    data.table(step = s, sec = x$sec * k, mb = base + max(x$peak_mb - base, 0) * k) }))
  g <- sc("^生成遮挡表"); kg <- (f$n * f$R * f$med_len) / (DP$n_elig * DP$R * DP$med_len); s4 <- sc("^计算 S4"); k4 <- (f$n_flag * f$med_len^2) / (max(DP$n_flag, 1) * DP$med_len^2)
  rows <- rbind(rows, data.table(step = "遮挡表", sec = g$sec * kg, mb = base + max(g$peak_mb - base, 0) * kg),
                if (nrow(s4)) data.table(step = "S4", sec = s4$sec * k4, mb = base + max(s4$peak_mb - base, 0) * (f$med_len / DP$med_len)^2))
  data.table(lab = f$lab, n = f$n, R = f$R, med_len = f$med_len, sec = sum(rows$sec), mb = max(rows$mb), mb_step = rows$step[which.max(rows$mb)]) }))
rd <- sc("^读入病例池")
build <- function(exact) { body <- readLines(if (exact) file.path(E, "run1", "U44a2_devrun_exact.md") else file.path(O, "run1", "U44a2_devrun.md"), encoding = "UTF-8")[-(1:2)]
  yn <- function(b) if (isTRUE(b)) "是" else "**否**"
  c(body, "", "## 4. 两次独立运行", "",
    sprintf("- 报告（output_safe 版）除第一行的运行标记外逐字节相同：%s；精确数版除第一行外逐字节相同：%s；遮挡表与结果文件的 SHA-256 全部相同：%s。", yn(same[["report"]]), yn(same[["exact"]]), yn(same[["hashes"]])),
    "- 遮挡表与结果文件（`derived_local/U44a2/<运行>/`，不进 git）的 SHA-256（第一次运行；两次相同时第二次相同）：", "", "```", H, "```", "",
    "## 5. 资源", "", "开发集上各步的用时与峰值内存（R 的 gc 最大使用量；不含 R 本身与程序包占用的内存）：", "",
    "| 步骤 | 第一次运行：用时，秒 | 峰值，MB | 第二次运行：用时，秒 | 峰值，MB |", "|---|---|---|---|---|",
    sprintf("| %s | %.1f | %.0f | %.1f | %.0f |", RS[[1]]$step, RS[[1]]$sec, RS[[1]]$peak_mb, RS[[2]]$sec[match(RS[[1]]$step, RS[[2]]$step)], RS[[2]]$peak_mb[match(RS[[1]]$step, RS[[2]]$step)]), "",
    sprintf("**外推正式运行**（开发集：合格 %d 例、参考标记 %d 例、监测期中位数 %.1f 分钟、R = %d；第一次运行的用时）：", DP$n_elig, DP$n_flag, DP$med_len, DP$R), "",
    "| 队列 | 合格参考病例 | R | 监测期中位数，分钟 | 单进程：计算用时，分钟 | 单进程：峰值内存，MB（最大的一步） | 两个进程并行：墙钟时间，分钟 | 两个进程并行：内存，MB |", "|---|---|---|---|---|---|---|---|",
    sprintf("| %s | %s | %d | %.0f | %.0f | %.0f（%s） | %.0f | %.0f |", ext$lab, format(ext$n, big.mark = ","), ext$R, ext$med_len, ext$sec / 60, ext$mb, ext$mb_step, ext$sec / 120, 2 * ext$mb), "",
    sprintf("- 三个队列合计：单进程约 %.1f 小时；两个进程并行约 %.1f 小时。另加读入病例池一次（开发集上 %.0f 分钟，正式运行相同）与读入三个队列（几分钟）。", sum(ext$sec) / 3600, sum(ext$sec) / 7200, rd$sec / 60),
    "- 外推的假设（用时）：每个场景的用时正比于 病例 × 每例抽样数 × 监测期长度（S1 每例 8 个抽样，S2、S2 平移、S2b、S2c 每例 R 个，S3 每例 3R 个；遮挡表的生成每例 R 个）；S4 正比于 参考标记病例 × 监测期长度²；两个进程按队列或沿用上限分块并行，墙钟时间减半。同一台机器上并行时磁盘与 CPU 会互相争用（U43 中与另一个任务并行时，每块的用时从约 3 秒增加到约 13 秒），实际墙钟时间可能更长。",
    sprintf("- 外推的假设（内存）：常驻部分（病例池的供体读数与间隔等，约 %.0f MB，取「计算 S0」一步的峰值）不随工作量变化；各步高出常驻部分的那一截，按同时在内存中的行数放大（S0–S3 与遮挡表：病例 × 每例抽样数 × 监测期长度，即一个队列的一个场景一次全部展开；S4 一例一例计算，只随监测期长度²）。按病例分批展开可以把内存降到接近常驻部分。两个进程并行时内存相加。本机内存 15.6 GB。", base),
    "- 按第 3 节的 R 规则（R = 79、114、45），运行时间上可行（单进程约 6 小时）。内存：按上面的外推，一个队列的一个场景一次全部展开时单进程约 6–8 GB，两个进程并行会接近本机的全部内存（15.6 GB），所以正式运行时遮挡表的生成与计算应按病例分批，或者单进程运行（写进 U44a_待决定）。") }
writeLines(c("# U44a2 开发集试运行（output_safe 版：计数 1–10 显示为 <11）", "", "夜间指令 `夜间任务_20261031_U44a与开发集试运行_给ClaudeCode的指令.md` 第 2 节；代码 `R/U44a2_devrun.R`、`R/U44_lib.R`（tag `u44-code-dev-r1`）。按方案第 6 节，开发集上只做程序检查、运行时间与 R 规则的可行性，另加两项可行性计数；**不含开发集上的任何指标**。", "",
  build(FALSE)), file.path("output_safe", "U44a2_devrun.md"), useBytes = TRUE)
writeLines(c("**U44a2: development-set trial run (exact counts; program checks, resources and feasibility counts only).**", "", build(TRUE)), file.path("manuscript", "_supp_parts", "U44a2_devrun_exact.md"), useBytes = TRUE)
cat(sprintf("U44a2 finalize: runs identical report=%s exact=%s hashes=%s\n", same[["report"]], same[["exact"]], same[["hashes"]]))
