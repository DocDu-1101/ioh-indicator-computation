# ============================================================
# U27 r2 驱动（2026-10-22 18:00）：与 R/U27_run.R（tag u27-power-r1）相同，只改：调用 R/U27r2_power.R、日志写 derived_local/u27r2_<mode>/、可选第 4 个参数只跑指定情景（复现核对只重跑 S01）
#   用法：Rscript R/U27r2_run.R <time|full|full2> [每段重复数，默认 100] [并行进程数，默认 1] [情景，逗号分隔，默认全部 13 个]
#   time：每个情景重复 1–20（种子与 full 的重复 1–20 相同，可用来核对两次运行是否一致）；full2：用同样的种子把 full 完整重做一遍
#   每段一个独立进程（本机 R 进程会随机卡死或崩溃）：超时 900 秒，最多 3 次；已完成的段跳过；日志写 derived_local/u27_<mode>/run_log.txt
#   不读取任何数据；只调用 worker
# ============================================================
source("config.R"); source("R/U27r2_lib.R")
a <- commandArgs(TRUE); mode <- a[1]; stopifnot(mode %in% c("time", "full", "full2"))   # full2：同样的种子再做一遍正式运行（本机会随机出错，用来核对结果没有被悄悄改变）
size <- if (length(a) >= 2) as.integer(a[2]) else 100L; np <- if (length(a) >= 3) as.integer(a[3]) else 1L
nrep <- if (mode == "time") 20L else 1000L
od <- file.path(LOCAL_DIR, paste0("u27r2_", mode)); dir.create(od, showWarnings = FALSE); lg <- file.path(od, "run_log.txt")
say <- function(...) { m <- paste0(format(Sys.time(), "%H:%M:%S "), ...); cat(m, "\n"); cat(m, "\n", file = lg, append = TRUE) }
rs <- normalizePath(file.path(R.home("bin"), "Rscript.exe"))
SEL <- if (length(a) >= 4) strsplit(a[4], ",")[[1]] else RUN_ORDER; stopifnot(length(SEL) > 0, all(SEL %in% RUN_ORDER)); SEL <- RUN_ORDER[RUN_ORDER %in% SEL]
jobs <- rbindlist(lapply(SEL, function(id) data.table(id = id, r0 = seq(1L, nrep, by = size))))[, r1 := pmin(r0 + size - 1L, nrep)]
jobs[, f := file.path(od, sprintf("%s_%04d_%04d.rds", id, r0, r1))]
say(sprintf("开始 %s：%d 段（每段 %d 次重复），并行 %d", mode, nrow(jobs), size, np))
t0 <- Sys.time()
run1 <- function(j) { for (att in 1:6) { if (file.exists(jobs$f[j])) return(TRUE)        # 本机随机错误常连续出现：最多 6 次，两次之间暂停 3 秒
    o <- suppressWarnings(system2(rs, c("R/U27r2_power.R", mode, jobs$id[j], jobs$r0[j], jobs$r1[j]), stdout = TRUE, stderr = TRUE, timeout = 900))
    if (file.exists(jobs$f[j])) { say(sprintf("%s %d–%d 完成（第 %d 次尝试）", jobs$id[j], jobs$r0[j], jobs$r1[j], att)); return(TRUE) }
    st <- attr(o, "status"); er <- grep("Error|error|错误", o, value = TRUE)                # worker 只输出进度与 R 的错误信息，不输出任何数据
    say(sprintf("%s %d–%d 第 %d 次尝试失败（状态 %s）：%s", jobs$id[j], jobs$r0[j], jobs$r1[j], att, if (is.null(st)) "?" else st, if (length(er)) substr(paste(er, collapse = " "), 1, 200) else "无错误信息")); Sys.sleep(3) }
  FALSE }
if (np <= 1) { ok <- vapply(seq_len(nrow(jobs)), run1, TRUE)
} else {                                                                             # 并行：同时最多 np 个 worker 进程（按运行顺序依次启动）
  ok <- rep(NA, nrow(jobs)); att <- integer(nrow(jobs)); run <- list(); nxt <- 1L
  start <- function(j) { att[j] <<- att[j] + 1L
    p <- system2(rs, c("R/U27r2_power.R", mode, jobs$id[j], jobs$r0[j], jobs$r1[j]), stdout = FALSE, stderr = FALSE, wait = FALSE)
    run[[as.character(j)]] <<- Sys.time() }
  while (nxt <= nrow(jobs) || length(run)) {
    for (k in names(run)) { j <- as.integer(k)
      if (file.exists(jobs$f[j])) { ok[j] <- TRUE; run[[k]] <- NULL; say(sprintf("%s %d–%d 完成", jobs$id[j], jobs$r0[j], jobs$r1[j])); next }
      if (difftime(Sys.time(), run[[k]], units = "secs") > 900) { run[[k]] <- NULL
        if (att[j] < 3) { say(sprintf("%s %d–%d 超时，重启", jobs$id[j], jobs$r0[j], jobs$r1[j])); start(j) } else { ok[j] <- FALSE; say(sprintf("%s %d–%d 三次未完成", jobs$id[j], jobs$r0[j], jobs$r1[j])) } } }
    while (length(run) < np && nxt <= nrow(jobs)) { if (file.exists(jobs$f[nxt])) ok[nxt] <- TRUE else start(nxt); nxt <- nxt + 1L }
    Sys.sleep(2) }
}
say(sprintf("结束 %s：完成 %d / %d 段；用时 %.1f 分钟", mode, sum(ok %in% TRUE), nrow(jobs), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
