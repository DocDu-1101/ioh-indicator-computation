# ============================================================
# U16c 的单元测试与故障注入测试（只用合成数据或模拟结局；不读取任何结局）
#   W1 safe_save：正常写入可读回且逐位相同；> 5 MB 的对象不压缩（文件头不是 gzip），小对象照旧压缩
#   W2 故障注入：写入函数第 1 次写出坏文件 → 必须触发重写、第 2 次通过，并记入写入记录
#   W3 故障注入：写入函数每次都写坏 → 3 次后报「写入失败」，正式文件不出现，写入记录 4 行（3 次失败 + 写入失败）
#   W4 模块 F 的 5 处写 .rds（准备汇总、重复分段、bootstrap 验证分段、β 校准缓存、叠加真值步骤）都经 safe_save()，不再直接 saveRDS
#   T1 分段运行器超时：R 进程睡 60 秒、上限 3 秒 → 超时后结束进程树并按失败重试，共 3 次后停止（本机 R 启动偶有瞬时错误，所以要求至少 2 次为超时）；没有残留的 R 进程
#   T2 分段运行器正常段：3 次以内以退出码 0 完成，没有被误判为超时（超时上限不影响正常运行）
#   R1 每情形抽查（情形 1，2 个重复，测试专用目录）：运行计划完成后抽查逐位相同（重复与真值两项）
#   R2 故障注入：改动已保存的第 1 段 → 抽查报「不一致」（退出码 3）；再运行计划 → 移走文件、该情形全部重跑一次、重跑后抽查相同
#   X1 performance() 的极端值计数：3 个人为极端值 → n_extreme_10mad = 3；MAD = 0 → NA；其他指标与直接计算相同（只报告、不排除）
# 输出：output_safe/U9_tables/U16c_tests.txt
# ============================================================
source("config.R"); source("U_vitaldb_prep.R"); source("U_retry.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U11_gamma.R")
source("U15_stability.R"); source("U16_io.R"); source("U10_T5_lib.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
TMP <- file.path(tempdir(), "u16c"); unlink(TMP, recursive = TRUE); dir.create(TMP)
Sys.setenv(U16_WRITE_LOG = file.path(TMP, "write_log.tsv"))
nlog <- function() if (file.exists(Sys.getenv("U16_WRITE_LOG"))) length(readLines(Sys.getenv("U16_WRITE_LOG"))) - 1L else 0L
magic <- function(f) readBin(f, "raw", 2)
# ---------- W 写后读回 ----------
set.seed(20261621); small <- list(a = rnorm(100), b = "x"); big <- list(theta = 0.1, phi = rnorm(1e6))   # big 约 8 MB
f1 <- file.path(TMP, "small.rds"); f2 <- file.path(TMP, "big.rds")
k1 <- safe_save(small, f1); k2 <- safe_save(big, f2)
okW1 <- k1 == 1 && k2 == 1 && identical(readRDS(f1), small) && identical(readRDS(f2), big) && identical(magic(f1), as.raw(c(0x1f, 0x8b))) &&
  !identical(magic(f2), as.raw(c(0x1f, 0x8b))) && !file.exists(paste0(f2, ".tmp")) && nlog() == 0
rec("W1", "safe_save：正常写入可读回且逐位相同；> 5 MB 不压缩、小对象压缩；不留临时文件", okW1,
    sprintf("小对象文件头 %s；大对象文件头 %s；大文件 %.1f MB", paste(magic(f1), collapse = " "), paste(magic(f2), collapse = " "), file.size(f2) / 2^20))
calls <- 0L
bad_once <- function(obj, path, compress) { calls <<- calls + 1L; saveRDS(obj, path, compress = compress)
  if (calls == 1L) { con <- file(path, "r+b"); seek(con, 200, rw = "write"); writeBin(raw(4096), con); close(con) } }   # 第 1 次：中间写入 4 KB 的零
f3 <- file.path(TMP, "w2.rds"); k3 <- safe_save(big, f3, writer = bad_once)
lg <- readLines(Sys.getenv("U16_WRITE_LOG"))
okW2 <- k3 == 2 && calls == 2 && identical(readRDS(f3), big) && nlog() == 1 && grepl("w2.rds\t1\t", lg[2], fixed = TRUE)
rec("W2", "故障注入：第 1 次写出坏文件 → 触发重写、第 2 次通过，并记入写入记录", okW2, sprintf("尝试 %d 次；记录：%s", calls, sub("^[^\t]*\t", "", lg[2])))
always_bad <- function(obj, path, compress) { saveRDS(obj, path, compress = compress); con <- file(path, "r+b"); seek(con, 100, rw = "write"); writeBin(raw(512), con); close(con) }
f4 <- file.path(TMP, "w3.rds"); n0 <- nlog()
e4 <- tryCatch({ safe_save(small, f4, writer = always_bad); "没有报错" }, error = function(e) conditionMessage(e))
okW3 <- grepl("写入失败", e4) && !file.exists(f4) && !file.exists(paste0(f4, ".tmp")) && nlog() - n0 == 4
rec("W3", "故障注入：每次都写坏 → 3 次后报「写入失败」，正式文件不出现，记录 4 行", okW3, e4)
src <- function(f) paste(sub("#.*$", "", readLines(f, encoding = "UTF-8")), collapse = "\n")       # 只看代码（去掉注释）
s13 <- src("U13_T5_run.R"); s14 <- src("U14_T5_lib.R")
okW4 <- !grepl("saveRDS(", s13, fixed = TRUE) && !grepl("saveRDS(", s14, fixed = TRUE) && lengths(regmatches(s13, gregexpr("safe_save(", s13, fixed = TRUE))) == 3 &&
  lengths(regmatches(s14, gregexpr("safe_save(", s14, fixed = TRUE))) == 2
rec("W4", "模块 F 的 5 处写 .rds 都经 safe_save()（U13_T5_run.R 3 处、U14_T5_lib.R 2 处），不再直接 saveRDS", okW4)
# ---------- T 分段运行器超时 ----------
PS <- function(args) suppressWarnings(system2("powershell.exe", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "U13_chunk_run.ps1", args), stdout = TRUE, stderr = TRUE))
slp <- file.path(TMP, "u16c_sleep_test.R"); writeLines("Sys.sleep(60)", slp)
LD <- file.path(TMP, "runlog"); t0 <- Sys.time()
o1 <- PS(c("-Script", shQuote(slp, "cmd"), "-FromVar", "U16C_A", "-ToVar", "U16C_B", "-First", "1", "-Last", "1", "-Size", "1",
           "-PartPattern", shQuote(file.path(TMP, "never_{0}.rds"), "cmd"), "-TimeoutSec", "3", "-RetryWaitSec", "1", "-LogDir", shQuote(LD, "cmd")))
el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
att <- if (file.exists(file.path(LD, "U13_chunk_attempts.tsv"))) readLines(file.path(LD, "U13_chunk_attempts.tsv"), encoding = "UTF-8") else character()
cnt_ps <- file.path(TMP, "count.ps1"); writeLines("@(Get-CimInstance Win32_Process | Where-Object { $_.CommandLine -match 'u16c_sleep_test' }).Count", cnt_ps)
left <- suppressWarnings(system2("powershell.exe", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", shQuote(cnt_ps, "cmd")), stdout = TRUE))
na <- sum(grepl("u16c_sleep_test", att)); nt <- sum(grepl("超时（3 秒）", att))       # 本机 R 启动偶有瞬时错误（几秒内退出），也算一次尝试
okT1 <- any(grepl("STOP", o1)) && na == 3 && nt >= 2 && el < 50 && suppressWarnings(as.integer(tail(left, 1))) %in% 0L
rec("T1", "分段运行器超时：在 3 秒上限后结束进程树并按失败重试，3 次后停止（至少 2 次为超时）；没有残留进程", okT1,
    sprintf("总用时 %.0f 秒；尝试 %d 次，其中超时 %d 次；残留进程 %s", el, na, nt, tail(left, 1)))
okf <- file.path(TMP, "ok_1.rds"); okr <- file.path(TMP, "u16c_ok_test.R"); writeLines(sprintf('saveRDS(1, "%s")', gsub("\\\\", "/", okf)), okr)
o2 <- PS(c("-Script", shQuote(okr, "cmd"), "-FromVar", "U16C_A", "-ToVar", "U16C_B", "-First", "1", "-Last", "1", "-Size", "1",
           "-PartPattern", shQuote(file.path(TMP, "ok_{0}.rds"), "cmd"), "-TimeoutSec", "60", "-RetryWaitSec", "1", "-LogDir", shQuote(LD, "cmd")))
att2 <- readLines(file.path(LD, "U13_chunk_attempts.tsv"), encoding = "UTF-8")
a2 <- grep("u16c_ok_test", att2, value = TRUE)                                   # 本机 R 启动偶有瞬时错误，允许在 3 次以内完成
rec("T2", "分段运行器正常段：3 次以内以退出码 0 完成，没有被误判为超时", any(grepl("ALL_OK", o2)) && file.exists(okf) && grepl("\t退出码 0（", tail(a2, 1)) &&
      length(a2) <= 3 && !any(grepl("超时", a2)), sprintf("尝试 %d 次；最后一次：%s", length(a2), sub("^.*段 1-1\t", "", tail(a2, 1))))
# ---------- R 每情形抽查（情形 1：P1–M0；测试专用目录） ----------
DIRT <- "U16c_test"; Sys.setenv(U16_REPRO_LOG = file.path(TMP, "repro_log.tsv"))
clean <- function() { unlink(file.path(U9_DIR, c(DIRT, paste0(DIRT, "_repro"))), recursive = TRUE); unlink(file.path(U9_DIR, paste0(DIRT, "_status.tsv")))
  unlink(file.path(LOCAL_DIR, c(DIRT, paste0(DIRT, "_repro"))), recursive = TRUE) }
clean()
PLAN <- function() suppressWarnings(system2("powershell.exe", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "U16_pilot_plan.ps1", "-Scen", "1", "-SetupSize", "61",
                                                               "-RepSize", "2", "-Reps", "2", "-Dir", DIRT, "-Check", "1"), stdout = TRUE, stderr = TRUE))
o3 <- PLAN(); st <- readLines(file.path(U9_DIR, paste0(DIRT, "_status.tsv")), encoding = "UTF-8"); rl <- readLines(Sys.getenv("U16_REPRO_LOG"), encoding = "UTF-8")
okR1 <- any(grepl("PLAN_DONE", o3)) && any(grepl("^1\t抽查（第 1 次）\t.*\t0$", st)) && grepl("\tTRUE\t第 2 步（线性，参照列）\tTRUE\t逐位相同", tail(rl, 1))
rec("R1", "每情形抽查：运行计划完成后，第 1 段重复与第 2 步真值在新进程中重跑逐位相同", okR1, sub("^[^\t]*\t", "", tail(rl, 1)))
cf <- file.path(U9_DIR, DIRT, "S01_0001-0002.rds"); x <- readRDS(cf); x$reps[[1]]$est$log_rho[1] <- x$reps[[1]]$est$log_rho[1] + 1e-9; saveRDS(x, cf)   # 故障注入
rc <- system2(file.path(R.home("bin"), "Rscript"), c("U16_repro_check.R", "check", "1", DIRT, DIRT), stdout = FALSE, stderr = FALSE)
o4 <- PLAN(); st2 <- readLines(file.path(U9_DIR, paste0(DIRT, "_status.tsv")), encoding = "UTF-8")
arch <- list.dirs(file.path(U9_DIR, DIRT), recursive = FALSE)
okR2 <- rc == 3 && any(grepl("PLAN_DONE", o4)) && any(grepl("抽查不一致，移走文件后全部重跑", st2)) && any(grepl("^1\t重跑后抽查（第 1 次）\t.*\t0$", st2)) &&
  length(grep("mismatch_", arch)) == 1 && file.exists(cf) && !identical(readRDS(cf), x)
rec("R2", "故障注入：改动第 1 段 → 抽查不一致（退出码 3）；运行计划移走文件、全部重跑一次、重跑后抽查相同", okR2,
    sprintf("单独抽查退出码 %s；移走的目录 %d 个；状态表新增 %d 行", rc, length(grep("mismatch_", arch)), length(st2) - length(st)))
clean()
# ---------- X 极端值计数 ----------
set.seed(20261622); est <- data.table(version = "D1", log_rho = c(rnorm(200, 0, 0.02), 1, -1, 2), se = 0.02)
pf <- performance(est, data.table(version = "D1", log_rho = 0))
pz <- performance(data.table(version = "D1", log_rho = c(rep(0.01, 50), 0.5), se = 0.02), data.table(version = "D1", log_rho = 0))
okX <- pf$n_extreme_10mad == 3 && is.na(pz$n_extreme_10mad) && pf$n_rep == 203 && abs(pf$bias - mean(est$log_rho)) < 1e-15 && abs(pf$emp_se - sd(est$log_rho)) < 1e-15 &&
  abs(pf$coverage - mean(abs(est$log_rho) <= 1.96 * 0.02)) < 1e-15
rec("X1", "performance()：极端值计数（只报告，不排除）——3 个人为极端值 → 3；MAD = 0 → NA；其他指标与直接计算相同", okX,
    sprintf("n_extreme_10mad = %s；MAD = 0 时 %s", pf$n_extreme_10mad, pz$n_extreme_10mad))
unlink(TMP, recursive = TRUE)
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U16c 单元测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)), file.path(U9_DIR, "U16c_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
