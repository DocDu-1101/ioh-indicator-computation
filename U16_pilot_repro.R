# ============================================================
# U16：模块 F 计时试跑的可重复性核对（方案 v2.0 §3.7：已完成的一段在新进程中重跑，必须逐位相同）。只打印是否相同与最大差，不打印任何数值本身。
# 用法：Rscript U16_pilot_repro.R <情形序号> <段首> <段尾> <原目录名> <重跑目录名>
#   先把原目录的 S<序号>_setup.rds 复制到重跑目录，再在新进程中只重跑这一段（U13_T5_run.R，U13F_PARTS = 重跑目录），然后比较两份段文件。
#   比较前用 serialize / unserialize 去掉 data.table 的内存指针属性（rds 中保存的对象本来就没有）。
# 输出：output_safe/U9_tables/U16_pilot_repro.txt（追加）
# U16c：正式试跑的每情形抽查改用 U16_repro_check.R（本脚本保留，供计时试跑记录对照）
# ============================================================
source("config.R"); source("U9_tools.R")                                     # U16c（作者确认，U16 待决定第 5 项 (b)）：U9_DIR 定义在 U9_tools.R
a <- commandArgs(trailingOnly = TRUE); stopifnot(length(a) == 5)
idx <- as.integer(a[1]); from <- as.integer(a[2]); to <- as.integer(a[3]); dA <- file.path(U9_DIR, a[4]); dB <- file.path(U9_DIR, a[5])
f <- sprintf("S%02d_%04d-%04d.rds", idx, from, to); stopifnot(file.exists(file.path(dA, f)), !file.exists(file.path(dB, f)))
dir.create(dB, showWarnings = FALSE, recursive = TRUE)
file.copy(file.path(dA, sprintf("S%02d_setup.rds", idx)), file.path(dB, sprintf("S%02d_setup.rds", idx)))
Sys.setenv(U13F_SCEN = idx, U13F_FROM = from, U13F_TO = to, U13F_TASK = "reps", U13F_PARTS = a[5], U13F_LOCAL = a[5])
ok <- FALSE
for (k in 1:3) { o <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), "U13_T5_run.R", stdout = TRUE, stderr = TRUE))
  if (any(grepl("CHUNK_DONE", o)) && file.exists(file.path(dB, f))) { ok <- TRUE; break } }
rt <- function(x) unserialize(serialize(x, NULL))
x <- rt(readRDS(file.path(dA, f))); y <- if (ok) rt(readRDS(file.path(dB, f))) else NULL
num <- function(z) unlist(lapply(z$reps, function(r) c(r$est$log_rho, r$est$se, r$est$log_psi_ratio, r$sp$lor, r$sp$se_e1)))
d <- if (ok) max(abs(num(x) - num(y)), na.rm = TRUE) else NA_real_
line <- sprintf("%s\t情形 %d 段 %d-%d\t新进程重跑 %s（尝试 %d 次）\t逐位相同 %s\t主要数值最大差 %s",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), idx, from, to, if (ok) "成功" else "失败", k, if (ok) identical(x, y) else NA, format(d, digits = 3))
cat(line, "\n", file = file.path(U9_DIR, "U16_pilot_repro.txt"), append = TRUE); cat(line, "\n")
