# ============================================================
# U16c：正式试跑的每情形可重复性抽查（作者确认，U16 待决定第 7 项 (C)；由 U16_pilot_repro.R 扩展）。只报告是否逐位相同，不打印任何数值。
# 用法：
#   Rscript U16_repro_check.R check <情形> <段目录名> <真值目录名>
#     1. 重复：在新进程中重跑该情形的第 1 段重复（<段目录名>/S<序号>_0001-<尾>.rds），写到 <段目录名>_repro，与原文件逐位比较
#     2. 准备：在新进程中重跑 1 步真值准备——第 2 步，即参照列的线性真值（P3、P4 全人群时就是一步线性真值，含逐行影响量），
#        写到 <真值目录名>_repro（derived_local 或 vitaldb_local 之下），与原文件逐位比较。β 校准的求值缓存先复制过去，不重新校准
#     退出码：0 = 两项都逐位相同；3 = 至少一项不同；2 = 无法完成（缺文件，或新进程 3 次都没有完成）
#   Rscript U16_repro_check.R archive <情形> <段目录名> <真值目录名>
#     把该情形在段目录与真值目录中的全部文件移到各自的子目录 mismatch_<时间>/（不删除），供「该情形全部重跑一次」之前使用
# 逐位比较：两边都经 serialize / unserialize（去掉 data.table 的内存指针属性）后 identical()
# 记录：output_safe/U9_tables/U16c_repro_check.tsv（追加；环境变量 U16_REPRO_LOG 可改，供测试用）
# 两项都相同时删除 _repro 目录中该情形的副本；不同时保留，供诊断
# 新进程不读取任何真实结局（U13_T5_run.R 只用模拟结局）
# ============================================================
source("config.R"); source("U9_tools.R")
a <- commandArgs(trailingOnly = TRUE)
if (length(a) != 4 || !a[1] %in% c("check", "archive")) { cat("用法：Rscript U16_repro_check.R check|archive <情形> <段目录名> <真值目录名>\n"); quit(status = 2) }
MODE <- a[1]; idx <- as.integer(a[2]); PARTS <- a[3]; LOC <- a[4]
Sys.setenv(U13F_LIB_ONLY = "1"); EF <- new.env(); sys.source("U13_T5_run.R", envir = EF); Sys.unsetenv("U13F_LIB_ONLY")
pop <- EF$SCEN[idx]$pop; tag <- sprintf("S%02d", idx)
ld_of <- function(loc) { old <- Sys.getenv("U13F_LOCAL", NA); Sys.setenv(U13F_LOCAL = loc); on.exit(if (is.na(old)) Sys.unsetenv("U13F_LOCAL") else Sys.setenv(U13F_LOCAL = old)); EF$local_dir_F(pop) }
dA <- file.path(U9_DIR, PARTS); dB <- file.path(U9_DIR, paste0(PARTS, "_repro")); ldA <- ld_of(LOC); ldB <- ld_of(paste0(LOC, "_repro"))
LOG <- Sys.getenv("U16_REPRO_LOG", file.path(U9_DIR, "U16c_repro_check.tsv"))
logline <- function(...) { if (!file.exists(LOG)) cat("时间\t情形\t重复段\t重复逐位相同\t真值步骤\t真值逐位相同\t结论\n", file = LOG)
  cat(paste(c(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ...), collapse = "\t"), "\n", file = LOG, append = TRUE, sep = "") }
mine <- function(d) if (dir.exists(d)) list.files(d, paste0("^", tag, "_"), full.names = TRUE) else character()

if (MODE == "archive") {
  stamp <- format(Sys.time(), "mismatch_%Y%m%d_%H%M%S")
  for (d in c(dA, ldA)) { fs <- mine(d); if (!length(fs)) next
    dir.create(file.path(d, stamp), showWarnings = FALSE); ok <- file.rename(fs, file.path(d, stamp, basename(fs)))
    if (!all(ok)) stop("移动失败：", sum(!ok), " 个文件（", d, "）") }
  logline(idx, "—", "—", "—", "—", paste0("已把该情形的文件移到 ", stamp, "，准备全部重跑"))
  cat("ARCHIVED", stamp, "\n"); quit(status = 0)
}

rt <- function(x) unserialize(serialize(x, NULL))
R <- file.path(R.home("bin"), "Rscript")
run_new <- function(env, out) {                                                   # 新进程最多 3 次，直到输出文件出现
  for (k in 1:3) { do.call(Sys.setenv, as.list(env))
    o <- suppressWarnings(system2(R, "U13_T5_run.R", stdout = TRUE, stderr = TRUE))
    Sys.unsetenv(names(env)); if (any(grepl("CHUNK_DONE", o)) && file.exists(out)) return(TRUE) }
  FALSE }
# 1. 第 1 段重复
f1 <- list.files(dA, sprintf("^%s_0001-[0-9]{4}[.]rds$", tag))
if (length(f1) != 1 || !file.exists(file.path(dA, paste0(tag, "_setup.rds")))) { logline(idx, "—", "—", "—", "—", "缺少第 1 段或准备汇总"); quit(status = 2) }
to <- as.integer(sub(".*-([0-9]{4})[.]rds$", "\\1", f1))
dir.create(dB, showWarnings = FALSE, recursive = TRUE); dir.create(ldB, showWarnings = FALSE, recursive = TRUE)
invisible(file.remove(mine(dB)))
invisible(file.copy(file.path(dA, paste0(tag, "_setup.rds")), dB, overwrite = TRUE))
okR <- run_new(c(U13F_SCEN = idx, U13F_FROM = 1, U13F_TO = to, U13F_TASK = "reps", U13F_PARTS = basename(dB), U13F_LOCAL = paste0(LOC, "_repro")), file.path(dB, f1))
sameR <- okR && identical(rt(readRDS(file.path(dA, f1))), rt(readRDS(file.path(dB, f1))))
# 2. 一步真值准备：第 2 步（参照列的线性真值）
mk <- file.path(dA, sprintf("%s_step_002.done", tag)); x <- if (file.exists(mk)) strsplit(readLines(mk, warn = FALSE)[1], "\t")[[1]] else NULL
if (is.null(x) || x[1] != "lin") { logline(idx, f1, sameR, "—", "—", "缺少第 2 步的记录"); quit(status = 2) }
tf <- sprintf("%s_truth_lin_%s.rds", tag, x[2])
invisible(file.remove(mine(dB))); invisible(file.copy(file.path(dA, paste0(tag, "_setup.rds")), dB, overwrite = TRUE))
cal <- list.files(dA, sprintf("^%s_cal_.*[.]rds$", tag), full.names = TRUE); if (length(cal)) invisible(file.copy(cal, dB, overwrite = TRUE))
invisible(file.remove(mine(ldB)))
okT <- run_new(c(U13F_SCEN = idx, U13F_FROM = 2, U13F_TO = 2, U13F_TASK = "setup", U13F_PARTS = basename(dB), U13F_LOCAL = paste0(LOC, "_repro")), file.path(ldB, tf))
sameT <- okT && identical(rt(readRDS(file.path(ldA, tf))), rt(readRDS(file.path(ldB, tf))))
res <- if (!okR || !okT) "无法完成（新进程 3 次都没有完成）" else if (sameR && sameT) "逐位相同" else "不一致"
logline(idx, f1, if (okR) sameR else "未完成", "第 2 步（线性，参照列）", if (okT) sameT else "未完成", res)
if (sameR && sameT) { invisible(file.remove(mine(dB))); invisible(file.remove(mine(ldB))) }
cat("REPRO", res, "\n")
quit(status = if (!okR || !okT) 2 else if (sameR && sameT) 0 else 3)
