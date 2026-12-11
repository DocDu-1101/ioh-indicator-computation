# ============================================================
# U39：复跑克隆的程序库与 renv_v4.lock 是否一致（U39 当天网络慢，renv::restore 在查询软件源后的最后一步报错，
#   但程序包已从本机缓存链接到克隆的库中；这里逐个核对库中每个包的版本与锁文件相同，缺少的包也列出）
#   只读 DESCRIPTION 文件；锁文件用正则读取包名与版本（不需要 jsonlite）
#   用法：Rscript --vanilla R/U39_lib_check.R <克隆 1> [<克隆 2> …] → 追加到 C:/mover/repro_20261027/U39_lib_check.tsv
# ============================================================
lk <- paste(readLines("renv_v4.lock", warn = FALSE), collapse = "\n")
blk <- regmatches(lk, gregexpr('"Package": "[^"]+",\\s*"Version": "[^"]+"', lk))[[1]]
LOCK <- setNames(sub('.*"Version": "([^"]+)"', "\\1", blk), sub('"Package": "([^"]+)".*', "\\1", blk)); stopifnot(length(LOCK) > 100)
out <- "C:/mover/repro_20261027/U39_lib_check.tsv"
if (!file.exists(out)) cat("clone\tlock_packages\tinstalled_same_version\tdifferent_version\tmissing\n", file = out)
for (d in commandArgs(TRUE)) {
  lib <- list.dirs(file.path(d, "renv", "library"), recursive = TRUE, full.names = TRUE); lib <- lib[file.exists(file.path(lib, "renv", "DESCRIPTION"))][1]
  v <- vapply(names(LOCK), function(p) { f <- file.path(lib, p, "DESCRIPTION"); if (!file.exists(f)) return(NA_character_); unname(read.dcf(f, "Version")[1, 1]) }, "")
  cat(sprintf("%s\t%d\t%d\t%d\t%d\n", basename(d), length(LOCK), sum(v == LOCK, na.rm = TRUE), sum(!is.na(v) & v != LOCK), sum(is.na(v))), file = out, append = TRUE)
  cat(sprintf("%s: %d of %d same; different %s; missing %s\n", basename(d), sum(v == LOCK, na.rm = TRUE), length(LOCK), paste(names(LOCK)[!is.na(v) & v != LOCK], collapse = ","), paste(names(LOCK)[is.na(v)], collapse = ",")))
}
